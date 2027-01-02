;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2026
;;      "Mu Lei" known as "NalaGinrut" <mulei@gnu.org>
;;  Laco is free software: you can redistribute it and/or modify
;;  it under the terms of the GNU General Public License published
;;  by the Free Software Foundation, either version 3 of the License,
;;  or (at your option) any later version.

;;  Laco is distributed in the hope that it will be useful,
;;  but WITHOUT ANY WARRANTY; without even the implied warranty of
;;  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
;;  GNU General Public License for more details.

;;  You should have received a copy of the GNU General Public License
;;  along with this program. If not, see <http://www.gnu.org/licenses/>.

;; (animula http) -- compact pure-Scheme HTTP/1.1 client and server for
;; ESP / RP2040 / Linux targets over (animula net) socket primitives.

(define-library (animula http)
  (laco-tier full)
  (export
   http-request
   http-get
   http-post
   https-request
   https-get
   https-post
   http-parse-request
   http-response
   http-serve-once
   http-serve
   http-status
   http-body
   http-req-method
   http-req-path
   http-req-body)
  (import (scheme base)
          (animula net))
  (begin
    ;; Pure-Scheme non-negative integer <-> decimal string helpers.
    (define (%int->string n)
      (if (= n 0)
          "0"
          (let loop ((v n) (acc (quote ())))
            (if (= v 0)
                (list->string acc)
                (loop (quotient v 10)
                      (cons (integer->char (+ 48 (modulo v 10))) acc))))))

    (define %max-http-bytes 65536)

    (define (%string->int s)
      (let ((n (string-length s)))
        (let loop ((i 0) (acc 0) (seen #f))
          (if (>= i n)
              (if seen acc 0)
              (let ((c (char->integer (string-ref s i))))
                (cond
                 ((and (>= c 48) (<= c 57))
                  (loop (+ i 1) (+ (* acc 10) (- c 48)) #t))
                 ((and (not seen) (or (= c 32) (= c 9)))
                  (loop (+ i 1) acc #f))
                 (else (if seen acc 0))))))))

    (define (%find-sub s pat start)
      (let ((slen (string-length s))
            (plen (string-length pat)))
        (let outer ((i start))
          (cond
           ((> (+ i plen) slen) #f)
           (else
            (let inner ((j 0))
              (cond
               ((>= j plen) i)
               ((char=? (string-ref s (+ i j)) (string-ref pat j))
                (inner (+ j 1)))
               (else (outer (+ i 1))))))))))

    (define (%status-text code)
      (cond
       ((= code 200) "OK")
       ((= code 201) "Created")
       ((= code 204) "No Content")
       ((= code 400) "Bad Request")
       ((= code 404) "Not Found")
       ((= code 500) "Internal Server Error")
       (else "OK")))

    (define (%char-lower c)
      (let ((n (char->integer c)))
        (if (and (>= n 65) (<= n 90))
            (integer->char (+ n 32))
            c)))

    (define (%string-lower s)
      (let ((n (string-length s)))
        (let loop ((i (- n 1)) (acc (quote ())))
          (if (< i 0)
              (list->string acc)
              (loop (- i 1) (cons (%char-lower (string-ref s i)) acc))))))

    ;; Strict non-negative decimal parser for Content-Length.
    ;; Returns integer on valid value, or #f on empty/negative/non-digit input.
    (define (%parse-nonneg-int s)
      (let ((n (string-length s)))
        (let loop ((i 0) (acc 0) (seen #f) (trail #f))
          (if (>= i n)
              (if seen acc #f)
              (let ((c (char->integer (string-ref s i))))
                (cond
                 ((and (not seen) (or (= c 32) (= c 9)))
                  (loop (+ i 1) acc #f #f))
                 ((and (not trail) (>= c 48) (<= c 57))
                  (let ((nv (+ (* acc 10) (- c 48))))
                    (if (> nv %max-http-bytes)
                        #f
                        (loop (+ i 1) nv #t #f))))
                 ((and seen (or (= c 32) (= c 9)))
                  (loop (+ i 1) acc #t #t))
                 (else #f)))))))

    (define (%find-content-length hdrs)
      (let ((low (%string-lower hdrs)))
        (let ((pos (%find-sub low "content-length:" 0)))
          (if pos
              (let* ((nl (%find-sub low "\r\n" pos))
                     (raw (substring low (+ pos 15) (if nl nl (string-length low))))
                     (v (%parse-nonneg-int raw)))
                (if v v (quote bad-cl)))
              #f))))

    (define (%split-once s sep)
      (let ((pos (%find-sub s sep 0)))
        (if pos
            (cons (substring s 0 pos)
                  (substring s (+ pos (string-length sep)) (string-length s)))
            #f)))

    ;; Response accessors: #(status headers body)
    (define (http-status resp) (if resp (vector-ref resp 0) #f))
    (define (http-body resp) (if resp (vector-ref resp 2) ""))

    ;; Request accessors: #(method path headers body)
    (define (http-req-method req) (vector-ref req 0))
    (define (http-req-path req) (vector-ref req 1))
    (define (http-req-body req) (vector-ref req 3))

    (define (%read-http-msg sd timeout-ms)
      (let loop ((acc #u8()))
        (if (> (bytevector-length acc) %max-http-bytes)
            #f
            (let* ((s (bytes->string acc))
                   (hdr-end (%find-sub s "\r\n\r\n" 0)))
              (if hdr-end
                  (let* ((hdrs (substring s 0 hdr-end))
                         (rest (substring s (+ hdr-end 4) (string-length s)))
                         (cl (%find-content-length hdrs)))
                    (cond
                     ((eq? cl (quote bad-cl)) #f)
                     ((not cl) (cons hdrs rest))
                     ((> cl %max-http-bytes) #f)
                     ((>= (string-length rest) cl)
                      (cons hdrs (substring rest 0 cl)))
                     (else
                      (let ((chunk (sock-recv sd 512 timeout-ms)))
                        (if (or (not chunk) (= (bytevector-length chunk) 0))
                            #f
                            (loop (bytes-append acc chunk)))))))
                  (let ((chunk (sock-recv sd 512 timeout-ms)))
                    (cond
                     ((not chunk) #f)
                     ((= (bytevector-length chunk) 0) #f)
                     (else (loop (bytes-append acc chunk))))))))))

    ;; ------------------------------------------------------------------
    ;; HTTP/1.1 Client
    ;; ------------------------------------------------------------------

    (define (http-request host port method path body timeout-ms)
      (let ((sd (sock-connect host port)))
        (if (not sd)
            #f
            (let* ((bstr (if body body ""))
                   (cl-hdr (if (> (string-length bstr) 0)
                               (string-append "Content-Length: "
                                              (%int->string (string-length bstr))
                                              "\r\n")
                               ""))
                   (req (string-append
                         method " " path " HTTP/1.1\r\n"
                         "Host: " host "\r\n"
                         "Connection: close\r\n"
                         cl-hdr
                         "\r\n"
                         bstr))
                   (sent (sock-send-all sd req))
                   (raw (if sent (%read-http-msg sd timeout-ms) #f)))
              (sock-close sd)
              (if (not raw)
                  #f
                  (let* ((hdrs (car raw))
                         (rbody (cdr raw))
                         (sp1 (%find-sub hdrs " " 0))
                         (code (if sp1
                                   (%string->int
                                    (substring hdrs (+ sp1 1)
                                               (min (string-length hdrs) (+ sp1 4))))
                                   0)))
                    (vector code hdrs rbody)))))))

    (define (http-get host port path)
      (http-request host port "GET" path "" 3000))

    (define (http-post host port path body)
      (http-request host port "POST" path body 3000))

    (define (https-request host port method path body ca-pem timeout-ms)
      (let ((sd (sock-connect-tls host port ca-pem)))
        (if (not sd)
            #f
            (let* ((bstr (if body body ""))
                   (cl-hdr (if (> (string-length bstr) 0)
                               (string-append "Content-Length: "
                                              (%int->string (string-length bstr))
                                              "\r\n")
                               ""))
                   (req (string-append
                         method " " path " HTTP/1.1\r\n"
                         "Host: " host "\r\n"
                         "Connection: close\r\n"
                         cl-hdr
                         "\r\n"
                         bstr))
                   (sent (sock-send-all sd req))
                   (raw (if sent (%read-http-msg sd timeout-ms) #f)))
              (sock-close sd)
              (if (not raw)
                  #f
                  (let* ((hdrs (car raw))
                         (rbody (cdr raw))
                         (sp1 (%find-sub hdrs " " 0))
                         (code (if sp1
                                   (%string->int
                                    (substring hdrs (+ sp1 1)
                                               (min (string-length hdrs) (+ sp1 4))))
                                   0)))
                    (vector code hdrs rbody)))))))

    (define (https-get host port path ca-pem)
      (https-request host port "GET" path "" ca-pem 5000))

    (define (https-post host port path body ca-pem)
      (https-request host port "POST" path body ca-pem 5000))

    ;; ------------------------------------------------------------------
    ;; HTTP/1.1 Server
    ;; ------------------------------------------------------------------

    (define (http-parse-request hdrs body)
      (let* ((line-pair (%split-once hdrs "\r\n"))
             (req-line (if line-pair (car line-pair) hdrs))
             (sp1 (%find-sub req-line " " 0))
             (sp2 (if sp1 (%find-sub req-line " " (+ sp1 1)) #f)))
        (if (and sp1 sp2)
            (vector (substring req-line 0 sp1)
                    (substring req-line (+ sp1 1) sp2)
                    hdrs
                    body)
            #f)))

    (define (http-response code content-type body)
      (let ((b (if body body "")))
        (string-append
         "HTTP/1.1 " (%int->string code) " " (%status-text code) "\r\n"
         "Content-Type: " content-type "\r\n"
         "Content-Length: " (%int->string (string-length b)) "\r\n"
         "Connection: close\r\n"
         "\r\n"
         b)))

    (define (http-serve-once listen-sd handler timeout-ms)
      (let ((csd (sock-accept listen-sd timeout-ms)))
        (if (not csd)
            #f
            (let* ((raw (%read-http-msg csd timeout-ms))
                   (req (if raw (http-parse-request (car raw) (cdr raw)) #f))
                   (resp (if req
                             (handler req)
                             (http-response 400 "text/plain" "bad request"))))
              (sock-send-all csd resp)
              (sock-close csd)
              #t))))

    (define (http-serve port handler max-requests)
      (let ((lsd (sock-listen port 4)))
        (if (not lsd)
            #f
            (let loop ((n 0))
              (if (and (> max-requests 0) (>= n max-requests))
                  (begin
                    (sock-close lsd)
                    #t)
                  (begin
                    (http-serve-once lsd handler 5000)
                    (loop (+ n 1))))))))))
