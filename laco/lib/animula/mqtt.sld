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

;; (animula mqtt) -- compact pure-Scheme MQTT 3.1.1 QoS 0 client over
;; (animula net) TCP sockets.

(define-library (animula mqtt)
  (laco-tier full)
  (export
   mqtt-connect
   mqtt-connect-tls
   mqtt-publish
   mqtt-subscribe
   mqtt-subscribe-ex
   mqtt-poll
   mqtt-ping
   mqtt-disconnect)
  (import (scheme base)
          (only (laco core) %bytevector-copy)
          (animula net))
  (begin
    (define (%u16-bv n)
      (let ((bv (make-bytevector 2 0)))
        (bytevector-u8-set! bv 0 (modulo (quotient n 256) 256))
        (bytevector-u8-set! bv 1 (modulo n 256))
        bv))

    (define (%encode-str s)
      (let ((sb (string->bytes s)))
        (bytes-append (%u16-bv (bytevector-length sb)) sb)))

    (define (%enc-rem-len-loop n acc)
      (let ((d (modulo n 128))
            (rest (quotient n 128)))
        (if (> rest 0)
            (%enc-rem-len-loop rest (cons (+ d 128) acc))
            (let ((lst (reverse (cons d acc))))
              (%list->bv lst (make-bytevector (length lst) 0) 0)))))

    (define (%list->bv lst bv i)
      (if (null? lst)
          bv
          (begin
            (bytevector-u8-set! bv i (car lst))
            (%list->bv (cdr lst) bv (+ i 1)))))

    (define (%packet hdr-byte payload)
      (let ((h (make-bytevector 1 hdr-byte))
            (rl (%enc-rem-len-loop (bytevector-length payload) (quote ()))))
        (bytes-append h (bytes-append rl payload))))

    ;; Returns: bytevector of exact length `need`, 'eof on peer close, or #f on timeout/error.
    (define (%read-exact sd need timeout-ms acc)
      (let ((got (bytevector-length acc)))
        (if (>= got need)
            acc
            (let ((chunk (sock-recv sd (- need got) timeout-ms)))
              (cond
               ((not chunk) #f)
               ((= (bytevector-length chunk) 0) (quote eof))
               (else (%read-exact sd need timeout-ms (bytes-append acc chunk))))))))

    (define (%read-rem-len sd timeout-ms mult val)
      (let ((b (%read-exact sd 1 timeout-ms #u8())))
        (cond
         ((eq? b (quote eof)) (quote eof))
         ((not b) #f)
         (else
          (let ((d (bytevector-u8-ref b 0)))
            (let ((nv (+ val (* (modulo d 128) mult))))
              (if (< d 128)
                  nv
                  (if (> mult 2097152)
                      #f
                      (%read-rem-len sd timeout-ms (* mult 128) nv)))))))))

    (define (%bv-slice bv start end)
      (%bytevector-copy bv start end))

    (define (%decode-publish body rlen)
      (if (< rlen 2)
          (quote other)
          (let ((tlen (+ (* (bytevector-u8-ref body 0) 256)
                         (bytevector-u8-ref body 1))))
            (if (> (+ 2 tlen) rlen)
                (quote other)
                (cons (bytes->string (%bv-slice body 2 (+ 2 tlen)))
                      (bytes->string (%bv-slice body (+ 2 tlen) rlen)))))))

    (define (%decode-suback body rlen)
      (if (< rlen 3)
          (quote other)
          (let ((pid (+ (* (bytevector-u8-ref body 0) 256)
                        (bytevector-u8-ref body 1)))
                (rc (bytevector-u8-ref body 2)))
            (list (quote suback) pid rc))))

    ;; Read one complete MQTT control packet without desyncing the TCP stream.
    ;; Returns:
    ;;   (cons topic-str payload-str) for PUBLISH
    ;;   (list 'suback pid rc)        for SUBACK
    ;;   'pingresp                    for PINGRESP
    ;;   'eof                         on peer close
    ;;   #f                           on timeout or I/O error
    ;;   'other                       for other valid packets
    (define (%mqtt-read-packet sd timeout-ms)
      (let ((h (%read-exact sd 1 timeout-ms #u8())))
        (cond
         ((eq? h (quote eof)) (quote eof))
         ((not h) #f)
         (else
          (let ((ptype (quotient (bytevector-u8-ref h 0) 16))
                (rlen (%read-rem-len sd timeout-ms 1 0)))
            (cond
             ((eq? rlen (quote eof)) (quote eof))
             ((not rlen) #f)
             (else
              (let ((body (if (= rlen 0) #u8() (%read-exact sd rlen timeout-ms #u8()))))
                (cond
                 ((eq? body (quote eof)) (quote eof))
                 ((not body) #f)
                 ((= ptype 3) (%decode-publish body rlen))
                 ((= ptype 9) (%decode-suback body rlen))
                 ((= ptype 13) (quote pingresp))
                 (else (quote other)))))))))))

    ;; Connect to MQTT 3.1.1 broker (clean session, keepalive=60s).
    ;; Returns socket descriptor on success, #f on failure.
    (define (%mqtt-handshake sd client-id)
      (let ((vh (%encode-str "MQTT")))
        (let ((flags (make-bytevector 4 0)))
          (bytevector-u8-set! flags 0 4)
          (bytevector-u8-set! flags 1 2)
          (bytevector-u8-set! flags 2 0)
          (bytevector-u8-set! flags 3 60)
          (let ((pkt (%packet 16 (bytes-append vh (bytes-append flags (%encode-str client-id))))))
            (if (not (sock-send-all sd pkt))
                (begin (sock-close sd) #f)
                (let ((ack (%read-exact sd 4 3000 #u8())))
                  (if (and (bytevector? ack)
                           (= (bytevector-u8-ref ack 0) 32)
                           (= (bytevector-u8-ref ack 1) 2)
                           (= (bytevector-u8-ref ack 3) 0))
                      sd
                      (begin (sock-close sd) #f))))))))

    (define (mqtt-connect host port client-id)
      (let ((sd (sock-connect host port)))
        (if (not sd)
            #f
            (%mqtt-handshake sd client-id))))

    (define (mqtt-connect-tls host port client-id ca-pem)
      (let ((sd (sock-connect-tls host port ca-pem)))
        (if (not sd)
            #f
            (%mqtt-handshake sd client-id))))

    (define (mqtt-publish sd topic payload)
      (let ((pl (if (bytevector? payload) payload (string->bytes payload))))
        (let ((pkt (%packet 48 (bytes-append (%encode-str topic) pl))))
          (if (sock-send-all sd pkt) #t #f))))

    (define (%await-suback sd pid on-publish tries)
      (if (<= tries 0)
          #f
          (let ((pkt (%mqtt-read-packet sd 3000)))
            (cond
             ((eq? pkt (quote eof)) (quote eof))
             ((not pkt) #f)
             ((and (pair? pkt) (eq? (car pkt) (quote suback)))
              (let ((got-pid (car (cdr pkt)))
                    (rc (car (cdr (cdr pkt)))))
                (if (= got-pid pid)
                    (< rc 128)
                    (%await-suback sd pid on-publish (- tries 1)))))
             ((and (pair? pkt) (string? (car pkt)))
              (on-publish (car pkt) (cdr pkt))
              (%await-suback sd pid on-publish (- tries 1)))
             (else
              (%await-suback sd pid on-publish (- tries 1)))))))

    ;; Subscribe with explicit Packet ID (1..65535) and callback for any
    ;; in-flight PUBLISH arriving before SUBACK.
    ;; Returns #t on SUBACK success, 'eof on peer close, #f on failure/reject.
    (define (mqtt-subscribe-ex sd topic pid on-publish)
      (if (or (< pid 1) (> pid 65535))
          #f
          (let ((pid-bv (%u16-bv pid))
                (qos (make-bytevector 1 0)))
            (let ((pkt (%packet 130 (bytes-append pid-bv (bytes-append (%encode-str topic) qos)))))
              (if (not (sock-send-all sd pkt))
                  #f
                  (%await-suback sd pid on-publish 16))))))

    (define (mqtt-subscribe sd topic)
      (let ((res (mqtt-subscribe-ex sd topic 1 (lambda (t p) #t))))
        (eq? res #t)))

    (define (mqtt-ping sd)
      (let ((pkt (make-bytevector 2 0)))
        (bytevector-u8-set! pkt 0 192)
        (if (sock-send-all sd pkt) #t #f)))

    (define (mqtt-disconnect sd)
      (let ((pkt (make-bytevector 2 0)))
        (bytevector-u8-set! pkt 0 224)
        (sock-send-all sd pkt)
        (sock-close sd)))

    ;; Poll next incoming packet. Returns:
    ;;   (cons topic-str payload-str) for PUBLISH
    ;;   'pingresp                    for PINGRESP
    ;;   'eof                         on peer close
    ;;   #f                           on timeout or error
    ;;   'other                       for other packets
    (define (mqtt-poll sd timeout-ms)
      (let ((pkt (%mqtt-read-packet sd timeout-ms)))
        (if (and (pair? pkt) (eq? (car pkt) (quote suback)))
            (quote other)
            pkt)))))
