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

;; (animula net) -- TCP socket helpers over VOS descriptor primitives.

(define-library (animula net)
  (laco-tier full)
  (export
   sock-connect
   sock-connect-tls
   sock-listen
   sock-accept
   sock-recv
   sock-send
   sock-close
   sock-send-all
   sock-recv-all
   bytes->string
   string->bytes
   bytes-append)
  (import (scheme base)
          (only (laco core)
                %bytevector-copy
                sock-connect
                sock-connect-tls
                sock-listen
                sock-accept
                sock-recv
                sock-send
                sock-close))
  (begin
    (define (bytes->string bv)
      (let ((n (bytevector-length bv)))
        (let loop ((i (- n 1)) (acc (quote ())))
          (if (< i 0)
              (list->string acc)
              (loop (- i 1) (cons (integer->char (bytevector-u8-ref bv i)) acc))))))

    (define (string->bytes s)
      (let* ((n (string-length s))
             (bv (make-bytevector n 0)))
        (let loop ((i 0))
          (if (>= i n)
              bv
              (begin
                (bytevector-u8-set! bv i (char->integer (string-ref s i)))
                (loop (+ i 1)))))))

    (define (bytes-append a b)
      (let* ((la (bytevector-length a))
             (lb (bytevector-length b))
             (out (make-bytevector (+ la lb) 0)))
        (bytevector-copy! out 0 a 0 la)
        (bytevector-copy! out la b 0 lb)
        out))

    (define (%slice-bv bv off end total)
      (if (= off 0)
          (if (= end total) bv (%bytevector-copy bv off end))
          (%bytevector-copy bv off end)))

    (define (sock-send-all sd data)
      (let ((bv (if (bytevector? data) data (string->bytes data))))
        (let ((total (bytevector-length bv)))
          (let loop ((off 0))
            (if (>= off total)
                total
                (let* ((step (min (- total off) 512))
                       (chunk (%slice-bv bv off (+ off step) total))
                       (n (sock-send sd chunk)))
                  (if (if n (> n 0) #f)
                      (loop (+ off n))
                      #f)))))))

    (define (sock-recv-all sd max-total timeout-ms)
      (let loop ((acc #u8()))
        (if (>= (bytevector-length acc) max-total)
            acc
            (let* ((rem (- max-total (bytevector-length acc)))
                   (want (if (> rem 512) 512 rem))
                   (chunk (sock-recv sd want timeout-ms)))
              (cond
               ((not chunk) acc)
               ((= (bytevector-length chunk) 0) acc)
               (else (loop (bytes-append acc chunk))))))))))
