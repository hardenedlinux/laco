;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2027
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

;; (srfi 28) -- Basic Format Strings (~a, ~s, ~%, ~~).

(define-library (srfi 28)
  (laco-tier full)
  (export format)
  (import (scheme base))
  (begin
    (define (%fmt-display sp v)
      (cond
       ((string? v) (write-string v sp))
       ((char? v) (write-char v sp))
       ((number? v) (write-string (number->string v) sp))
       ((boolean? v) (write-string (if v "#t" "#f") sp))
       ((null? v) (write-string "()" sp))
       ((symbol? v) (write-string (symbol->string v) sp))
       ((pair? v)
        (write-char #\( sp)
        (%fmt-write-pair sp v #f)
        (write-char #\) sp))
       ((vector? v)
        (write-string "#(" sp)
        (let ((n (vector-length v)))
          (do ((i 0 (+ i 1))) ((= i n))
            (when (> i 0) (write-char #\space sp))
            (%fmt-display sp (vector-ref v i))))
        (write-char #\) sp))
       (else (write-string "#<obj>" sp))))
    (define (%fmt-write sp v)
      (cond
       ((string? v)
        (write-char #\" sp)
        (write-string v sp)
        (write-char #\" sp))
       ((char? v)
        (write-string "#\\" sp)
        (write-char v sp))
       ((pair? v)
        (write-char #\( sp)
        (%fmt-write-pair sp v #t)
        (write-char #\) sp))
       ((vector? v)
        (write-string "#(" sp)
        (let ((n (vector-length v)))
          (do ((i 0 (+ i 1))) ((= i n))
            (when (> i 0) (write-char #\space sp))
            (%fmt-write sp (vector-ref v i))))
        (write-char #\) sp))
       (else (%fmt-display sp v))))
    (define (%fmt-write-pair sp p quoted?)
      (if quoted? (%fmt-write sp (car p)) (%fmt-display sp (car p)))
      (let ((d (cdr p)))
        (cond
         ((null? d) #t)
         ((pair? d) (write-char #\space sp) (%fmt-write-pair sp d quoted?))
         (else
          (write-string " . " sp)
          (if quoted? (%fmt-write sp d) (%fmt-display sp d))))))
    (define (format fmt . args)
      (let ((sp (open-output-string))
            (len (string-length fmt)))
        (let loop ((i 0) (xs args))
          (cond
           ((>= i len)
            (let ((s (get-output-string sp)))
              (close-output-port sp)
              s))
           ((char=? (string-ref fmt i) #\~)
            (if (>= (+ i 1) len)
                (error "format: incomplete escape" fmt)
                (let ((spec (string-ref fmt (+ i 1))))
                  (cond
                   ((char=? spec #\%)
                    (write-char #\newline sp)
                    (loop (+ i 2) xs))
                   ((char=? spec #\~)
                    (write-char #\~ sp)
                    (loop (+ i 2) xs))
                   ((or (char=? spec #\a) (char=? spec #\A))
                    (if (null? xs)
                        (error "format: missing argument for ~a" fmt)
                        (begin (%fmt-display sp (car xs))
                               (loop (+ i 2) (cdr xs)))))
                   ((or (char=? spec #\s) (char=? spec #\S))
                    (if (null? xs)
                        (error "format: missing argument for ~s" fmt)
                        (begin (%fmt-write sp (car xs))
                               (loop (+ i 2) (cdr xs)))))
                   (else (error "format: unsupported directive" spec))))))
           (else
            (write-char (string-ref fmt i) sp)
            (loop (+ i 1) xs))))))))
