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

;; (animula json) -- compact pure-Scheme JSON serializer and parser for
;; IoT payloads (integers, booleans, 'null, strings, vectors, alists).

(define-library (animula json)
  (laco-tier full)
  (export
   json-stringify
   json-parse
   json-ref)
  (import (scheme base))
  (begin
    ;; Pure-Scheme integer <-> decimal string helpers.
    (define (%pos-int->str n acc)
      (if (= n 0)
          (list->string acc)
          (%pos-int->str (quotient n 10)
                         (cons (integer->char (+ 48 (modulo n 10))) acc))))

    (define (%int->str n)
      (cond
       ((= n 0) "0")
       ((< n 0) (string-append "-" (%pos-int->str (- 0 n) (quote ()))))
       (else (%pos-int->str n (quote ())))))

    (define (%escape-chars s i n acc)
      (if (>= i n)
          (list->string (reverse acc))
          (let ((c (string-ref s i)))
            (let ((code (char->integer c)))
              (cond
               ((= code 34) (%escape-chars s (+ i 1) n (cons #\" (cons #\\ acc))))
               ((= code 92) (%escape-chars s (+ i 1) n (cons #\\ (cons #\\ acc))))
               ((= code 10) (%escape-chars s (+ i 1) n (cons #\n (cons #\\ acc))))
               ((= code 13) (%escape-chars s (+ i 1) n (cons #\r (cons #\\ acc))))
               ((= code 9)  (%escape-chars s (+ i 1) n (cons #\t (cons #\\ acc))))
               (else (%escape-chars s (+ i 1) n (cons c acc))))))))

    (define (%quote-str s)
      (string-append "\"" (%escape-chars s 0 (string-length s) (quote ())) "\""))

    (define (%join-strs xs acc)
      (if (null? xs)
          acc
          (if (string=? acc "")
              (%join-strs (cdr xs) (car xs))
              (%join-strs (cdr xs) (string-append acc "," (car xs))))))

    (define (%vec-items v i n acc ser)
      (if (>= i n)
          (reverse acc)
          (%vec-items v (+ i 1) n (cons (ser (vector-ref v i)) acc) ser)))

    (define (%alist-items xs acc ser)
      (if (null? xs)
          (reverse acc)
          (let ((pair (car xs)))
            (%alist-items
             (cdr xs)
             (cons (string-append (%quote-str (car pair)) ":" (ser (cdr pair)))
                   acc)
             ser))))

    (define (%alist? x)
      (if (null? x)
          #f
          (if (pair? x)
              (let ((head (car x)))
                (if (pair? head)
                    (string? (car head))
                    #f))
              #f)))

    (define (json-stringify x)
      (cond
       ((eq? x (quote null)) "null")
       ((eq? x #t) "true")
       ((eq? x #f) "false")
       ((integer? x) (%int->str x))
       ((string? x) (%quote-str x))
       ((vector? x)
        (string-append "[" (%join-strs (%vec-items x 0 (vector-length x) (quote ()) json-stringify) "") "]"))
       ((null? x) "[]")
       ((%alist? x)
        (string-append "{" (%join-strs (%alist-items x (quote ()) json-stringify) "") "}"))
       (else "null")))

    ;; Parser helpers: each returns (cons value next-pos) or #f.
    (define (%ws? code)
      (or (= code 32) (= code 9) (= code 10) (= code 13)))

    (define (%skip-ws s pos n)
      (if (>= pos n)
          pos
          (if (%ws? (char->integer (string-ref s pos)))
              (%skip-ws s (+ pos 1) n)
              pos)))

    (define (%match-lit s pos n lit)
      (let ((llen (string-length lit)))
        (if (> (+ pos llen) n)
            #f
            (if (string=? (substring s pos (+ pos llen)) lit)
                (+ pos llen)
                #f))))

    (define (%parse-str-chars s pos n acc)
      (if (>= pos n)
          #f
          (let ((c (string-ref s pos)))
            (let ((code (char->integer c)))
              (cond
               ((= code 34) (cons (list->string (reverse acc)) (+ pos 1)))
               ((= code 92)
                (if (>= (+ pos 1) n)
                    #f
                    (let ((ec (char->integer (string-ref s (+ pos 1)))))
                      (cond
                       ((= ec 34)  (%parse-str-chars s (+ pos 2) n (cons #\" acc)))
                       ((= ec 92)  (%parse-str-chars s (+ pos 2) n (cons #\\ acc)))
                       ((= ec 47)  (%parse-str-chars s (+ pos 2) n (cons #\/ acc)))
                       ((= ec 110) (%parse-str-chars s (+ pos 2) n (cons (integer->char 10) acc)))
                       ((= ec 114) (%parse-str-chars s (+ pos 2) n (cons (integer->char 13) acc)))
                       ((= ec 116) (%parse-str-chars s (+ pos 2) n (cons (integer->char 9) acc)))
                       (else #f)))))
               (else (%parse-str-chars s (+ pos 1) n (cons c acc))))))))

    (define (%parse-digits s pos n acc seen)
      (if (>= pos n)
          (if seen (cons acc pos) #f)
          (let ((code (char->integer (string-ref s pos))))
            (if (and (>= code 48) (<= code 57))
                (%parse-digits s (+ pos 1) n (+ (* acc 10) (- code 48)) #t)
                (if seen (cons acc pos) #f)))))

    (define (%parse-int s pos n)
      (if (>= pos n)
          #f
          (if (= (char->integer (string-ref s pos)) 45)
              (let ((res (%parse-digits s (+ pos 1) n 0 #f)))
                (if res (cons (- 0 (car res)) (cdr res)) #f))
              (%parse-digits s pos n 0 #f))))

    (define (%parse-array-loop s pos n acc pval)
      (let ((p (%skip-ws s pos n)))
        (if (>= p n)
            #f
            (if (= (char->integer (string-ref s p)) 93)
                (cons (list->vector (reverse acc)) (+ p 1))
                (let ((item (pval s p n)))
                  (if (not item)
                      #f
                      (let ((p2 (%skip-ws s (cdr item) n)))
                        (if (>= p2 n)
                            #f
                            (let ((c2 (char->integer (string-ref s p2))))
                              (cond
                               ((= c2 44)
                                (%parse-array-loop s (+ p2 1) n (cons (car item) acc) pval))
                               ((= c2 93)
                                (cons (list->vector (reverse (cons (car item) acc))) (+ p2 1)))
                               (else #f)))))))))))

    (define (%parse-obj-loop s pos n acc pval)
      (let ((p (%skip-ws s pos n)))
        (if (>= p n)
            #f
            (if (= (char->integer (string-ref s p)) 125)
                (cons (reverse acc) (+ p 1))
                (if (not (= (char->integer (string-ref s p)) 34))
                    #f
                    (let ((kres (%parse-str-chars s (+ p 1) n (quote ()))))
                      (if (not kres)
                          #f
                          (let ((pcol (%skip-ws s (cdr kres) n)))
                            (if (or (>= pcol n) (not (= (char->integer (string-ref s pcol)) 58)))
                                #f
                                (let ((vres (pval s (+ pcol 1) n)))
                                  (if (not vres)
                                      #f
                                      (let ((p2 (%skip-ws s (cdr vres) n)))
                                        (if (>= p2 n)
                                            #f
                                            (let ((c2 (char->integer (string-ref s p2)))
                                                  (entry (cons (car kres) (car vres))))
                                              (cond
                                               ((= c2 44)
                                                (%parse-obj-loop s (+ p2 1) n (cons entry acc) pval))
                                               ((= c2 125)
                                                (cons (reverse (cons entry acc)) (+ p2 1)))
                                               (else #f))))))))))))))))

    (define (%parse-val s pos n)
      (let ((p (%skip-ws s pos n)))
        (if (>= p n)
            #f
            (let ((code (char->integer (string-ref s p))))
              (cond
               ((= code 34) (%parse-str-chars s (+ p 1) n (quote ())))
               ((= code 91) (%parse-array-loop s (+ p 1) n (quote ()) %parse-val))
               ((= code 123) (%parse-obj-loop s (+ p 1) n (quote ()) %parse-val))
               ((= code 116)
                (let ((end (%match-lit s p n "true")))
                  (if end (cons #t end) #f)))
               ((= code 102)
                (let ((end (%match-lit s p n "false")))
                  (if end (cons #f end) #f)))
               ((= code 110)
                (let ((end (%match-lit s p n "null")))
                  (if end (cons (quote null) end) #f)))
               ((or (= code 45) (and (>= code 48) (<= code 57)))
                (%parse-int s p n))
               (else #f))))))

    (define (json-parse s)
      (if (not (string? s))
          #f
          (let ((n (string-length s)))
            (let ((res (%parse-val s 0 n)))
              (if (not res)
                  #f
                  (if (= (%skip-ws s (cdr res) n) n)
                      (car res)
                      #f))))))

    (define (%assoc-str xs key default)
      (if (null? xs)
          default
          (let ((pair (car xs)))
            (if (equal? (car pair) key)
                (cdr pair)
                (%assoc-str (cdr xs) key default)))))

    (define (json-ref obj key default)
      (if (list? obj)
          (%assoc-str obj key default)
          default))))
