;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2026
;;      "Mu Lei" known as "NalaGinrut" <mulei@gnu.org>
;;  Laco is free software: you can redistribute it and/or modify
;;  it under the terms of the GNU General Public License published
;;  by the Free Software Foundation, either version 3 of the License,
;;  or (at your option) any later version.
;;
;;  Laco is distributed in the hope that it will be useful, but WITHOUT
;;  ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
;;  or FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public
;;  License for more details.
;;
;;  You should have received a copy of the GNU General Public License
;;  along with this program. If not, see <http://www.gnu.org/licenses/>.

;; R7RS-small (scheme char) for laco / animula-ng (ASCII 8-bit char model).
;; Pure exact-integer operations; valid in both `full' and `kernel' tiers.

(define-library (scheme char)
  (laco-tier full kernel)
  (laco-category data)
  (export
   char-alphabetic? char-numeric? char-whitespace?
   char-upper-case? char-lower-case?
   digit-value
   char-upcase char-downcase char-foldcase
   char-ci=? char-ci<? char-ci>? char-ci<=? char-ci>=?
   string-upcase string-downcase string-foldcase
   string-ci=? string-ci<? string-ci>? string-ci<=? string-ci>=?)
  (import (scheme base))
  (begin
    (define (char-upper-case? c)
      (let ((n (char->integer c)))
        (and (>= n 65) (<= n 90))))

    (define (char-lower-case? c)
      (let ((n (char->integer c)))
        (and (>= n 97) (<= n 122))))

    (define (char-alphabetic? c)
      (or (char-upper-case? c) (char-lower-case? c)))

    (define (char-numeric? c)
      (let ((n (char->integer c)))
        (and (>= n 48) (<= n 57))))

    (define (char-whitespace? c)
      (let ((n (char->integer c)))
        (or (= n 32) (= n 9) (= n 10) (= n 11) (= n 12) (= n 13))))

    (define (digit-value c)
      (let ((n (char->integer c)))
        (if (and (>= n 48) (<= n 57))
            (- n 48)
            #f)))

    (define (char-upcase c)
      (let ((n (char->integer c)))
        (if (and (>= n 97) (<= n 122))
            (integer->char (- n 32))
            c)))

    (define (char-downcase c)
      (let ((n (char->integer c)))
        (if (and (>= n 65) (<= n 90))
            (integer->char (+ n 32))
            c)))

    (define (char-foldcase c)
      (char-downcase c))

    (define (char-ci-cmp cmp c1 c2 rest)
      (let lp ((a (char->integer (char-foldcase c1)))
               (b (char->integer (char-foldcase c2)))
               (xs rest))
        (if (cmp a b)
            (if (null? xs)
                #t
                (lp b (char->integer (char-foldcase (car xs))) (cdr xs)))
            #f)))

    (define (char-ci=? c1 c2 . rest) (char-ci-cmp = c1 c2 rest))
    (define (char-ci<? c1 c2 . rest) (char-ci-cmp < c1 c2 rest))
    (define (char-ci>? c1 c2 . rest) (char-ci-cmp > c1 c2 rest))
    (define (char-ci<=? c1 c2 . rest) (char-ci-cmp <= c1 c2 rest))
    (define (char-ci>=? c1 c2 . rest) (char-ci-cmp >= c1 c2 rest))

    (define (string-map-chars f s)
      (let* ((len (string-length s))
             (out (make-string len #\space)))
        (let lp ((i 0))
          (if (= i len)
              out
              (begin
                (string-set! out i (f (string-ref s i)))
                (lp (+ i 1)))))))

    (define (string-upcase s) (string-map-chars char-upcase s))
    (define (string-downcase s) (string-map-chars char-downcase s))
    (define (string-foldcase s) (string-map-chars char-foldcase s))

    ;; Returns -1 if s1 < s2, 0 if s1 = s2, 1 if s1 > s2 (case-folded).
    (define (string-ci-compare s1 s2)
      (let ((n1 (string-length s1))
            (n2 (string-length s2)))
        (let lp ((i 0))
          (cond
           ((and (= i n1) (= i n2)) 0)
           ((= i n1) -1)
           ((= i n2) 1)
           (else
            (let ((c1 (char->integer (char-foldcase (string-ref s1 i))))
                  (c2 (char->integer (char-foldcase (string-ref s2 i)))))
              (cond
               ((< c1 c2) -1)
               ((> c1 c2) 1)
               (else (lp (+ i 1))))))))))

    (define (string-ci-chain pred s1 s2 rest)
      (let lp ((a s1) (b s2) (xs rest))
        (if (pred (string-ci-compare a b) 0)
            (if (null? xs)
                #t
                (lp b (car xs) (cdr xs)))
            #f)))

    (define (string-ci=? s1 s2 . rest) (string-ci-chain = s1 s2 rest))
    (define (string-ci<? s1 s2 . rest) (string-ci-chain < s1 s2 rest))
    (define (string-ci>? s1 s2 . rest) (string-ci-chain > s1 s2 rest))
    (define (string-ci<=? s1 s2 . rest) (string-ci-chain <= s1 s2 rest))
    (define (string-ci>=? s1 s2 . rest) (string-ci-chain >= s1 s2 rest))))
