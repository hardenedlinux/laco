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

;; (srfi 151) -- Bitwise Operations (full and kernel tier).

(define-library (srfi 151)
  (export
   bitwise-not bitwise-and bitwise-ior bitwise-xor bitwise-eqv
   bitwise-nand bitwise-nor bitwise-andc1 bitwise-andc2
   bitwise-orc1 bitwise-orc2 arithmetic-shift
   bit-count integer-length bitwise-if
   bit-set? copy-bit bit-swap any-bit-set? every-bit-set?
   first-set-bit
   bit-field bit-field-any? bit-field-every?
   bit-field-clear bit-field-set bit-field-replace
   bit-field-rotate bit-field-reverse
   bits->list list->bits bits->vector vector->bits bits
   bitwise-fold bitwise-for-each)
  (import (scheme base)
          (only (laco core)
                bitwise-and bitwise-ior bitwise-xor
                bitwise-not arithmetic-shift))
  (laco-inline
   (bitwise-and fold bitwise-and -1)
   (bitwise-ior fold bitwise-ior 0)
   (bitwise-xor fold bitwise-xor 0))
  (begin
    (define (bitwise-and . xs)
      (let loop ((ls xs) (acc -1))
        (if (null? ls) acc (loop (cdr ls) (bitwise-and acc (car ls))))))
    (define (bitwise-ior . xs)
      (let loop ((ls xs) (acc 0))
        (if (null? ls) acc (loop (cdr ls) (bitwise-ior acc (car ls))))))
    (define (bitwise-xor . xs)
      (let loop ((ls xs) (acc 0))
        (if (null? ls) acc (loop (cdr ls) (bitwise-xor acc (car ls))))))
    (define (bitwise-eqv . xs)
      (let loop ((ls xs) (acc -1))
        (if (null? ls) acc (loop (cdr ls) (bitwise-not (bitwise-xor acc (car ls)))))))
    (define (bitwise-nand i j) (bitwise-not (bitwise-and i j)))
    (define (bitwise-nor i j) (bitwise-not (bitwise-ior i j)))
    (define (bitwise-andc1 i j) (bitwise-and (bitwise-not i) j))
    (define (bitwise-andc2 i j) (bitwise-and i (bitwise-not j)))
    (define (bitwise-orc1 i j) (bitwise-ior (bitwise-not i) j))
    (define (bitwise-orc2 i j) (bitwise-ior i (bitwise-not j)))
    (define (%popcount-u32 n)
      (let loop ((v n) (c 0))
        (if (= v 0)
            c
            (loop (bitwise-and v (- v 1)) (+ c 1)))))
    (define (bit-count i)
      (if (>= i 0) (%popcount-u32 i) (%popcount-u32 (bitwise-not i))))
    (define (integer-length i)
      (let ((v (if (< i 0) (bitwise-not i) i)))
        (let loop ((x v) (k 0))
          (if (= x 0) k (loop (arithmetic-shift x -1) (+ k 1))))))
    (define (bitwise-if mask i j)
      (bitwise-ior (bitwise-and mask i) (bitwise-and (bitwise-not mask) j)))
    (define (bit-set? index i)
      (not (= (bitwise-and i (arithmetic-shift 1 index)) 0)))
    (define (copy-bit index i boolean)
      (let ((m (arithmetic-shift 1 index)))
        (if boolean (bitwise-ior i m) (bitwise-and i (bitwise-not m)))))
    (define (bit-swap i1 i2 n)
      (let ((b1 (bit-set? i1 n)) (b2 (bit-set? i2 n)))
        (copy-bit i2 (copy-bit i1 n b2) b1)))
    (define (any-bit-set? test-bits i)
      (not (= (bitwise-and test-bits i) 0)))
    (define (every-bit-set? test-bits i)
      (= (bitwise-and test-bits i) test-bits))
    (define (first-set-bit i)
      (if (= i 0)
          -1
          (let loop ((x i) (k 0))
            (if (not (= (bitwise-and x 1) 0))
                k
                (loop (arithmetic-shift x -1) (+ k 1))))))
    (define (%mask start end)
      (bitwise-not (arithmetic-shift -1 (- end start))))
    (define (bit-field i start end)
      (bitwise-and (arithmetic-shift i (- start)) (%mask start end)))
    (define (bit-field-any? i start end)
      (not (= (bitwise-and (arithmetic-shift i (- start)) (%mask start end)) 0)))
    (define (bit-field-every? i start end)
      (let ((m (%mask start end)))
        (= (bitwise-and (arithmetic-shift i (- start)) m) m)))
    (define (bit-field-clear i start end)
      (let ((m (arithmetic-shift (%mask start end) start)))
        (bitwise-and i (bitwise-not m))))
    (define (bit-field-set i start end)
      (bitwise-ior i (arithmetic-shift (%mask start end) start)))
    (define (bit-field-replace dst src start end)
      (let ((m (%mask start end)))
        (bitwise-ior (bitwise-and dst (bitwise-not (arithmetic-shift m start)))
                     (arithmetic-shift (bitwise-and src m) start))))
    (define (bit-field-rotate i count start end)
      (let ((w (- end start)))
        (if (<= w 1)
            i
            (let* ((k (modulo count w))
                   (f (bit-field i start end))
                   (rot (bitwise-and (bitwise-ior (arithmetic-shift f k)
                                                  (arithmetic-shift f (- k w)))
                                     (%mask start end))))
              (bit-field-replace i rot start end)))))
    (define (bit-field-reverse i start end)
      (let ((w (- end start)))
        (let loop ((k 0) (src (bit-field i start end)) (dst 0))
          (if (= k w)
              (bit-field-replace i dst start end)
              (loop (+ k 1)
                    (arithmetic-shift src -1)
                    (bitwise-ior (arithmetic-shift dst 1) (bitwise-and src 1)))))))
    (define (bits->list i . o)
      (let ((n (if (pair? o) (car o) (integer-length i))))
        (let loop ((k (- n 1)) (acc '()))
          (if (< k 0) acc (loop (- k 1) (cons (bit-set? k i) acc))))))
    (define (list->bits bs)
      (let loop ((ls bs) (k 0) (acc 0))
        (if (null? ls)
            acc
            (loop (cdr ls) (+ k 1) (if (car ls) (bitwise-ior acc (arithmetic-shift 1 k)) acc)))))
    (define (bits . bs) (list->bits bs))
    (define (bits->vector i . o)
      (list->vector (if (pair? o) (bits->list i (car o)) (bits->list i))))
    (define (vector->bits v)
      (list->bits (vector->list v)))
    (define (bitwise-fold proc seed i)
      (let ((n (integer-length i)))
        (let loop ((k 0) (acc seed))
          (if (= k n) acc (loop (+ k 1) (proc (bit-set? k i) acc))))))
    (define (bitwise-for-each proc i)
      (let ((n (integer-length i)))
        (let loop ((k 0))
          (when (< k n) (proc (bit-set? k i)) (loop (+ k 1))))))))
