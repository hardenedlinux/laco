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

;; (srfi 4) -- Homogeneous numeric vectors (little-endian bytevector-backed).

(define-library (srfi 4)
  (laco-tier full)
  (export
   u8vector? make-u8vector u8vector u8vector-length u8vector-ref u8vector-set!
   u8vector->list list->u8vector
   s8vector? make-s8vector s8vector s8vector-length s8vector-ref s8vector-set!
   s8vector->list list->s8vector
   u16vector? make-u16vector u16vector u16vector-length u16vector-ref u16vector-set!
   u16vector->list list->u16vector
   s16vector? make-s16vector s16vector s16vector-length s16vector-ref s16vector-set!
   s16vector->list list->s16vector
   u32vector? make-u32vector u32vector u32vector-length u32vector-ref u32vector-set!
   u32vector->list list->u32vector
   s32vector? make-s32vector s32vector s32vector-length s32vector-ref s32vector-set!
   s32vector->list list->s32vector)
  (import (scheme base) (srfi 151))
  (begin
    (define-record-type <hvec>
      (%make-hv tag bv)
      %hv?
      (tag %hv-tag)
      (bv %hv-bv))
    ;; u8
    (define (u8vector? x) (and (%hv? x) (eq? (%hv-tag x) 'u8)))
    (define (make-u8vector n . o)
      (%make-hv 'u8 (make-bytevector n (if (pair? o) (car o) 0))))
    (define (u8vector-length v) (bytevector-length (%hv-bv v)))
    (define (u8vector-ref v i) (bytevector-u8-ref (%hv-bv v) i))
    (define (u8vector-set! v i x) (bytevector-u8-set! (%hv-bv v) i x))
    (define (list->u8vector ls)
      (let* ((n (length ls)) (v (make-u8vector n)))
        (let lp ((i 0) (xs ls)) (if (null? xs) v (begin (u8vector-set! v i (car xs)) (lp (+ i 1) (cdr xs)))))))
    (define (u8vector . xs) (list->u8vector xs))
    (define (u8vector->list v)
      (let lp ((i (- (u8vector-length v) 1)) (acc '()))
        (if (< i 0) acc (lp (- i 1) (cons (u8vector-ref v i) acc)))))
    ;; s8
    (define (s8vector? x) (and (%hv? x) (eq? (%hv-tag x) 's8)))
    (define (s8vector-set! v i x) (bytevector-u8-set! (%hv-bv v) i (bitwise-and x 255)))
    (define (s8vector-ref v i)
      (let ((b (bytevector-u8-ref (%hv-bv v) i))) (if (>= b 128) (- b 256) b)))
    (define (make-s8vector n . o)
      (%make-hv 's8 (make-bytevector n (bitwise-and (if (pair? o) (car o) 0) 255))))
    (define (s8vector-length v) (bytevector-length (%hv-bv v)))
    (define (list->s8vector ls)
      (let* ((n (length ls)) (v (make-s8vector n)))
        (let lp ((i 0) (xs ls)) (if (null? xs) v (begin (s8vector-set! v i (car xs)) (lp (+ i 1) (cdr xs)))))))
    (define (s8vector . xs) (list->s8vector xs))
    (define (s8vector->list v)
      (let lp ((i (- (s8vector-length v) 1)) (acc '()))
        (if (< i 0) acc (lp (- i 1) (cons (s8vector-ref v i) acc)))))
    ;; u16
    (define (u16vector? x) (and (%hv? x) (eq? (%hv-tag x) 'u16)))
    (define (u16vector-set! v i x)
      (let ((bv (%hv-bv v)) (o (* i 2)))
        (bytevector-u8-set! bv o (bitwise-and x 255))
        (bytevector-u8-set! bv (+ o 1) (bitwise-and (arithmetic-shift x -8) 255))))
    (define (u16vector-ref v i)
      (let ((bv (%hv-bv v)) (o (* i 2)))
        (bitwise-ior (bytevector-u8-ref bv o)
                     (arithmetic-shift (bytevector-u8-ref bv (+ o 1)) 8))))
    (define (make-u16vector n . o)
      (let ((v (%make-hv 'u16 (make-bytevector (* n 2) 0)))
            (fill (if (pair? o) (car o) 0)))
        (unless (= fill 0) (do ((i 0 (+ i 1))) ((= i n)) (u16vector-set! v i fill)))
        v))
    (define (u16vector-length v) (quotient (bytevector-length (%hv-bv v)) 2))
    (define (list->u16vector ls)
      (let* ((n (length ls)) (v (make-u16vector n)))
        (let lp ((i 0) (xs ls)) (if (null? xs) v (begin (u16vector-set! v i (car xs)) (lp (+ i 1) (cdr xs)))))))
    (define (u16vector . xs) (list->u16vector xs))
    (define (u16vector->list v)
      (let lp ((i (- (u16vector-length v) 1)) (acc '()))
        (if (< i 0) acc (lp (- i 1) (cons (u16vector-ref v i) acc)))))
    ;; s16
    (define (s16vector? x) (and (%hv? x) (eq? (%hv-tag x) 's16)))
    (define (s16vector-set! v i x) (u16vector-set! v i (bitwise-and x #xFFFF)))
    (define (s16vector-ref v i)
      (let ((u (u16vector-ref v i))) (if (>= u 32768) (- u 65536) u)))
    (define (make-s16vector n . o)
      (let ((v (%make-hv 's16 (make-bytevector (* n 2) 0)))
            (fill (if (pair? o) (car o) 0)))
        (unless (= fill 0) (do ((i 0 (+ i 1))) ((= i n)) (s16vector-set! v i fill)))
        v))
    (define (s16vector-length v) (quotient (bytevector-length (%hv-bv v)) 2))
    (define (list->s16vector ls)
      (let* ((n (length ls)) (v (make-s16vector n)))
        (let lp ((i 0) (xs ls)) (if (null? xs) v (begin (s16vector-set! v i (car xs)) (lp (+ i 1) (cdr xs)))))))
    (define (s16vector . xs) (list->s16vector xs))
    (define (s16vector->list v)
      (let lp ((i (- (s16vector-length v) 1)) (acc '()))
        (if (< i 0) acc (lp (- i 1) (cons (s16vector-ref v i) acc)))))
    ;; u32/s32
    (define (s32vector? x) (and (%hv? x) (eq? (%hv-tag x) 's32)))
    (define (u32vector? x) (and (%hv? x) (eq? (%hv-tag x) 'u32)))
    (define (s32vector-set! v i x)
      (let ((bv (%hv-bv v)) (o (* i 4)))
        (bytevector-u8-set! bv o (bitwise-and x 255))
        (bytevector-u8-set! bv (+ o 1) (bitwise-and (arithmetic-shift x -8) 255))
        (bytevector-u8-set! bv (+ o 2) (bitwise-and (arithmetic-shift x -16) 255))
        (bytevector-u8-set! bv (+ o 3) (bitwise-and (arithmetic-shift x -24) 255))))
    (define (s32vector-ref v i)
      (let ((bv (%hv-bv v)) (o (* i 4)))
        (bitwise-ior (bytevector-u8-ref bv o)
                     (arithmetic-shift (bytevector-u8-ref bv (+ o 1)) 8)
                     (arithmetic-shift (bytevector-u8-ref bv (+ o 2)) 16)
                     (arithmetic-shift (bytevector-u8-ref bv (+ o 3)) 24))))
    (define (u32vector-set! v i x) (s32vector-set! v i x))
    (define (u32vector-ref v i) (s32vector-ref v i))
    (define (make-s32vector n . o)
      (let ((v (%make-hv 's32 (make-bytevector (* n 4) 0)))
            (fill (if (pair? o) (car o) 0)))
        (unless (= fill 0) (do ((i 0 (+ i 1))) ((= i n)) (s32vector-set! v i fill)))
        v))
    (define (make-u32vector n . o)
      (let ((v (%make-hv 'u32 (make-bytevector (* n 4) 0)))
            (fill (if (pair? o) (car o) 0)))
        (unless (= fill 0) (do ((i 0 (+ i 1))) ((= i n)) (u32vector-set! v i fill)))
        v))
    (define (s32vector-length v) (quotient (bytevector-length (%hv-bv v)) 4))
    (define (u32vector-length v) (quotient (bytevector-length (%hv-bv v)) 4))
    (define (list->s32vector ls)
      (let* ((n (length ls)) (v (make-s32vector n)))
        (let lp ((i 0) (xs ls)) (if (null? xs) v (begin (s32vector-set! v i (car xs)) (lp (+ i 1) (cdr xs)))))))
    (define (s32vector . xs) (list->s32vector xs))
    (define (s32vector->list v)
      (let lp ((i (- (s32vector-length v) 1)) (acc '()))
        (if (< i 0) acc (lp (- i 1) (cons (s32vector-ref v i) acc)))))
    (define (list->u32vector ls)
      (let* ((n (length ls)) (v (make-u32vector n)))
        (let lp ((i 0) (xs ls)) (if (null? xs) v (begin (u32vector-set! v i (car xs)) (lp (+ i 1) (cdr xs)))))))
    (define (u32vector . xs) (list->u32vector xs))
    (define (u32vector->list v)
      (let lp ((i (- (u32vector-length v) 1)) (acc '()))
        (if (< i 0) acc (lp (- i 1) (cons (u32vector-ref v i) acc)))))))
