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

;; (srfi 69) -- Basic Hash Tables.

(define-library (srfi 69)
  (laco-tier full)
  (export
   make-hash-table hash-table? alist->hash-table
   hash-table-equivalence-function hash-table-hash-function
   hash-table-ref hash-table-ref/default
   hash-table-set! hash-table-delete! hash-table-exists?
   hash-table-update! hash-table-update!/default
   hash-table-size hash-table-keys hash-table-values
   hash-table-walk hash-table-fold hash-table->alist
   hash-table-copy hash-table-merge!
   hash string-hash string-ci-hash hash-by-identity)
  (import (scheme base) (scheme char) (srfi 151))
  (begin
    (define-record-type <hash-table>
      (%make-ht eq-fn hash-fn buckets count)
      hash-table?
      (eq-fn hash-table-equivalence-function)
      (hash-fn hash-table-hash-function)
      (buckets ht-buckets set-ht-buckets!)
      (count hash-table-size set-ht-count!))
    (define (%mix h)
      (let* ((a (bitwise-and h #xFFFFF))
             (b (bitwise-xor a (arithmetic-shift a -10))))
        (bitwise-and (* b 131) #xFFFFF)))
    (define (string-hash s . o)
      (let ((bound (if (pair? o) (car o) #xFFFFF))
            (n (string-length s)))
        (let loop ((i 0) (h 5381))
          (if (>= i n)
              (modulo h bound)
              (loop (+ i 1)
                    (bitwise-and (+ (* (bitwise-and h #xFFFFF) 31)
                                    (char->integer (string-ref s i)))
                                 #xFFFFF))))))
    (define (string-ci-hash s . o)
      (let ((bound (if (pair? o) (car o) #x3FFFFFFF)))
        (string-hash (string-downcase s) bound)))
    (define (hash-by-identity obj . o)
      (let ((bound (if (pair? o) (car o) #x3FFFFFFF)))
        (hash obj bound)))
    (define (hash obj . o)
      (let ((bound (if (pair? o) (car o) #x3FFFFFFF)))
        (modulo
         (cond
          ((exact-integer? obj) (bitwise-and (abs obj) #x7FFFFFFF))
          ((string? obj) (string-hash obj bound))
          ((symbol? obj) (string-hash (symbol->string obj) bound))
          ((char? obj) (char->integer obj))
          ((boolean? obj) (if obj 1 2))
          ((null? obj) 3)
          ((pair? obj) (%mix (+ (hash (car obj) bound) (* 31 (hash (cdr obj) bound)))))
          (else 17))
         bound)))
    (define (make-hash-table . o)
      (let* ((eq-fn (if (pair? o) (car o) equal?))
             (rest (if (pair? o) (cdr o) '()))
             (hash-fn (if (pair? rest) (car rest) hash)))
        (%make-ht eq-fn hash-fn (make-vector 32 '()) 0)))
    (define (%bucket-idx ht key)
      (let ((n (vector-length (ht-buckets ht))))
        (modulo (abs ((hash-table-hash-function ht) key n)) n)))
    (define (%find-entry eq-fn chain key)
      (let loop ((ls chain))
        (cond ((null? ls) #f)
              ((eq-fn (caar ls) key) (car ls))
              (else (loop (cdr ls))))))
    (define (hash-table-exists? ht key)
      (let* ((i (%bucket-idx ht key))
             (e (%find-entry (hash-table-equivalence-function ht)
                             (vector-ref (ht-buckets ht) i) key)))
        (if e #t #f)))
    (define (hash-table-ref ht key . o)
      (let* ((i (%bucket-idx ht key))
             (e (%find-entry (hash-table-equivalence-function ht)
                             (vector-ref (ht-buckets ht) i) key)))
        (cond (e (cdr e))
              ((pair? o) ((car o)))
              (else (error "hash-table-ref: key not found" key)))))
    (define (hash-table-ref/default ht key default)
      (let* ((i (%bucket-idx ht key))
             (e (%find-entry (hash-table-equivalence-function ht)
                             (vector-ref (ht-buckets ht) i) key)))
        (if e (cdr e) default)))
    (define (hash-table-set! ht key val)
      (let* ((bs (ht-buckets ht))
             (i (%bucket-idx ht key))
             (chain (vector-ref bs i))
             (e (%find-entry (hash-table-equivalence-function ht) chain key)))
        (if e
            (set-cdr! e val)
            (begin
              (vector-set! bs i (cons (cons key val) chain))
              (set-ht-count! ht (+ (hash-table-size ht) 1))))))
    (define (hash-table-delete! ht key)
      (let* ((bs (ht-buckets ht))
             (i (%bucket-idx ht key))
             (eq-fn (hash-table-equivalence-function ht)))
        (let loop ((ls (vector-ref bs i)) (acc '()) (found? #f))
          (cond
           ((null? ls)
            (when found?
              (vector-set! bs i (reverse acc))
              (set-ht-count! ht (- (hash-table-size ht) 1))))
           ((eq-fn (caar ls) key)
            (loop (cdr ls) acc #t))
           (else (loop (cdr ls) (cons (car ls) acc) found?))))))
    (define (hash-table-update! ht key proc . o)
      (let ((cur (if (pair? o)
                     (hash-table-ref ht key (car o))
                     (hash-table-ref ht key))))
        (hash-table-set! ht key (proc cur))))
    (define (hash-table-update!/default ht key proc default)
      (hash-table-set! ht key (proc (hash-table-ref/default ht key default))))
    (define (hash-table-fold ht proc init)
      (let* ((bs (ht-buckets ht))
             (n (vector-length bs)))
        (let outer ((i 0) (acc init))
          (if (>= i n)
              acc
              (let inner ((ls (vector-ref bs i)) (a acc))
                (if (null? ls)
                    (outer (+ i 1) a)
                    (inner (cdr ls) (proc (caar ls) (cdar ls) a))))))))
    (define (hash-table-walk ht proc)
      (let* ((bs (ht-buckets ht))
             (n (vector-length bs)))
        (let outer ((i 0))
          (when (< i n)
            (let inner ((ls (vector-ref bs i)))
              (if (null? ls)
                  (outer (+ i 1))
                  (begin (proc (caar ls) (cdar ls))
                         (inner (cdr ls)))))))))
    (define (hash-table-keys ht)
      (hash-table-fold ht (lambda (k v acc) (cons k acc)) '()))
    (define (hash-table-values ht)
      (hash-table-fold ht (lambda (k v acc) (cons v acc)) '()))
    (define (hash-table->alist ht)
      (hash-table-fold ht (lambda (k v acc) (cons (cons k v) acc)) '()))
    (define (alist->hash-table alist . o)
      (let ((ht (apply make-hash-table o)))
        (for-each (lambda (p)
                    (unless (hash-table-exists? ht (car p))
                      (hash-table-set! ht (car p) (cdr p))))
                  alist)
        ht))
    (define (hash-table-copy ht)
      (let* ((bs (ht-buckets ht))
             (n (vector-length bs))
             (nbs (make-vector n '())))
        (let outer ((i 0))
          (when (< i n)
            (let inner ((ls (vector-ref bs i)) (acc '()))
              (if (null? ls)
                  (begin (vector-set! nbs i (reverse acc))
                         (outer (+ i 1)))
                  (inner (cdr ls) (cons (cons (caar ls) (cdar ls)) acc))))))
        (%make-ht (hash-table-equivalence-function ht)
                  (hash-table-hash-function ht)
                  nbs
                  (hash-table-size ht))))
    (define (hash-table-merge! ht1 ht2)
      (let* ((bs (ht-buckets ht2))
             (n (vector-length bs)))
        (let outer ((i 0))
          (when (< i n)
            (let inner ((ls (vector-ref bs i)))
              (if (null? ls)
                  (outer (+ i 1))
                  (begin (hash-table-set! ht1 (caar ls) (cdar ls))
                         (inner (cdr ls))))))))
      ht1)))
