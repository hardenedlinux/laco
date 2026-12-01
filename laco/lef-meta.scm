;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2026
;;      "Mu Lei" known as "NalaGinrut" <NalaGinrut@gmail.com>
;;  Laco is free software: you can redistribute it and/or modify it
;;  under the terms of the GNU General Public License as published by the
;;  Free Software Foundation, either version 3 of the License, or (at
;;  your option) any later version.
;;
;;  Laco is distributed in the hope that it will be useful, but WITHOUT ANY
;;  WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
;;  FOR A PARTICULAR PURPOSE.  See the GNU General Public License for more
;;  details.
;;
;;  You should have received a copy of the GNU General Public License along
;;  with this program. If not, see <http://www.gnu.org/licenses/>.

;; lef metadata trailer (animula-ng).  Written after the lef body as
;;   "LEFM" u32-be-length <canonical s-expression>
;; The old Animula VM reads exactly header + body and ignores it.
(define-module (laco lef-meta)
  #:use-module (ice-9 match)
  #:use-module ((srfi srfi-1) #:select (append-map))
  #:use-module (rnrs bytevectors)
  #:export (learn-bytes
            set-learn-bytes!
            rest-entry!
            extract-declarations
            gen-meta-trailer))

(define *learn-bytes* 0)
(define (learn-bytes) *learn-bytes*)
(define (set-learn-bytes! n) (set! *learn-bytes* n))

;; Remove top-level declarations from the program and record them.
;;   (declare-learn-bytes N)  size of the learning-state region, in bytes
(define (extract-declarations exprs)
  (filter
   (lambda (e)
     (match e
       (('declare-learn-bytes (? exact-integer? n))
        (when (or (<= n 0) (> n (* 16 1024 1024)))
          (throw 'laco-error 'declare-learn-bytes
                 "learn-bytes must be in 1 .. 16 MiB, got ~a" n))
        (when (> (learn-bytes) 0)
          (throw 'laco-error 'declare-learn-bytes
                 "declare-learn-bytes appears more than once"))
        (set-learn-bytes! n)
        #f)
       (('declare-learn-bytes . _)
        (throw 'laco-error 'declare-learn-bytes
               "expects one exact integer: ~a" e))
       (else #t)))
   exprs))

;; Closures with a rest parameter: entry offset -> index of the rest
;; argument.  The closure instruction has no field for it, so the VM takes it
;; from the metadata, (rest (offset index) ...).
(define *rest-entries* (make-hash-table))
(define (rest-entry! offset opt)
  (hash-set! *rest-entries* offset opt))

(define (atom str)
  (let ((bv (string->utf8 str)))
    (bytevector-append
     (string->utf8 (format #f "~a:" (bytevector-length bv)))
     bv)))

(define (csexp lst)
  (apply bytevector-append
         (append (list (string->utf8 "("))
                 (map (lambda (x)
                        (cond
                         ((pair? x) (csexp x))
                         ((number? x) (atom (number->string x)))
                         ((symbol? x) (atom (symbol->string x)))
                         (else (atom x))))
                      lst)
                 (list (string->utf8 ")")))))

(define (bytevector-append . bvs)
  (let* ((len (apply + (map bytevector-length bvs)))
         (out (make-bytevector len)))
    (let lp ((bvs bvs) (i 0))
      (cond
       ((null? bvs) out)
       (else
        (bytevector-copy! (car bvs) 0 out i (bytevector-length (car bvs)))
        (lp (cdr bvs) (+ i (bytevector-length (car bvs)))))))))

;; #f when there is nothing to declare
(define (gen-meta-trailer)
  (and (or (> (learn-bytes) 0)
           (> (hash-count (const #t) *rest-entries*) 0))
       (let* ((rest (sort (hash-map->list list *rest-entries*)
                          (lambda (a b) (< (car a) (car b)))))
              (body (csexp `(lef-meta (version 1)
                                      ,@(if (> (learn-bytes) 0)
                                            `((learn-bytes ,(learn-bytes)))
                                            '())
                                      ,@(if (null? rest)
                                            '()
                                            `((rest ,@(append-map identity rest)))))))
              (len (make-bytevector 4)))
         (bytevector-u32-set! len 0 (bytevector-length body) 'big)
         (bytevector-append (string->utf8 "LEFM") len body))))
