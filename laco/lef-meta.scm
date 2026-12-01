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
  #:use-module ((srfi srfi-1) #:select (append-map every))
  #:use-module (rnrs bytevectors)
  #:export (reset-lef-meta!
            learn-declare!
            learn-objects
            rest-entry!
            extract-declarations
            gen-meta-trailer))

(define *int32-min* -2147483648)
(define *int32-max* 2147483647)
(define *max-learn-objs* 256)

;; Statically declared learning objects, stored in reverse order while
;; collecting.  Each entry is a validated s-expression matching the VM's
;; `(learn ...)' metadata format:
;;   (ewma SHIFT)
;;   (cms WIDTH-LOG2 DEPTH)
;;   (hist (EDGE0 EDGE1 ...))
;;   (lin N LR-Q16 MAX-STEP W-MIN W-MAX)
(define *learn-objects* '())
(define (learn-objects) (reverse *learn-objects*))

;; Closures with a rest parameter: entry offset -> index of the rest
;; argument.  The closure instruction has no field for it, so the VM takes it
;; from the metadata, (rest OFF IDX ...).
(define *rest-entries* (make-hash-table))

(define (reset-lef-meta!)
  (set! *learn-objects* '())
  (hash-clear! *rest-entries*))

(define (int-in? x lo hi)
  (and (exact-integer? x) (>= x lo) (<= x hi)))

(define (strictly-ascending? xs)
  (or (null? xs)
      (null? (cdr xs))
      (and (< (car xs) (cadr xs))
           (strictly-ascending? (cdr xs)))))

(define (validate-learn-spec spec)
  (match spec
    (('ewma shift)
     (unless (int-in? shift 1 16)
       (throw 'laco-error 'define-learn
              "ewma shift must be in 1..16, got ~a" shift)))
    (('cms width-log2 depth)
     (unless (and (int-in? width-log2 1 24) (int-in? depth 1 4))
       (throw 'laco-error 'define-learn
              "cms expects width-log2 in 1..24 and depth in 1..4, got ~a" spec)))
    (('hist (edges ...))
     (let ((n (length edges)))
       (unless (and (>= n 1) (<= n 4096)
                    (every (lambda (e) (int-in? e *int32-min* *int32-max*)) edges)
                    (strictly-ascending? edges))
         (throw 'laco-error 'define-learn
                "hist expects 1..4096 strictly ascending 32-bit integers, got ~a"
                spec))))
    (('lin n lr-q16 max-step w-min w-max)
     (unless (and (int-in? n 1 65536)
                  (int-in? lr-q16 0 *int32-max*)
                  (int-in? max-step 0 *int32-max*)
                  (int-in? w-min *int32-min* *int32-max*)
                  (int-in? w-max *int32-min* *int32-max*)
                  (<= w-min w-max))
       (throw 'laco-error 'define-learn
              "bad lin parameters: ~a" spec)))
    (else
     (throw 'laco-error 'define-learn
            "unknown or malformed learning-object declaration: ~a" spec))))

;; Validate `spec', record it for the `(learn ...)' trailer, and return its
;; 0-based index (for `(%learn-ref idx)').
(define (learn-declare! spec)
  (validate-learn-spec spec)
  (let ((idx (length *learn-objects*)))
    (when (>= idx *max-learn-objs*)
      (throw 'laco-error 'define-learn
             "too many learning objects (max ~a)" *max-learn-objs*))
    (set! *learn-objects* (cons spec *learn-objects*))
    idx))

;; Lower top-level declarations in legacy mode:
;;   (define-learn NAME SPEC) -> (define NAME (%learn-ref IDX))
(define (extract-declarations exprs)
  (map
   (lambda (e)
     (match e
       (('define-learn (? symbol? name) spec)
        (let ((idx (learn-declare! spec)))
          `(define ,name (%learn-ref ,idx))))
       (('define-learn . _)
        (throw 'laco-error 'define-learn
               "expects (define-learn NAME SPEC), got ~a" e))
       (('declare-learn-bytes . _)
        (throw 'laco-error 'declare-learn-bytes
               "declare-learn-bytes was removed; use (import (boom learn)) and define-learn"))
       (else e)))
   exprs))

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
  (let ((objs (learn-objects)))
    (and (or (not (null? objs))
             (> (hash-count (const #t) *rest-entries*) 0))
         (let* ((rest (sort (hash-map->list list *rest-entries*)
                            (lambda (a b) (< (car a) (car b)))))
                (body (csexp `(lef-meta (version 1)
                                        ,@(if (null? objs)
                                              '()
                                              `((learn ,@objs)))
                                        ,@(if (null? rest)
                                              '()
                                              `((rest ,@(append-map identity rest)))))))
                (len (make-bytevector 4)))
           (bytevector-u32-set! len 0 (bytevector-length body) 'big)
           (bytevector-append (string->utf8 "LEFM") len body)))))
