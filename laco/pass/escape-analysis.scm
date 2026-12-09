;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2020-2021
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

(define-module (laco pass escape-analysis)
  #:use-module (laco utils)
  #:use-module (laco types)
  #:use-module (laco cps)
  #:use-module (laco env)
  #:use-module (laco primitives)
  #:use-module (laco pass)
  #:use-module (ice-9 match))

;; Escaping analysis

;; Anonymous function
;; Created in the same scope of call-site.
;;
;; Check:
;; 1. Pass as non-kont argument -> escape
;; 2. Return -> escape
;; 3. Call as a function in its born scope-> non-escape

(define (tag-escape! expr)
  (cps-property-set! expr 'escape #t)
  expr)

;; letfun-bound functions by variable name: passing the variable as an
;; argument lets the function escape just like passing the lambda itself
(define *letfuns* (make-parameter #f))

(define (tag-escape-arg! e)
  (cond
   ((lambda/k? e) (tag-escape! e))
   ((and (or (id? e) (lvar? e)) (*letfuns*))
    (and=> (hash-ref (*letfuns*) (id-name e)) tag-escape!))))

(define (ea expr)
  (match expr
    (($ letfun/k ($ bind-special-form/k _ fname func body))
     (when (and (*letfuns*) (lambda/k? func))
       (hash-set! (*letfuns*) (id-name fname) func)
       ;; A local function referring to variables of the enclosing frame
       ;; becomes a closure: lambda-lifting does not turn free variables
       ;; into parameters yet, and a lifted global function cannot reach
       ;; the frame it was defined in.
       (when (pair? (fix-fv (free-vars func #t)))
         (tag-escape! func)))
     (bind-special-form/k-value-set! expr (ea func))
     (bind-special-form/k-body-set! expr (ea body))
     expr)
    (($ seq/k _ exprs)
     (when (pair? exprs)
       (let ((tail (car (reverse exprs))))
         (when (lambda/k? tail)
           (tag-escape! tail))))
     (seq/k-exprs-set! expr (map ea exprs))
     expr)
    (($ app/k ($ cps _ kont _ _) func args)
     (app/k-func-set! expr (ea func))
     (app/k-args-set!
      expr
      (cond
       ((null? args) '())
       ((or (kont-eq? kont func) (primitive? func))
        ;; Returning to the enclosing continuation or calling a primitive has
        ;; no CPS syn-kont slot in (car args): every argument (including a
        ;; returned local function or lambda) may escape.
        (map (lambda (e)
               (tag-escape-arg! e)
               (ea e))
             args))
       (else
        (cons
         ;; NOTE:
         ;; We call the continuation that added by CPS compiler the syn-kont, and the
         ;; users created continuation the user-kont.
         ;; The syn-kont is never an escaped-in closure, but could be an excape-out.
         (ea (car args))
         (map (lambda (e)
                (tag-escape-arg! e)
                (ea e))
              (cdr args))))))
     expr)
    (($ lambda/k _ _ body)
     (when (lambda/k? body)
       (tag-escape! body))
     (lambda/k-body-set! expr (ea body))
     expr)
    ((? bind-special-form/k?)
     (bind-special-form/k-value-set! expr (ea (bind-special-form/k-value expr)))
     (bind-special-form/k-body-set! expr (ea (bind-special-form/k-body expr)))
     expr)
    (($ assign/k _ v e)
     (assign/k-expr-set! expr (ea e))
     expr)
    (($ branch/k _ cnd b1 b2)
     (branch/k-cnd-set! expr (ea cnd))
     (branch/k-tbranch-set! expr (ea b1))
     (branch/k-fbranch-set! expr (ea b2))
     expr)
    (($ collection/k _ _ _ _ value)
     ;; Any lambda or local function stored inside a pair/list/vector escapes
     ;; its defining scope and must become a closure rather than being lifted
     ;; to a top-level procedure with dangling free variables.
     (collection/k-value-set!
      expr
      (map (lambda (e)
             (tag-escape-arg! e)
             (ea e))
           value))
     expr)
    (else expr)))

(define-pass escape-analysis expr
  (parameterize ((*letfuns* (make-hash-table)))
    (ea expr)))
