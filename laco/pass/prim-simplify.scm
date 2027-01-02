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

(define-module (laco pass prim-simplify)
  #:use-module (laco types)
  #:use-module (laco cps)
  #:use-module (laco pass)
  #:use-module (laco primitives)
  #:use-module (ice-9 match))

;; Bottom-up local CPS term-rewriting pass for pure primitive patterns.
;; Runs after delta-reduction and before fold-branch.
;;
;; Current rules:
;;   (car (cdr x))       -> (list-ref x 1)
;;   (list-ref (cdr x) k) -> (list-ref x (+ k 1))   [0 <= k < 2147483647]
;;
;; Bottom-up traversal folds arbitrary cdr chains (cadr, caddr, cadddr, ...)
;; in a single pass with zero change to the VM ISA.

(define (prim-named? p sym)
  (and (primitive? p) (eq? (primitive-name p) sym)))

(define (rewrite-prim-app expr kont p al)
  (match al
    ;; (car (cdr x)) -> (list-ref x 1)
    ((($ app/k _ (? (lambda (q) (prim-named? q 'cdr))) (x)))
     (if (prim-named? p 'car)
         (let ((res (new-app/k prim:list-ref
                               (list x (new-constant/k (gen-constant 1)))
                               #:kont kont)))
           (simplify res))
         (begin
           (app/k-args-set! expr al)
           expr)))
    ;; (list-ref (cdr x) k) -> (list-ref x (+ k 1))
    ((($ app/k _ (? (lambda (q) (prim-named? q 'cdr))) (x))
      ($ constant/k _ c))
     (if (and (prim-named? p 'list-ref)
              (constant? c)
              (eq? (constant-type c) 'integer)
              (exact-integer? (constant-val c))
              (>= (constant-val c) 0)
              (< (constant-val c) 2147483647))
         (let ((res (new-app/k prim:list-ref
                               (list x (new-constant/k
                                        (gen-constant (+ (constant-val c) 1))))
                               #:kont kont)))
           (simplify res))
         (begin
           (app/k-args-set! expr al)
           expr)))
    (_
     (app/k-args-set! expr al)
     expr)))

(define (simplify expr)
  (match expr
    (($ app/k ($ cps _ kont _ _) (? primitive? p) args)
     (rewrite-prim-app expr kont p (map simplify args)))
    (($ app/k _ f args)
     (app/k-func-set! expr (simplify f))
     (app/k-args-set! expr (map simplify args))
     expr)
    (($ lambda/k _ _ body)
     (lambda/k-body-set! expr (simplify body))
     expr)
    ((? bind-special-form/k?)
     (bind-special-form/k-value-set!
      expr (simplify (bind-special-form/k-value expr)))
     (bind-special-form/k-body-set!
      expr (simplify (bind-special-form/k-body expr)))
     expr)
    (($ branch/k _ cnd b1 b2)
     (branch/k-cnd-set! expr (simplify cnd))
     (branch/k-tbranch-set! expr (simplify b1))
     (branch/k-fbranch-set! expr (simplify b2))
     expr)
    (($ seq/k _ exprs)
     (seq/k-exprs-set! expr (map simplify exprs))
     expr)
    (($ assign/k _ _ e)
     (assign/k-expr-set! expr (simplify e))
     expr)
    (($ collection/k _ _ _ _ vals)
     (collection/k-value-set! expr (map simplify vals))
     expr)
    (else expr)))

(define-pass prim-simplify expr (simplify expr))
