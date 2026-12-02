;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2020-2026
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

(define-module (laco pass tco)
  #:use-module (laco utils)
  #:use-module (laco types)
  #:use-module (laco env)
  #:use-module (laco cps)
  #:use-module (laco pass)
  #:use-module (laco primitives)
  #:use-module (srfi srfi-1)
  #:use-module (ice-9 match))

;; Proper Tail Call / Proper Tail Recursion detection in CPS.
;;
;; Must run before closure-conversion (while function names and continuation
;; parameters are still explicit ids, before frame offsets replace them).
;;
;; In call-by-value CPS, a user function has the shape
;;   (lambda/k #:kont fk (fk a1 ... an) body)
;; where its first parameter `fk` equals `(cps-kont lam)`.  Join and binding
;; continuations (`letcont/k` values and inline call continuations) execute in
;; the enclosing user function's activation frame and therefore inherit its
;; `current-fn-kont` and `current-def`.
;;
;; An application `(f k_arg a1 ...)` in tail position (`tail-body? = #t`) is a
;; proper tail call iff `k_arg` is `current-fn-kont` (not a newly constructed
;; continuation and not top-level `prim:return`):
;;   - if `f` names `current-def`, tag it `proper-tail-recursion` (*tail-rec*);
;;   - otherwise, tag it `tail-call` (*tail-call*), enabling O(1)-stack mutual
;;     tail recursion and cross-function tail calls.

(define (no-proc-in-list? lst)
  (every (lambda (e)
           (not (or (lambda/k? e) (letfun/k? e) (closure/k? e))))
         lst))

(define (user-function-lambda? lam)
  (and (lambda/k? lam)
       (let ((fargs (lambda/k-args lam)))
         (and (pair? fargs)
              (kont-eq? (car fargs) (cps-kont lam))))))

;; Continuation parameter of the enclosing user function, or #f at top level.
(define current-fn-kont (make-parameter #f))

(define* (tco expr #:optional (tail-body? #f))
  (match expr
    (($ lambda/k ($ cps _ kont _ _) fargs body)
     (cond
      ((user-function-lambda? expr)
       ;; Entering a user function: bind its own continuation parameter and
       ;; (for named-let closures) its renamed self-name.
       (let* ((fn-k (car fargs))
              (named (closure-was-named-let? expr))
              (def (if named (after-rename named) (current-def))))
         (parameterize ((current-fn-kont fn-k)
                        (current-def def))
           (lambda/k-body-set! expr (tco body #t))))
       expr)
      (else
       ;; Join or binding continuation: stays in the enclosing function's frame
       ;; and inherits `current-fn-kont` and `current-def`.  A call inside its
       ;; body still has to pass `current-fn-kont` to be tagged as a tail call.
       (lambda/k-body-set! expr (tco body #t))
       expr)))

    (($ letfun/k ($ bind-special-form/k _ var value body))
     ;; `var` is the self-name only inside `value` (the local function itself);
     ;; `body` belongs to the enclosing function and keeps the outer
     ;; `current-def`, `current-fn-kont`, and `tail-body?`.
     (parameterize ((current-def (id-name var)))
       (bind-special-form/k-value-set! expr (tco value #t)))
     (bind-special-form/k-body-set! expr (tco body tail-body?))
     expr)

    (($ letcont/k ($ bind-special-form/k _ var value body))
     ;; A letcont/k value may be a join/branch continuation (either a lambda/k
     ;; or an inlined branch body stripped of its outer lambda/k by func-inline).
     ;; Non-tail seq/k prefixes pass `prim:return` (not `current-fn-kont`), so
     ;; inheriting `tail-body?` into `value` is safe and preserves TCO across
     ;; nested branches.
     (bind-special-form/k-value-set! expr (tco value tail-body?))
     (bind-special-form/k-body-set! expr (tco body tail-body?))
     expr)

    (($ letval/k ($ bind-special-form/k _ var value body))
     (bind-special-form/k-value-set! expr (tco value #f))
     (bind-special-form/k-body-set! expr (tco body tail-body?))
     expr)

    (($ seq/k _ exprs)
     (when (not (null? exprs))
       (let* ((prefix (drop-right exprs 1))
              (tail (last exprs)))
         (seq/k-exprs-set!
          expr
          (append (map (lambda (e) (tco e #f)) prefix)
                  (list (tco tail tail-body?))))))
     expr)

    (($ branch/k _ cnd b1 b2)
     (branch/k-cnd-set! expr (tco cnd #f))
     (branch/k-tbranch-set! expr (tco b1 tail-body?))
     (branch/k-fbranch-set! expr (tco b2 tail-body?))
     expr)

    (($ assign/k _ v e)
     (assign/k-expr-set! expr (tco e #f))
     expr)

    (($ collection/k _ _ _ _ vals)
     (collection/k-value-set! expr (map (lambda (e) (tco e #f)) vals))
     expr)

    (($ app/k _ f args)
     (let ((fn-k (current-fn-kont)))
       (cond
        ;; Proper tail call / tail recursion to a procedure:
        ;; `(f fn-k arg1 ...)` in tail position.
        ((and tail-body?
              fn-k
              (not (primitive? f))
              (pair? args)
              (kont-eq? (car args) fn-k)
              (not (kont-eq? (car args) prim:return)))
         (cond
          ((and (current-def) (eq? (current-def) (cps->name f)))
           (ptc-register! (cps->name f))
           (tag-proper-tail-recursion! expr))
          ((no-proc-in-list? args)
           (cps-property-set! expr 'tail-call #t))))
        ;; Return to current function's continuation: `(fn-k val)`
        ((and tail-body?
              fn-k
              (kont-eq? f fn-k)
              (not (kont-eq? f prim:return))
              (no-proc-in-list? args)
              (not (is-ptc? (cps->name f))))
         (cps-property-set! expr 'tail-call #t))))
     ;; Sub-expressions in operator/operand positions are not tail calls of
     ;; this call (any continuation lambda/k inside `args` sets tail-body? = #t
     ;; for its own body when entered above).
     (app/k-func-set! expr (tco f #f))
     (app/k-args-set! expr (map (lambda (e) (tco e #f)) args))
     expr)

    (else expr)))

(define-pass tail-call-optimizing expr (tco expr))
