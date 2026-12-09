;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2020-2022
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

(define-module (laco pass lambda-lifting)
  #:use-module (laco utils)
  #:use-module (laco env)
  #:use-module (laco types)
  #:use-module (laco cps)
  #:use-module (laco pass)
  #:use-module (laco pass normalize)
  #:use-module (laco pass closure-conversion)
  #:use-module (srfi srfi-1)
  #:use-module (ice-9 match))

;; NOTE: This pass must be after normalize and closure-conversion
;;
;; After closure-conversion, some lambdas have no free variables, so we can lift
;; them to be a top-level defined function:
;; 1. simple lambda: no deeper function definition inside.
;; 2. lambdas that is no escaping closures, in this case we can lift the inner
;;    lambdas recursively.
;; This pass maybe useful to simplify the free variable analysis.


;; Remove useless free-vars
;; After closure-conversion, there's no letcont/k, so we can remove all
;; the useless "letcont/k-" id. Otherwise it would interfere the sorting of
;; free-vars.
(define (eliminate-unused-free-vars! name fvars env)
  (let ((fvars-in-use (insec fvars (car (env-frees env)))))
    ;;(pk "fvars"  (map id-name fvars) (map id-name fvars-in-use)) (read)
    (env-frees-set! env (list->queue fvars-in-use))
    (closure-set! name env) ; update for closure capturing
    ))

(define lift-name (make-parameter ""))
;; #t while lifting inside the initial value of a global variable that is not
;; itself a function, e.g. (define g (make-adder 1)): lambdas there are lifted
;; to top-level functions, since a global initializer cannot hold a procedure
;; body.
(define global-init-expr? (make-parameter #f))
(define inside-lifted-body? (make-parameter #f))

(define (lift-letfun fname func body)
  ;; func becomes a global function, fname refers to it
  (let* ((nid (new-id (string-append "#lifted-lambda-" (id->string fname))))
         (name (id-name nid))
         (nstr (id->string nid)))
    (parameterize ((lift-name nstr)
                   (inside-lifted-body? #t))
      (top-level-set! name (ll (cfs func (list fname) (list nid)))))
    (set-fv-in-globals! name)
    (lifted! name)
    (local-removed! fname)
    (ll (cfs body (list fname) (list (new-gvar nid))))))

(define (ll expr)
  (match expr
    (($ letfun/k ($ bind-special-form/k _ fname func body))
     (cond
      ((and (eq? (current-kont) 'global) (not (global-init-expr?)))
       (let ((f (ll func)))
         (cond
          ((gvar? f)
           ;; the function itself was lifted to a global: refer to it
           ;; directly (a letfun cannot bind a global reference), and its
           ;; variable no longer takes a frame slot
           (local-removed! fname)
           (ll (cfs body (list fname) (list f))))
          ((lambda/k? f)
           ;; a function without free variables nested in an expression
           ;; (e.g. a primitive wrapper passed as an argument): it has no
           ;; closure to become, so it is lifted to a global function
           (lift-letfun fname f body))
          (else
           (bind-special-form/k-value-set! expr f)
           (bind-special-form/k-body-set! expr (ll body))
           expr))))
      ((closure/k? func)
       ;; an escaping function capturing its frame stays a closure, created
       ;; where it is defined
       (let ((f (ll func)))
         (cond
          ((gvar? f)
           (local-removed! fname)
           (ll (cfs body (list fname) (list f))))
          (else
           (bind-special-form/k-value-set! expr f)
           (bind-special-form/k-body-set! expr (ll body))
           expr))))
      (else (lift-letfun fname func body))))
    (($ closure/k  ($ cps _ name label attr) env body)
     ;; parameters only: the locals pushed in the body are no arguments
     ;; it keeps its name: closures created in its body refer to its
     ;; frame by that name
     (let ((lifted-proc (new-lambda/k (remove pushed-local? (env->args env))
                                      body #:attr attr #:name label)))
       ;;(pk "args" (map id-name (env->args env)))
       ;;(pk "proc" (cps->expr lifted-proc))(read)
       (eliminate-unused-free-vars! (id-name label)
                                    (fix-fv (free-vars lifted-proc)) env)
       ;; NOTE: the closure is identified by its own name (`label'); its
       ;; `kont' field is usually an anonymous id named #f, so registering
       ;; that made every later closure look lifted.
       (cond
        ((is-lifted? (id-name label))
         (parameterize ((is-top? #f))
           (ll lifted-proc)))
        ((and (or (not (is-top?)) (global-init-expr?)) (no-free-var? env))
         ;; If the closure capture nothing, then lift it as a global function
         (let ((cname (new-id "#lifted-closure-")))
           (parameterize ((is-top? #f))
             (lambda/k-body-set! lifted-proc (ll body)))
           (cps-property-set! lifted-proc 'lambda-lifted #t)
           (cps-property-remove! lifted-proc 'closure-lifted)
           (top-level-set! (id-name cname) lifted-proc)
           (set-fv-in-globals! (id-name cname))
           (lifted! (id-name label))
           (new-gvar cname)))
        (else
         (parameterize ((is-top? #f))
           (closure/k-body-set! expr (ll body)))
         expr))))
    ((? bind-special-form/k?)
     (bind-special-form/k-value-set! expr (ll (bind-special-form/k-value expr)))
     (bind-special-form/k-body-set! expr (ll (bind-special-form/k-body expr)))
     expr)
    (($ branch/k _ cnd b1 b2)
     (branch/k-cnd-set! expr (ll cnd))
     (branch/k-tbranch-set! expr (ll b1))
     (branch/k-fbranch-set! expr (ll b2))
     expr)
    (($ app/k _ f args)
     (app/k-func-set! expr (ll f))
     (app/k-args-set! expr (map ll args))
     expr)
    (($ lambda/k ($ cps _ _ name _) args body)
     (cond
      ((and (not (inside-lifted-body?))
            (not (is-top?))
            (not (is-lifted? (id-name name))))
       (let ((lname (new-id "#lifted-lambda-")))
         (parameterize ((is-top? #f))
           (lambda/k-body-set! expr (ll body)))
         (top-level-set! (id-name lname) expr)
         (set-fv-in-globals! (id-name lname))
         (lifted! (id-name name))
         (new-gvar lname)))
      (else
       (parameterize ((is-top? #f))
         (lambda/k-body-set! expr (ll body)))
       expr)))
    (($ seq/k _ exprs)
     (seq/k-exprs-set! expr (map ll exprs))
     expr)
    (($ lvar ($ id _ name _) _)
     (if (string=? (lift-name) (symbol->string name))
         (new-gvar (new-id (lift-name) #f))
         expr))
    (($ assign/k _ v e)
     (assign/k-expr-set! expr (ll e))
     expr)
    (($ collection/k _ _ _ _ value)
     ;; elements are expressions too, e.g. (cons (apply f (map car ls)) ...)
     (collection/k-value-set! expr (map ll value))
     expr)
    (else expr)))

;; Lambda-lifting does two things:
;; 1. Lifting free variables to parameters
;; 2. Lifting functions to higher scoping as possible
(define-pass lambda-lifting expr
  (var-conversion
   ;; Only a top-level `(define f (lambda ...))' has `is-top? = #t' at entry
   ;; (so `f' itself is not re-lifted).  For `main' (`____principio') and
   ;; non-lambda global initializers, nested lambdas and 0-fv closures must
   ;; be lifted to top-level procedures rather than emitted inline.
   (parameterize ((is-top? (lambda/k? expr))
                  (global-init-expr? (and (current-def)
                                          (eq? (current-kont) 'global)
                                          (not (lambda/k? expr)))))
     (ll expr))))
