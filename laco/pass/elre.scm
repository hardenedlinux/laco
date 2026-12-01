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

(define-module (laco pass elre)
  #:use-module (laco utils)
  #:use-module (laco types)
  #:use-module (laco env)
  #:use-module (laco cps)
  #:use-module (laco primitives)
  #:use-module (laco pass)
  #:use-module (laco pass normalize)
  #:use-module (laco pass closure-conversion)
  #:use-module (laco pass effect-analysis)
  #:use-module (srfi srfi-1)
  #:use-module (ice-9 match))

;; Eliminate all the redundant code:
;; NOTE:
;; 1. We're not going to eliminate tail-call (return ...) in this pass.
;;    The preserved `return' should imply tail-call after elre, since `return`
;;    within non-tail-calls are all eliminated in case-2.
;; 2. FIXME: Make sure all the left `return' are tail-calls, we need them for
;;    low-level TCO stack tweaking in LIR.

(define (eliminate-non-tail-return exprs)
  (let ((kont (current-kont))
        (el (reverse exprs)))
    (append
     (fold (lambda (x p)
             (match x
               (($ app/k _ f (arg))
                (=> failed!)
                (if (eq? 'return (cps->name f))
                    (cons arg p)
                    (failed!)))
               (else (cons x p))))
           '() (cdr el))
     (list (car el)))))

(define is-closure-in-pcall? (make-parameter #f))
(define inside-lambda? (make-parameter #f))

(define *fixed-table* (make-hash-table))
(define (is-fixed? name) (hash-ref *fixed-table* name))
(define (fix! name) (hash-set! *fixed-table* name #t))

(define (elre expr)
  (match (pack-rest-args expr)
    (($ seq/k _ (($ seq/k _ _)))
     ;; case-1: (begin (begin body ...)) -> (begin body ...)
     ;;
     ;; Of course we can eliminate redundant seq which was introduced in the parser,
     ;; however, you have to consider if users do it in their own code, such like:
     ;; (let ((...)) (begin body ...))
     (elre (car (seq/k-exprs expr))))
    (($ seq/k _ exprs)
     (cond
      ((= (length exprs) 1)
       (let ((e (car exprs)))
         (match e
           (($ app/k _ f (arg))
            (=> failed!)
            ;; case-2: (begin (kont single-expr)) -> single-expr
            (if (kont-eq? (current-kont) f)
                (elre arg)
                (failed!)))
           (else
            ;; case-3: (begin single-expr) -> single-expr
            (elre (car exprs))))))
      ((null? exprs)
       expr)
      (else
       (parameterize ((current-kont (cps-kont expr)))
         (let ((ne (map elre (eliminate-non-tail-return exprs))))
           (seq/k-exprs-set! expr ne)
           expr)))))
    (($ app/k ($ cps _ kont name _) ($ lambda/k ($ cps _ _ _ attr) args1 body)
        args2)
     ;; case-5: ((lambda params body) args) -> body[params/args]
     (=> failed!)
     (cond
      ((not (= (length args1) (length args2)))
       (throw 'laco-error elre "Arguments list isn't equal in lambda apply"))
      ((body-has-effect? (app/k-func expr))
       (failed!))
      ;; NOTE:
      ;; 1. We eliminate lambda/k, so free-vars have to tweak.
      (else (elre (cfs body args1 (map elre args2))))))
    (($ app/k ($ cps _ kont _ _) f args)
     ;; case-6: (pcall (lambda (k args) ... (k expr)))
     ;;         -> (pcall (lambda (args) ... expr))
     ;; Closures caputured in pcall args shouldn't pass continuation
     (=> failed!)
     (app/k-args-set!
      expr
      (map (lambda (e)
             (if (lambda/k? e)
                 (parameterize ((is-closure-in-pcall? #t))
                   (elre e))
                 (elre e))) args))
     (failed!))
    (($ app/k ($ cps _ kont _ _) f args)
     ;; case-7: under closure-in-pcall
     ;; (k expr) -> expr
     ;; In this case, there should only one expr
     (=> failed!)
     (cond
      ((and (is-closure-in-pcall?) (id-eq? f kont))
       (when (null? args)
         (throw 'laco-error elre "case-7: (k expr) has no expr to reduce to"))
       (elre (car args)))
      (else (failed!))))
    (($ app/k _ f args)
     ;; case-8: not inside a lambda:
     ;; (return e) -> e
     ;; e.g: (define a (return 123)) -> (define a 123)
     (=> failed!)
     (cond
      ;; NOTE: compare by name (like `eliminate-non-tail-return' above),
      ;; not `eq?' against the `prim:return' singleton object. `eq?'
      ;; only works if `prim:return' is guaranteed to be the one and
      ;; only `return' object threaded through the whole pipeline; if
      ;; any earlier pass ever reconstructs an equivalent-but-distinct
      ;; `return' primitive node, an object-identity check would
      ;; silently stop matching while a name-based check still works.
      ((and (not (inside-lambda?)) (eq? 'return (cps->name f)))
       (when (null? args)
         (throw 'laco-error elre "case-8: (return e) has no e to reduce to"))
       (elre (car args)))
      (else (failed!))))
    (($ closure/k ($ cps _ name _ attr) env body)
     (cond
      ((and (is-closure-in-pcall?) (not (is-fixed? (id-name name))))
       (parameterize ((current-kont (stack-pop! (env-bindings env))))
         (fix! (id-name name))
         (closure/k-body-set! expr (elre body))
         expr))
      (else
       (closure/k-body-set! expr (elre body))
       expr)))
    ((? bind-special-form/k?)
     (bind-special-form/k-value-set! expr (elre (bind-special-form/k-value expr)))
     (bind-special-form/k-body-set! expr (elre (bind-special-form/k-body expr)))
     expr)
    (($ assign/k _ v e)
     (assign/k-expr-set! expr (elre e))
     expr)
    (($ app/k _ func args)
     (app/k-func-set! expr (elre func))
     (app/k-args-set! expr (map elre args))
     expr)
    (($ lambda/k ($ cps _ _ _ attr) args body)
     (cond
      ((assoc-ref attr 'closure-in-pcall)
       ;; case-6 for lifted lambdas
       (parameterize ((current-kont (cps-kont expr))
                      (is-closure-in-pcall? #t)
                      (inside-lambda? #t))
         (lambda/k-args-set! expr (cdr args))
         (lambda/k-body-set! expr (elre body))))
      (else
       (parameterize ((current-kont (cps-kont expr)))
         (lambda/k-body-set! expr (elre body)))))
     expr)
    (($ branch/k _ cnd b1 b2)
     (branch/k-cnd-set! expr (elre cnd))
     (branch/k-tbranch-set! expr (elre b1))
     (branch/k-fbranch-set! expr (elre b2))
     expr)
    (($ lvar _ offset)
     (when (and (is-closure-in-pcall?) (not (is-fixed? (id-name expr))))
       (fix! (id-name expr))
       (lvar-offset-set! expr (1- offset)))
     expr)
    (else expr)))

(define-pass eliminate-redundant expr (elre expr))
