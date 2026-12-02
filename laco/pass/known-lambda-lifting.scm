;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2026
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

(define-module (laco pass known-lambda-lifting)
  #:use-module (laco utils)
  #:use-module (laco types)
  #:use-module (laco env)
  #:use-module (laco cps)
  #:use-module (laco pass)
  #:use-module (laco primitives)
  #:use-module (laco pass normalize)
  #:use-module (srfi srfi-1)
  #:use-module (ice-9 match)
  #:export (known-lambda-lift-program!))

;; Known-Call + Non-Escaping Lambda Lifting (pre-closure-conversion).
;;
;; Eliminates heap closure allocations for local functions and loops
;; (named `let`, `do`, local recursive `define`, and non-recursive local
;; helpers) that:
;;   1. have fixed arity (no rest parameter),
;;   2. never escape (every reference in scope is a direct call operator
;;      matching the function's arity), and
;;   3. capture only read-only local value variables (not assigned via
;;      `assign/k` / `set!`; heap mutations such as `vector-set!` do not
;;      rebind the variable and remain liftable).
;;
;; Each captured free variable is appended as an explicit parameter of a new
;; top-level procedure, and every known call site passes the corresponding
;; value directly.  Because the lifted function has zero remaining free
;; variables, closure-conversion never allocates a closure for it, and TCO
;; tags its recursive calls as `*tail-rec*`.

(define *max-lifted-arity* 12)

(define (user-function-lambda? lam)
  (and (lambda/k? lam)
       (let ((fargs (lambda/k-args lam)))
         (and (pair? fargs)
              (kont-eq? (car fargs) (cps-kont lam))))))

;; Collect all id-names mutated by `assign/k` (`set!`) anywhere inside `expr`.
;; Unlike `*effect-vars*`, this intentionally excludes heap mutations
;; (`vector-set!`, `set-car!`, etc.) because they do not rebind the variable.
(define (collect-mutated-vars expr)
  (let ((ht (make-hash-table)))
    (define (walk e)
      (match e
        (($ assign/k _ v rhs)
         (when (id? v)
           (hash-set! ht (id-name v) #t))
         (walk rhs))
        (($ lambda/k _ _ body) (walk body))
        (($ app/k _ f args) (walk f) (for-each walk args))
        (($ seq/k _ es) (for-each walk es))
        (($ branch/k _ c b1 b2) (walk c) (walk b1) (walk b2))
        ((? bind-special-form/k?)
         (walk (bind-special-form/k-value e))
         (walk (bind-special-form/k-body e)))
        (($ collection/k _ _ _ _ vals) (for-each walk vals))
        (else #f)))
    (walk expr)
    ht))

;; Verify that every occurrence of `target-id` inside `scope` (excluding the
;; single initializing `init-assign` node, if any) is a direct call operator
;; `(app/k target-id args)` with `(= (length args) arity)`.
;; Returns the number of call sites if safe, or #f if `target-id` escapes or
;; is reassigned.
(define (check-known-calls scope target-id arity init-assign)
  (let ((calls 0)
        (escaped? #f))
    (define (walk e)
      (unless escaped?
        (match e
          ((? (lambda (x) (and init-assign (eq? x init-assign))))
           ;; The single initializing `(set! f lam)` of a letrec/named-let:
           ;; walk the RHS lambda body to inspect recursive calls inside it.
           (walk (assign/k-expr e)))
          (($ assign/k _ v rhs)
           (when (and (id? v) (id-eq? v target-id))
             (set! escaped? #t))
           (walk rhs))
          (($ app/k _ f args)
           (cond
            ((and (id? f) (id-eq? f target-id))
             (if (= (length args) arity)
                 (set! calls (+ calls 1))
                 (set! escaped? #t)))
            (else (walk f)))
           (for-each walk args))
          ((? id? x)
           (when (id-eq? x target-id)
             (set! escaped? #t)))
          (($ lambda/k _ _ body) (walk body))
          (($ seq/k _ es) (for-each walk es))
          (($ branch/k _ c b1 b2) (walk c) (walk b1) (walk b2))
          ((? bind-special-form/k?)
           (walk (bind-special-form/k-value e))
           (walk (bind-special-form/k-body e)))
          (($ collection/k _ _ _ _ vals) (for-each walk vals))
          (else #f))))
    (walk scope)
    (and (not escaped?) (> calls 0) calls)))

;; Rewrite every `(app/k old-id args)` in `expr` to
;; `(app/k (new-id lifted-sym #f) (append args extra-args))`.
(define (rewrite-calls! expr old-id lifted-sym extra-args)
  (match expr
    (($ app/k _ f args)
     (let ((new-args (map (lambda (a)
                            (rewrite-calls! a old-id lifted-sym extra-args))
                          args)))
       (cond
        ((and (id? f) (id-eq? f old-id))
         (app/k-func-set! expr (new-id lifted-sym #f))
         (app/k-args-set! expr (append new-args extra-args)))
        (else
         (app/k-func-set! expr (rewrite-calls! f old-id lifted-sym extra-args))
         (app/k-args-set! expr new-args))))
     expr)
    (($ lambda/k _ _ body)
     (lambda/k-body-set! expr (rewrite-calls! body old-id lifted-sym extra-args))
     expr)
    (($ seq/k _ es)
     (seq/k-exprs-set!
      expr (map (lambda (e) (rewrite-calls! e old-id lifted-sym extra-args)) es))
     expr)
    (($ branch/k _ c b1 b2)
     (branch/k-cnd-set! expr (rewrite-calls! c old-id lifted-sym extra-args))
     (branch/k-tbranch-set! expr (rewrite-calls! b1 old-id lifted-sym extra-args))
     (branch/k-fbranch-set! expr (rewrite-calls! b2 old-id lifted-sym extra-args))
     expr)
    ((? bind-special-form/k?)
     (bind-special-form/k-value-set!
      expr (rewrite-calls! (bind-special-form/k-value expr)
                           old-id lifted-sym extra-args))
     (bind-special-form/k-body-set!
      expr (rewrite-calls! (bind-special-form/k-body expr)
                           old-id lifted-sym extra-args))
     expr)
    (($ assign/k _ v rhs)
     (assign/k-expr-set! expr (rewrite-calls! rhs old-id lifted-sym extra-args))
     expr)
    (($ collection/k _ _ _ _ vals)
     (collection/k-value-set!
      expr (map (lambda (e) (rewrite-calls! e old-id lifted-sym extra-args)) vals))
     expr)
    (else expr)))

;; Unwrap `(return lam)` or `lam` from the RHS of a letrec `assign/k`.
(define (unwrap-assign-lambda rhs)
  (match rhs
    ((? user-function-lambda? lam) lam)
    (($ app/k _ ($ primitive _ 'return _ _ _) ((? user-function-lambda? lam)))
     lam)
    (else #f)))

;; Extract the initializing `(assign/k f rhs)` from a letrec/named-let body:
;;   (letcont/k k1 v1 ... (letcont/k k_set (assign/k f rhs) (seq/k (k_set rest ...))))
;; or
;;   (seq/k ((assign/k f rhs) rest ...))
;; Returns `(values assign-node lam rebuilt-body-without-init)` or `(values #f #f #f)`.
(define (extract-letrec-init jbody f)
  (match jbody
    (($ letcont/k ($ bind-special-form/k ($ cps _ k _ attr) kset
                     (? assign/k? asgn)
                     ($ seq/k ($ cps _ sk _ sattr) (first rest ...))))
     (let ((lam (and (id? (assign/k-var asgn))
                     (id-eq? (assign/k-var asgn) f)
                     (id? first) (kont-eq? first kset)
                     (not (null? rest))
                     (unwrap-assign-lambda (assign/k-expr asgn)))))
       (if lam
           (let ((clean (if (and (= (length rest) 1) (cps? (car rest)))
                            (car rest)
                            (make-seq/k (list sk (new-id "#kont-") sattr) rest))))
             (values asgn lam clean))
           (values #f #f #f))))
    (($ seq/k ($ cps _ sk _ sattr) ((? assign/k? asgn) rest ...))
     (let ((lam (and (id? (assign/k-var asgn))
                     (id-eq? (assign/k-var asgn) f)
                     (not (null? rest))
                     (unwrap-assign-lambda (assign/k-expr asgn)))))
       (if lam
           (let ((clean (if (and (= (length rest) 1) (cps? (car rest)))
                            (car rest)
                            (make-seq/k (list sk (new-id "#kont-") sattr) rest))))
             (values asgn lam clean))
           (values #f #f #f))))
    (($ letcont/k ($ bind-special-form/k ($ cps _ k _ attr) var val inner))
     (call-with-values (lambda () (extract-letrec-init inner f))
       (lambda (asgn lam clean-inner)
         (if lam
             (values asgn lam
                     (make-letcont/k (list k (new-id "#kont-") attr)
                                     var val clean-inner))
             (values #f #f #f)))))
    (else (values #f #f #f))))

;; Compute the liftable captured local free variables of `lam` (excluding
;; `self-id`, primitives, globals, and `lam`'s own bound vars).
;; Returns a list of `id`s if every captured local is in `liftable` and not
;; in `mutated-vars` and total lifted arity is within budget; else #f.
(define (compute-liftable-fvs lam self-id liftable mutated-vars)
  (let* ((fargs (lambda/k-args lam))
         (attr (cps-attr lam)))
    (and (not (assoc-ref attr 'rest))
         (let* ((raw-fvs (free-vars lam #t))
                (local-fvs
                 (filter
                  (lambda (v)
                    (and (id? v)
                         (not (and self-id (id-eq? v self-id)))
                         (not (is-op-a-primitive? (id-name v)))
                         (not (eq? (id-name v) 'return))
                         (not (top-level-ref (id-name v)))))
                  raw-fvs)))
           (and (every (lambda (v)
                         (and (any (lambda (lv) (id-eq? lv v)) liftable)
                              (not (hash-ref mutated-vars (id-name v)))))
                       local-fvs)
                (<= (+ (length fargs) (length local-fvs)) *max-lifted-arity*)
                local-fvs)))))

;; Lift `lam` (currently bound to `f-id`) to a new top-level procedure taking
;; `fvs` as extra trailing parameters.  Returns the new top-level symbol.
(define (lift-to-toplevel! f-id lam fvs)
  (let* ((lifted-id (new-id (string-append "#ll-" (symbol->string (id-orig f-id)) "-")))
         (lifted-sym (id-name lifted-id))
         (fv-params (map (lambda (v)
                           (let ((p (new-id (id-orig v))))
                             (when (is-effect-var? (id-name v))
                               (effect-var-register! (id-name p)))
                             p))
                         fvs))
         (clean-attr (alist-delete 'def (or (cps-attr lam) '()) eq?))
         (body0 (rewrite-calls! (lambda/k-body lam) f-id lifted-sym fv-params))
         (body1 (if (null? fvs)
                    body0
                    (cfs body0 fvs fv-params)))
         (lifted-lam (make-lambda/k (list (cps-kont lam) (cps-name lam) clean-attr)
                                    (append (lambda/k-args lam) fv-params)
                                    body1)))
    (top-level-set! lifted-sym lifted-lam)
    (set-fv-in-globals! lifted-sym)
    lifted-sym))

(define (lift-in-expr expr mutated-vars new-globals-box)
  (define (record-new! sym)
    (set-car! new-globals-box (cons sym (car new-globals-box))))

  (define (walk e liftable)
    (match e
      ;; Shape 1: letrec / named-let / local recursive define:
      ;;   (letcont/k j (lambda/k (f) jbody) (app/k j (#f)))
      (($ letcont/k ($ bind-special-form/k _ j
                       ($ lambda/k _ (f) jbody)
                       ($ app/k _ j2 ((? constant/k?)))))
       (=> fail!)
       (if (not (and (kont-eq? j j2) (id? f)))
           (fail!)
           (call-with-values (lambda () (extract-letrec-init jbody f))
             (lambda (asgn lam clean-body)
               (let* ((arity (and lam (length (lambda/k-args lam))))
                      (fvs (and lam
                                (check-known-calls jbody f arity asgn)
                                (compute-liftable-fvs lam f liftable mutated-vars))))
                 (if (not fvs)
                     (fail!)
                     (let ((lifted-sym (lift-to-toplevel! f lam fvs)))
                       (record-new! lifted-sym)
                       (let ((rewritten (rewrite-calls! clean-body f lifted-sym fvs)))
                         (walk rewritten liftable)))))))))

      ;; Shape 2: non-recursive local function bound via letcont/k:
      ;;   (letcont/k j (lambda/k (f) jbody) (app/k j (lam)))
      (($ letcont/k ($ bind-special-form/k _ j
                       ($ lambda/k _ (f) jbody)
                       ($ app/k _ j2 ((? user-function-lambda? lam)))))
       (=> fail!)
       (let* ((arity (length (lambda/k-args lam)))
              (fvs (and (kont-eq? j j2)
                        (id? f)
                        (check-known-calls jbody f arity #f)
                        (compute-liftable-fvs lam #f liftable mutated-vars))))
         (if (not fvs)
             (fail!)
             (let ((lifted-sym (lift-to-toplevel! f lam fvs)))
               (record-new! lifted-sym)
               (let ((rewritten (rewrite-calls! jbody f lifted-sym fvs)))
                 (walk rewritten liftable))))))

      ;; Shape 3: local function bound via letfun/k:
      ;;   (letfun/k f lam body)
      (($ letfun/k ($ bind-special-form/k _ f (? user-function-lambda? lam) body))
       (=> fail!)
       (let* ((arity (length (lambda/k-args lam)))
              (fvs (and (id? f)
                        (check-known-calls body f arity #f)
                        (check-known-calls (lambda/k-body lam) f arity #f)
                        (compute-liftable-fvs lam f liftable mutated-vars))))
         ;; Also handle non-recursive letfun/k where lam does not call f:
         (let* ((lam-ok (and (id? f)
                             (let ((self-chk (check-known-calls (lambda/k-body lam) f arity #f)))
                               (or self-chk
                                   (not (any (lambda (v) (id-eq? v f))
                                             (all-ref-vars (lambda/k-body lam))))))))
                (fvs (and lam-ok
                          (check-known-calls body f arity #f)
                          (compute-liftable-fvs lam f liftable mutated-vars))))
           (if (not fvs)
               (fail!)
               (let ((lifted-sym (lift-to-toplevel! f lam fvs)))
                 (record-new! lifted-sym)
                 (let ((rewritten (rewrite-calls! body f lifted-sym fvs)))
                   (walk rewritten liftable)))))))

      (($ lambda/k _ fargs body)
       (let ((inner-liftable
              (if (user-function-lambda? e)
                  ;; Value parameters (excluding continuation arg 0) are liftable.
                  (append (cdr fargs) liftable)
                  ;; Join/binding continuation value parameters are liftable.
                  (append fargs liftable))))
         (lambda/k-body-set! e (walk body inner-liftable))
         e))

      (($ letval/k ($ bind-special-form/k _ var val body))
       (bind-special-form/k-value-set! e (walk val liftable))
       (bind-special-form/k-body-set! e (walk body (cons var liftable)))
       e)

      ((? bind-special-form/k?)
       (bind-special-form/k-value-set!
        e (walk (bind-special-form/k-value e) liftable))
       (bind-special-form/k-body-set!
        e (walk (bind-special-form/k-body e) liftable))
       e)

      (($ app/k _ f args)
       (app/k-func-set! e (walk f liftable))
       (app/k-args-set! e (map (lambda (a) (walk a liftable)) args))
       e)

      (($ seq/k _ es)
       (seq/k-exprs-set! e (map (lambda (x) (walk x liftable)) es))
       e)

      (($ branch/k _ c b1 b2)
       (branch/k-cnd-set! e (walk c liftable))
       (branch/k-tbranch-set! e (walk b1 liftable))
       (branch/k-fbranch-set! e (walk b2 liftable))
       e)

      (($ assign/k _ v rhs)
       (assign/k-expr-set! e (walk rhs liftable))
       e)

      (($ collection/k _ _ _ _ vals)
       (collection/k-value-set! e (map (lambda (x) (walk x liftable)) vals))
       e)

      (else e)))

  (walk expr '()))

;; Whole-program entry point: lifts eligible local functions/loops in all
;; top-level definitions and the main expression, iterating over any newly
;; lifted functions so nested loops are lifted too.
(define (known-lambda-lift-program! main-expr)
  (let ((worklist '())
        (seen (make-hash-table)))
    (top-level-for-each
     (lambda (f _)
       (set! worklist (cons f worklist))))
    (set! worklist (sort worklist (lambda (a b)
                                    (string<? (symbol->string a)
                                              (symbol->string b)))))
    (let lp ((wl worklist))
      (unless (null? wl)
        (let* ((f (car wl))
               (rest (cdr wl))
               (e (top-level-ref f)))
          (if (or (not e) (hash-ref seen f))
              (lp rest)
              (let ((added (list '())))
                (hash-set! seen f #t)
                (top-level-set!
                 f (lift-in-expr e (collect-mutated-vars e) added))
                (lp (append (reverse (car added)) rest)))))))
    (let ((added (list '())))
      (let ((new-main (lift-in-expr main-expr (collect-mutated-vars main-expr) added)))
        ;; Lift any nested loops inside functions lifted from main-expr too.
        (let lp ((wl (reverse (car added))))
          (unless (null? wl)
            (let* ((f (car wl))
                   (rest (cdr wl))
                   (e (top-level-ref f)))
              (if (or (not e) (hash-ref seen f))
                  (lp rest)
                  (let ((more (list '())))
                    (hash-set! seen f #t)
                    (top-level-set!
                     f (lift-in-expr e (collect-mutated-vars e) more))
                    (lp (append (reverse (car more)) rest)))))))
        new-main))))

(define-pass known-lambda-lifting expr
  (lift-in-expr expr (collect-mutated-vars expr) (list '())))
