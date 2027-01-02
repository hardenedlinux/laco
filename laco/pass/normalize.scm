;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2020-2027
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

(define-module (laco pass normalize)
  #:use-module (laco utils)
  #:use-module (laco cps)
  #:use-module (laco types)
  #:use-module (laco pass)
  #:use-module (laco primitives)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:export (cfs
            pack-rest-args
            normalize/preserving
            beta-reduction/preserving))

;; NOTE: Before this fix, normalize claimed there's no ((lambda ...) args)
;;       left after this pass runs, all the applications would be (id args).
;;       That is no longer strictly true: `beta-reduction'/`beta-reduction/preserving'
;;       now deliberately LEAVES an ((lambda ...) args) form in place (does not
;;       substitute/inline it) whenever the lambda's parameter is ever the
;;       target of a `set!' in its body (see `params-has-effect?' below) --
;;       doing the substitution anyway would be unsound, not just non-canonical.
;;       Any later pass, and codegen itself, that was relying on "no applied
;;       lambda survives normalize" as an invariant needs to be checked against
;;       this, since normalize can now hand off a real `(app/k (lambda/k ...) args)'
;;       node instead of always flattening it to `(id args)'. `elre''s case-5
;;       already expects and safely handles this exact shape later in the
;;       pipeline, which is some reassurance that this shape isn't unprecedented,
;;       but it's worth double-checking anything running between normalize and
;;       elre that pattern-matches on app/k shapes.
;;
;; NOTE: We can even perform normalization for applicative-order language like
;;       Scheme after CPS transformation, since the result of all the expressions
;;       had been bounded by the continuation, which guarantees applicative-order.
;;       That's why we only perform normalize/preserving to preserve the binding
;;       of continuations: letval/letcont/letfun...etc, say:
;;       (let ((x (+ 1 2))) (+ x x))
;;       ==>
;;       (letcont ((j (lambda (K)
;;                     ((lambda (k1)
;;                       ((lambda (k2)
;;                         ((lambda (k3) (k1 k3 k2))
;;                          K))
;;                        K))
;;                      +))))
;;        (letval ((y 2))
;;          (letval ((z 1))
;;            (j (+ y z)))))
;;       Please notice that K is the variable which bounds the result of (+ 1 2),
;;       after CPS transformation it's (+ y z), and it was applied in two places
;;       that K appeared. So (+ 1 2) was evaluated just once.
;;       If we don't preserve them, then the program was converted to normal-order.
;;       ==> (+ (+ 1 2) (+ 1 2))
;;       The (+ 1 2) was substituted to two places, and (+ 1 2) will be evaluated
;;       twice. So it's typical normal-order.
;;
;; NOTE: Please notice that the normalize pass is actually normalize/preserving,
;;       since it only substitutes the regular let bindings, and preserving
;;       letval/letcont/letfun...etc, which are useful for CPS optimizing.
;;
;; NOTE: We also provide normalize function which substitute any kinds of let
;;       bindings for debugging.

;; A lambda with a rest parameter (attr `rest' = index of the rest argument)
;; applied directly to actual arguments: pack the arguments from that index
;; into a list and drop the attribute, so the lambda takes a fixed number of
;; arguments and beta-reduction sees one actual per formal.  Always valid,
;; since the application is the lambda's only use.  Returns expr.
(define (pack-rest-args expr)
  (match expr
    (($ app/k _ (? lambda/k? lam) actuals)
     (let* ((attr (cps-attr lam))
            (opt (assoc-ref attr 'rest)))
       (when opt
         (when (< (length actuals) opt)
           (throw 'laco-error pack-rest-args
                  "too few arguments for a lambda with a rest parameter: ~a"
                  (map cps->expr actuals)))
         (let ((rest (list-tail actuals opt)))
           (cps-attr-set! lam (filter (lambda (a) (not (eq? (car a) 'rest)))
                                      attr))
           (app/k-args-set!
            expr
            (append (list-head actuals opt)
                    (list (new-collection/k (new-id "#c-") 'list (length rest)
                                            rest))))))
       expr))
    (else expr)))

;; capture free substitute
(define cfs-uses (make-parameter #f)) ; (args . used-vector) of the current cfs

(define (cfs expr args el)
  ;; A replacement substituted at more than one place is cloned for the
  ;; second and later places: later passes mutate nodes in place, and a node
  ;; shared by two branches (e.g. a join continuation inlined into both arms
  ;; of an `if') would see the edits made for the other branch.  The count
  ;; is shared by the recursive calls of one substitution.
  (if (and (cfs-uses) (eq? (car (cfs-uses)) args))
      (cfs-walk expr args el)
      (parameterize ((cfs-uses (cons args (make-vector (length el) #f))))
        (cfs-walk expr args el))))

(define (cfs-walk expr args el)
  (define used (cdr (cfs-uses)))
  (define (substitute e)
    (cond
     ((list-index (lambda (x) (node-eq? x e)) args)
      => (lambda (i)
           (let ((r (list-ref el i))
                 (a (list-ref args i)))
             ;; Carry forward `*effect-vars*` when substituting a mutated id
             ;; with another id, so downstream passes see the mutation under
             ;; the new identity.
             (when (and (id? r)
                        (or (and (id? e) (is-effect-var? (id-name e)))
                            (and (id? a) (is-effect-var? (id-name a)))))
               (effect-var-register! (id-name r)))
             (cond
              ((not (vector-ref used i))
               (vector-set! used i #t)
               r)
              ((or (lambda/k? r) (app/k? r) (seq/k? r) (branch/k? r)
                   (bind-special-form/k? r))
               ;; new names for the variables bound inside the copy too:
               ;; environments and frame slots are keyed by name
               (clone-fresh r))
              (else r)))))
     (else e)))
  (when (not (= (length args) (length el)))
    (throw 'laco-error cfs
           "BUG: expr: ~a, args: ~a, el: ~a~%" expr args (map cps->expr el)))
  (match expr
    (($ lambda/k ($ cps _ kont name attr) fargs body)
     ;;(format #t "cfs 0 ~a~%" expr)
     (lambda/k-body-set! expr (cfs body args el))
     expr)
    (($ closure/k _ env body)
     (closure/k-body-set! expr (cfs body args el))
     expr)
    (($ app/k ($ cps _ kont name attr) func fargs)
     ;;(format #t "cfs 1 ~a~%" expr)
     (app/k-func-set! expr (cfs func args el))
     (app/k-args-set! expr (map (lambda (ee) (cfs ee args el)) fargs))
     expr)
    (($ seq/k ($ cps _ kont name attr) exprs)
     ;;(format #t "cfs 2 ~a~%" expr)
     (seq/k-exprs-set! expr (map (lambda (ee) (cfs ee args el)) exprs))
     expr)
    ((? bind-special-form/k?)
     (bind-special-form/k-value-set!
      expr (cfs (bind-special-form/k-value expr) args el))
     (bind-special-form/k-body-set!
      expr (cfs (bind-special-form/k-body expr) args el))
     expr)
    (($ branch/k _ cnd b1 b2)
     (branch/k-cnd-set! expr (cfs cnd args el))
     (branch/k-tbranch-set! expr (cfs b1 args el))
     (branch/k-fbranch-set! expr (cfs b2 args el))
     expr)
    (($ assign/k _ v e)
     (assign/k-var-set! expr (cfs v args el))
     (assign/k-expr-set! expr (cfs e args el))
     expr)
    (($ collection/k _ _ _ _ value)
     (collection/k-value-set! expr (map (lambda (e) (cfs e args el)) value))
     expr)
    (($ primitive?)
     (substitute expr))
    (($ id _ name _)
     (substitute expr))
    (($ lvar ($ id _ name _) _)
     (substitute expr))
    (else expr)))

;; NOTE: substituting a lambda's formal parameters with the actual
;; argument expressions (beta-reduction/`cfs') is only sound when none
;; of those parameters is ever the target of a `set!' inside the body.
;; If a parameter IS mutated, substituting it away means the `set!'
;; ends up operating directly on whatever expression was passed in --
;; e.g. `((lambda (tmp) (set! tmp x) ...) outer-tmp)' would, after an
;; unconditional substitution, turn into `(set! outer-tmp x) ...',
;; silently merging a fresh local binding into whatever the caller
;; passed, such as an outer/global variable of the same shadowed name.
;;
;; `any-effect-var?' (in (laco cps)) is the single shared check for
;; this, also used by `elre''s case-5, so both passes agree on exactly
;; what "safe to inline" means instead of drifting apart. It's safe to
;; call here even though this pass runs before `effect-analysis',
;; because the underlying *effect-vars* table is already populated
;; during CPS construction (see `comp-cps' and `alpha-renaming' in
;; (laco cps)) -- `effect-analysis' isn't the only writer, just an
;; additional pass over it.
(define (params-has-effect? params)
  (any-effect-var? params))

;; True iff identifier `v' appears at most once in `expr' and never inside
;; a nested `lambda/k' (so substituting a mutable heap allocation like
;; `collection/k' preserves exact allocation count and object identity).
(define (single-non-lambda-ref? expr v)
  (let ((cnt 0) (in-lam? #f))
    (define (walk e under-lam?)
      (match e
        ((? id?)
         (when (id-eq? e v)
           (set! cnt (+ cnt 1))
           (when under-lam? (set! in-lam? #t))))
        (($ lambda/k _ _ body) (walk body #t))
        (($ app/k _ f args)
         (walk f under-lam?)
         (for-each (lambda (a) (walk a under-lam?)) args))
        ((? bind-special-form/k?)
         (walk (bind-special-form/k-value e) under-lam?)
         (walk (bind-special-form/k-body e) under-lam?))
        (($ seq/k _ es) (for-each (lambda (x) (walk x under-lam?)) es))
        (($ branch/k _ c b1 b2)
         (walk c under-lam?) (walk b1 under-lam?) (walk b2 under-lam?))
        (($ assign/k _ _ rhs) (walk rhs under-lam?))
        (($ collection/k _ _ _ _ vals)
         (for-each (lambda (x) (walk x under-lam?)) vals))
        (_ #f)))
    (walk expr #f)
    (and (not in-lam?) (<= cnt 1))))

(define (duplicates-collection? params args body)
  (any (lambda (p a)
         (and (collection/k? a)
              (not (single-non-lambda-ref? body p))))
       params args))

(define (beta-reduction expr)
  (match (pack-rest-args expr)
    (($ app/k ($ cps _ kont _ _) ($ lambda/k _ params body) args)
     ;;(display "beta 0\n")
     (cond
      ((and (= (length params) 1)
            (duplicates-collection? params args body))
       ;; Bind mutable heap allocation once via `letcont/k' rather than
       ;; duplicating it across multiple uses or inside a nested lambda.
       (let ((j (new-id "#jcont-alloc-")))
         (new-letcont/k j (new-lambda/k params (beta-reduction body) #:kont kont)
                        (new-app/k j (map beta-reduction args) #:kont kont)
                        #:kont kont)))
      ((params-has-effect? params)
       (app/k-func-set! expr (beta-reduction (app/k-func expr)))
       (app/k-args-set! expr (map beta-reduction args))
       expr)
      (else
       (beta-reduction
        (cfs (beta-reduction body)
             params
             (beta-reduction args))))))
    (($ app/k _ f args)
     (app/k-args-set! expr (map beta-reduction args))
     expr)
    (($ lambda/k _ args body)
     ;;(display "beta 2\n")
     (lambda/k-body-set! expr (beta-reduction body))
     expr)
    (($ branch/k _ cnd b1 b2)
     (branch/k-cnd-set! expr (beta-reduction cnd))
     (branch/k-tbranch-set! expr (beta-reduction b1))
     (branch/k-fbranch-set! expr (beta-reduction b2))
     expr)
    (($ seq/k _ e)
     (seq/k-exprs-set! expr (map beta-reduction e))
     expr)
    ((? bind-special-form/k? bsf)
     (beta-reduction
      (new-app/k (make-lambda/k (list (cps-kont bsf) (cps-name bsf) (cps-attr bsf))
                                (list (bind-special-form/k-var bsf))
                                (bind-special-form/k-body bsf))
                 (beta-reduction (bind-special-form/k-value bsf)))))
    (($ collection/k _ _ _ _ value)
     (collection/k-value-set! expr (map beta-reduction value))
     expr)
    (($ assign/k _ v e)
     (assign/k-expr-set! expr (beta-reduction e))
     expr)
    (else expr)))

;; Pure primitives whose single-use call can be safely substituted in CBV
;; beta-reduction without dropping, duplicating, or reordering side effects.
;; Heap-reading primitives (car, cdr, vector-ref, string-ref, bytevector-u8-ref)
;; are intentionally excluded because a mutator (e.g. vector-set! in swap!)
;; may run between the binding and its use.
(define *pure-beta-prims*
  '(+ - * / = < > <= >= eq? eqv? equal? not
    null? pair? list? vector? bytevector? string? char? symbol?
    number? integer? rational? real? complex? exact? inexact? boolean?
    procedure? primitive? keyword?
    vector-length string-length bytevector-length
    char->integer integer->char
    quotient remainder modulo gcd lcm floor ceiling truncate round
    floor-quotient floor-remainder truncate-quotient truncate-remainder
    numerator denominator expt sqrt exact-integer-sqrt))

(define (pure-prim-app? e)
  (match e
    (($ app/k _ ($ primitive _ pname _ _ _) args)
     (and (memq pname *pure-beta-prims*)
          (every (lambda (a)
                   (or (constant/k? a) (id? a) (primitive? a) (pure-prim-app? a)))
                 args)))
    (else #f)))

(define (safe-beta-args? params args body)
  (and (= (length params) (length args))
       (not (params-has-effect? params))
       (not (duplicates-collection? params args body))
       (let ((refs (all-ref-vars body)))
         (every (lambda (p a)
                  (cond
                   ((or (constant/k? a) (id? a) (lambda/k? a) (primitive? a)
                        (collection/k? a) (pure-prim-app? a))
                    #t)
                   (else
                    ;; Never drop an impure expression when its binder is unused
                    ;; (e.g. `(let ((x (display ...))) body)`).
                    (any (lambda (v) (and (id? v) (id-eq? v p))) refs))))
                params args))))

(define (beta-reduction/preserving expr)
  (match (pack-rest-args expr)
    (($ app/k _ ($ lambda/k _ params body) args)
     ;;(display "beta 0\n")
     (cond
      ((not (safe-beta-args? params args body))
       (app/k-func-set! expr (beta-reduction/preserving (app/k-func expr)))
       (app/k-args-set! expr (map beta-reduction/preserving args))
       expr)
      (else
       (beta-reduction/preserving
        (cfs (beta-reduction/preserving body)
             params
             (beta-reduction/preserving args))))))
    (($ app/k _ f args)
     (app/k-args-set! expr (map beta-reduction/preserving args))
     expr)
    (($ lambda/k _ args body)
     ;;(display "beta 2\n")
     (lambda/k-body-set! expr (beta-reduction/preserving body))
     expr)
    (($ branch/k _ cnd b1 b2)
     (branch/k-cnd-set! expr (beta-reduction/preserving cnd))
     (branch/k-tbranch-set! expr (beta-reduction/preserving b1))
     (branch/k-fbranch-set! expr (beta-reduction/preserving b2))
     expr)
    (($ seq/k _ e)
     (seq/k-exprs-set! expr (map beta-reduction/preserving e))
     expr)
    (($ collection/k _ var type size value)
     (collection/k-value-set! expr (beta-reduction/preserving value))
     expr)
    ((? bind-special-form/k?)
     (bind-special-form/k-value-set!
      expr (beta-reduction/preserving (bind-special-form/k-value expr)))
     (bind-special-form/k-body-set!
      expr (beta-reduction/preserving (bind-special-form/k-body expr)))
     expr)
    (($ collection/k _ _ _ _ value)
     (collection/k-value-set! expr (map beta-reduction/preserving value))
     expr)
    (($ assign/k _ v e)
     (assign/k-expr-set! expr (beta-reduction/preserving e))
     expr)
    (else expr)))

(define (eta-reduction expr)
  (match expr
    ;; FIXME: deal with args
    (($ lambda/k _ arg ($ app/k _ f ((? (lambda (a) (id-eq? a arg))))))
     ;;(display "eta-0\n")
     (eta-reduction f))
    (($ branch/k _ cnd b1 b2)
     (branch/k-cnd-set! expr (eta-reduction cnd))
     (branch/k-tbranch-set! expr (eta-reduction b1))
     (branch/k-fbranch-set! expr (eta-reduction b2))
     expr)
    (($ seq/k ($ cps _ kont name attr) exprs)
     ;;(display "eta-1\n")
     (seq/k-exprs-set! expr (map eta-reduction exprs))
     expr)
    (($ collection/k _ var type size value)
     (collection/k-value-set! expr (eta-reduction value))
     expr)
    ((? bind-special-form/k?)
     (bind-special-form/k-value-set!
      expr (eta-reduction (bind-special-form/k-value expr)))
     (bind-special-form/k-body-set!
      expr (eta-reduction (bind-special-form/k-body expr)))
     expr)
    (($ collection/k _ _ _ _ value)
     (collection/k-value-set! expr (eta-reduction value))
     expr)
    (($ assign/k _ v e)
     (assign/k-expr-set! expr (eta-reduction e))
     expr)
    (else expr)))

(define (normalize expr)
  (fold (lambda (f p) (f p))
        expr
        (list beta-reduction
              eta-reduction)))

(define (normalize/preserving expr)
  (fold (lambda (f p) (f p))
        expr
        (list beta-reduction/preserving
              eta-reduction)))

(define-pass normalize cps (normalize/preserving cps))
