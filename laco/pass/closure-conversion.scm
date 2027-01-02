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

(define-module (laco pass closure-conversion)
  #:use-module (laco utils)
  #:use-module (laco types)
  #:use-module (laco cps)
  #:use-module (laco env)
  #:use-module (laco primitives)
  #:use-module (laco pass normalize)
  #:use-module (laco pass)
  #:use-module (laco records)
  #:use-module (ice-9 match)
  #:use-module (ice-9 pretty-print)
  #:use-module (ice-9 regex)
  #:use-module ((srfi srfi-1) #:select (fold-right any))
  #:export (var-conversion))

;; NOTE:
;; 1. We only perform CC after DCE, so there's no unused binding.
;; 2. We distinct local bindings and free vars. Both of them are ordered in a
;;    queue. This is useful when we perform linearization for codegen.
;; 3. We use flat-closure design, which put all free variables with values in
;;    a single record of the function. This may save some available RAMs for embedded
;;    system albeit increased the LEF size.
;; 4. According to Appel's book, we must perform heap-exhausted test. However,
;;    we leave this duty to the VM when it calls procedure each time. This may
;;    save some RAMs compared to the code injection.
;; 5. CPS has no explicit loops, this may cause redundant heap-exhausted test.
;;    We may do specific optimizings for tail call in the future.
;; 6. Different from the passes, we use CPS constructor here for taking advantage of
;;    type checking in record type.

;; Closure design
;; Closures will try to capture all free-vars into env.
;;
;; Closure on stack
;; Instr -> create-closure-object
;; Free-vars are not actually captured, they’re referenced from stack.
;; The closure doesn’t escape.
;; NOTE: Laco will give hint for optimizing closure-on-stack, however, whether to use it
;;       depends on the VM implementation.
;;
;; Closure on heap
;; Instr -> capture-closure-object
;; Free-vars are captured and stored into the heap.
;; The closure has escaped when:
;; 1. Pass as argument to non-primitive (except for prim:return)
;; 2. Return from the scope where it was created
;;
;; Optimizing
;; 1. We can name the anonymous function, and lift it as a global in lambda-lifting.
;;    So that we don’t have to capture closure on heap. If we want to do this, all
;;    free-vars must be confirmed statically, say, all free-vars are not parameters
;;    of any upper closure. For closure returned from closure, it’s impossible to be
;;    confirmed statically.
;; 2. For function that is not passed as an argument, we've known all the call sites
;;    of it, this is called `known function'. We can pass all free-vars as arguments
;;    to it, so it's not a closure anymore.

(define *env-table* (make-hash-table))
(define (env-ref name) (hash-ref *env-table* name 'global))
(define (env-set! name e)
  (hash-set! *env-table* name e))

(define *rec-stack* (new-stack))
(define (check-recursive fid)
  (memq fid (stack-slots *rec-stack*)))
(define (rec-register! fid)
  (when (and fid (not (check-recursive fid)))
    (stack-push! *rec-stack* fid)))

(define is-named-let-scope? (make-parameter #f))

;; v is referred to once in expr, and not inside a lambda
(define (single-direct-ref? expr v)
  (define name (id-name v))
  (define count 0)
  (define under-lambda? #f)
  (let walk ((e (cps->expr expr)) (in-lambda? #f))
    (cond
     ((eq? e name)
      (set! count (+ count 1))
      (when in-lambda? (set! under-lambda? #t)))
     ((pair? e)
      (let ((l? (or in-lambda? (eq? (car e) 'lambda))))
        (walk (car e) l?)
        (walk (cdr e) l?)))))
  (and (= count 1) (not under-lambda?)))

;; Bounded CPS AST size check: #t as soon as `expr' has >= `limit' nodes.
(define (cps-size-exceeds? expr limit)
  (let ((n 0))
    (let walk ((e expr))
      (when (< n limit)
        (set! n (+ n 1))
        (match e
          (($ app/k _ f args)
           (walk f) (for-each walk args))
          (($ lambda/k _ _ b)
           (walk b))
          (($ closure/k _ _ b)
           (walk b))
          (($ branch/k _ c t f)
           (walk c) (walk t) (walk f))
          (($ seq/k _ es)
           (for-each walk es))
          (($ assign/k _ _ val)
           (walk val))
          (($ collection/k _ _ _ _ vals)
           (for-each walk vals))
          ((? bind-special-form/k?)
           (walk (bind-special-form/k-value e))
           (walk (bind-special-form/k-body e)))
          (else #f))))
    (>= n limit)))

;; inside the body of a function (a frame of its own)
(define in-function? (make-parameter #f))

(define (lifted-closure? expr)
  (let ((name (cps->name-string expr)))
    (string-match "#closure-(assign|func|expr)-lift-" name)))

(define (is-tmp-var? sym)
  (let ((name (symbol->string sym)))
    (string-match "#(global|local)-tmp-" name)))

;; Structural, local check: does EXPR contain an `assign/k' whose target
;; is (by object identity, via `id-eq?') the same id as TARGET?
;;
;; This is deliberately NOT implemented via the global, name-keyed
;; `*effect-vars*' registry (`is-effect-var?'/`any-effect-var?'). That
;; registry is populated once, when a source-level `set!' is first
;; converted from AST to CPS (in `ast->cps'), keyed by whatever the
;; assigned variable's id-name is *at that time*. `alpha-renaming' (in
;; (laco cps)) knows to carry that registration forward whenever *it*
;; renames a variable, but closure-conversion's own `cfs'-based
;; substitutions below (introducing a freshly-created id, e.g. a
;; synthesized top-level temp, in place of another) have no equivalent
;; carry-forward step. So a variable that closure-conversion is about to
;; make the target of a `set!' (once substitution completes) can still
;; report `any-effect-var?' => #f for its new identity, even though it
;; is, in fact, about to be mutated. Walking the actual body once, right
;; here, sidesteps that gap entirely instead of relying on a registry
;; that isn't guaranteed to have followed the substitution.
(define (mutates-var? expr target)
  (match expr
    (($ assign/k _ v e)
     (or (id-eq? v target) (mutates-var? e target)))
    (($ app/k _ f args)
     (or (mutates-var? f target)
         (any (lambda (a) (mutates-var? a target)) args)))
    (($ lambda/k _ _ body) (mutates-var? body target))
    (($ closure/k _ _ body) (mutates-var? body target))
    (($ seq/k _ exprs) (any (lambda (e) (mutates-var? e target)) exprs))
    ((? bind-special-form/k?)
     (or (mutates-var? (bind-special-form/k-value expr) target)
         (mutates-var? (bind-special-form/k-body expr) target)))
    (($ branch/k _ cnd b1 b2)
     (or (mutates-var? cnd target)
         (mutates-var? b1 target)
         (mutates-var? b2 target)))
    (($ collection/k _ _ _ _ value)
     (any (lambda (v) (mutates-var? v target)) value))
    (else #f)))

(define *heap-mutator-prims*
  '(set-car! set-cdr! vector-set! string-set! bytevector-u8-set!
    list-set! %string-copy! %string-fill! %bytevector-copy!))

;; True iff `expr' contains any heap mutation, variable assignment, or
;; non-primitive call that could mutate mutable heap state before a
;; substituted read expression is evaluated (e.g. `vector-swap!').
(define (may-mutate-heap? expr)
  (match expr
    (($ assign/k _ _ _) #t)
    (($ app/k _ f args)
     (or (not (primitive? f))
         (memq (primitive-name f) *heap-mutator-prims*)
         (any may-mutate-heap? args)))
    (($ lambda/k _ _ body) (may-mutate-heap? body))
    (($ closure/k _ _ body) (may-mutate-heap? body))
    (($ seq/k _ exprs) (any may-mutate-heap? exprs))
    ((? bind-special-form/k?)
     (or (may-mutate-heap? (bind-special-form/k-value expr))
         (may-mutate-heap? (bind-special-form/k-body expr))))
    (($ branch/k _ c b1 b2)
     (or (may-mutate-heap? c) (may-mutate-heap? b1) (may-mutate-heap? b2)))
    (($ collection/k _ _ _ _ vals) (any may-mutate-heap? vals))
    (_ #f)))

;; True iff identifier `v' appears more than once in `expr'.
(define (multi-ref? expr v)
  (let ((name (id-name v))
        (count 0))
    (let walk ((e (cps->expr expr)))
      (cond
       ((eq? e name) (set! count (+ count 1)))
       ((pair? e)
        (walk (car e))
        (when (<= count 1) (walk (cdr e))))))
    (> count 1)))

(define* (cc expr #:optional (mode 'normal) #:key (finish? #f))
  (match (pack-rest-args expr)
    (($ app/k ($ cps _ kont name attr) (? app/k? f) args)
     ;; Compound expression in callee position (e.g. `((cdr content))'):
     ;; LIR requires `app/k-func' to be an id or primitive, so evaluate `f'
     ;; into a temporary local/global slot before invoking it.
     (cond
      ((and (in-function?) (not (toplevel? (current-env))))
       (let ((tmp (new-id "#local-callee-"))
             (fv (cc f)))
         (env-local-push! (current-env) tmp)
         (set-object-property! fv 'keep-value #t)
         (make-seq/k (list kont name (acons 'keep-locals 1 attr))
                     (list fv (cc (make-app/k (list kont (new-id "#kont-") attr)
                                              tmp args))))))
      (else
       (let ((tmp (new-id "#global-callee-")))
         (top-level-set! (id-name tmp) (new-constant/k (gen-constant #f)))
         (make-seq/k (list kont name attr)
                     (list (new-assign/k tmp (cc f))
                           (cc (make-app/k (list kont (new-id "#kont-") attr)
                                           tmp args))))))))
    (($ app/k _ f (($ lambda/k ($ cps _ kont name attr) (k) body) args ...))
     (=> failed!)
     ;; Flatten args in application
     ;; NOTE:
     ;; (f (lambda (k) body) args)
     ;; <==> body[k/(f restore args)]
     ;; Only substitute `value' directly when `k' is used at most once in
     ;; direct (non-lambda) position; otherwise materialize `value' once so
     ;; side-effecting calls like `(double-val (tick!))' are never duplicated.
     (cond
      ((not (assoc-ref attr 'binding)) (failed!))
      ((and (in-function?) (multi-ref? body k))
       ;; Do not flatten when `k' is referenced more than once inside a
       ;; function: substituting `value' would duplicate the call, and pushing
       ;; a local here is invalid if we are inside a pending call argument.
       ;; Falling back keeps the CPS continuation so `f' runs once and passes
       ;; its result in `k'.
       (failed!))
      ((and (not (in-function?)) (multi-ref? body k))
       (let ((value (new-app/k f `(,prim:restore ,@args)
                               #:attr '((keep-result? #t))))
             (tmp (new-id "#global-res-")))
         (top-level-set! (id-name tmp) (new-constant/k (gen-constant #f)))
         (make-seq/k (list kont name attr)
                     (list (new-assign/k tmp (cc value))
                           (cc (cfs body (list k) (list tmp)))))))
      ((not (toplevel? (current-env)))
       ;; Inside a function: the value of (f restore args) replaces k and
       ;; stays on the stack as an operand, the body belongs to the
       ;; function's own frame.  It is converted in the function's
       ;; environment: a separate one numbered its locals from 0, and k is
       ;; no frame slot.
       ;; f and args are converted once, as part of the body below
       (let ((value (new-app/k f `(,prim:restore ,@args)
                               #:attr '((keep-result? #t)))))
         (cc (cfs body (list k) (list value)))))
      (else
       (let* ((frees (fix-fv (free-vars expr #t)))
              (env (new-env (id-name name) (list k) frees)))
         (extend-env! (current-env) env)
         (parameterize ((current-env env)
                        (current-kont name))
           (env-set! (id-name name) env)
           ;;(clean-tail-call! expr)
           (env-local-push! (current-env) k)
           (let ((value (new-app/k f `(,prim:restore ,@args)
                                   #:attr '((keep-result? #t)))))
             (cc (cfs body (list k) (list value)))))))))
    (($ lambda/k ($ cps _ kont name attr) args body)
     (let* ((frees (fix-fv (free-vars expr #t)))
            (env (new-env (id-name name) args frees))
            (def (assoc-ref attr 'def)))
       (extend-env! (current-env) env)
       (closure-set! (id-name name) env)
       (parameterize ((current-env env)
                      (current-branch-path '()) ; a new frame
                      (in-function? #t)
                      (current-kont name)
                      (current-def (or (has-renamed? def) def (current-def))))
         (env-set! (id-name name) env)
         (case mode
           ((normal)
            ;; NOTE: closure-lifted and lambda-lifted are mutual exclusive.
            ;;       If a closure was lifted to the global in lambda-lifting pass, then
            ;;       its closure-lifted flag would be removed, and lambda-lifted flag was
            ;;       enabled.
            (cond
             ((or (assoc-ref attr 'closure-lifted)
                  (and (not (assoc-ref attr 'lambda-lifted)) (is-escaped? expr)))
              (make-closure/k (list kont name attr) env (cc body 'closure)))
             (else
              (make-lambda/k (list kont name attr) args (cc body)))))
           ((closure closure-in-pcall)
            ;; NOTE:
            ;; 1. Counting frame size for each closure env in lir
            ;; 2. For 'closure mode, fvars must be converted to lvar
            (make-closure/k (list kont name (if (eq? mode 'closure-in-pcall)
                                                (assoc-set! attr 'closure-in-call #t)
                                                attr))
                            env (cc body 'closure)))
           (else (throw 'laco-error cc "Invalid cc mode `~a'~%" mode))))))
    ;; (($ closure/k ($ cps _ kont name attr) env body)
    ;;  ;; TODO: The escaping function will be converted to closure/k.
    ;;  ;;       This will need escaping analysis or liveness analysis.
    ;;  (closure-set! (id-name name) (current-env))
    ;;  (parameterize ((current-env env))
    ;;    (make-closure/k (list kont name attr) (current-env) (cc body))))
    (($ branch/k ($ cps _ kont name attr) cnd b1 b2)
     (let* ((c (cc cnd))
            (t (parameterize ((current-branch-path
                               (cons (list (id-name name) 'then)
                                     (current-branch-path))))
                 (cc b1)))
            (e (parameterize ((current-branch-path
                               (cons (list (id-name name) 'else)
                                     (current-branch-path))))
                 (cc b2))))
       (make-branch/k (list kont name attr) c t e)))
    (($ collection/k ($ cps _ kont name attr) var type size value)
     (let ((env (if (toplevel? (current-env))
                    (new-env (id-name name) '() (fix-fv (free-vars expr)))
                    (current-env))))
       (make-collection/k (list kont name attr)
                          var type size
                          (map cc value))))
    (($ seq/k ($ cps _ kont name attr) exprs)
     (let ((new (map cc exprs)))
       ;; the first `keep-locals' values become locals of the frame: they
       ;; stay on the stack (see the seq/k case of cps->lir)
       (and=> (assoc-ref attr 'keep-locals)
              (lambda (n)
                (for-each (lambda (e) (set-object-property! e 'keep-value #t))
                          (list-head new (min n (length new))))))
       (make-seq/k (list kont name attr) new)))
    (($ letfun/k ($ bind-special-form/k ($ cps _ kont name attr) fname func body))
     (let ((env (if (toplevel? (current-env))
                    (new-env (id-name fname) '() (fix-fv (free-vars expr)))
                    (current-env))))
       (env-local-push! env fname)
       (parameterize ((current-env env))
         (env-set! (id-name fname) env)
         (make-letfun/k (list kont name attr)
                        fname
                        (cc func)
                        (cc body)))))
    (($ letcont/k ($ bind-special-form/k ($ cps _ kont name attr) jname jcont body))
     ;; 1. In closure-conversion, we eliminate all letcont/k, the bindings will be
     ;;    merged into the current-env.
     ;; 2. For non-escaping situation, we perform inline to eliminate letcont/k.
     ;;    For escaping, we will convert the escaped closure to closure/k.
     ;; 3. I was considering to perform assignment-elimination to transform all
     ;;    local assignments to bindings. However, it's not good for embedded
     ;;    system, since every assignment increases stack. So we still make
     ;;    assignment an instruction.
     ;; 4. Although we can set bindings to global, and it's safe because of
     ;;    alpha-renaming, however, it can't be recycled by GC when the scope ends.
     ;; 5. Don't create env here.

     ;; Possble cases:
     ;; 2. let-binding evaluated value of a func
     ;;    (letcont/k ((j (lambda (x0) jbody)))
     ;;      (func[k] j))
     ;;   E.g: (let ((x (func)))
     ;;         (display x))
     ;;        ==> (letcont/k ((j (lambda (x0) (display x0))))
     ;;              (func[k] j))
     ;;   NOTE: func[k] means CPS-converted func
     ;;
     ;; 3. common CPS
     ;;    (letcont/k ((j (lambda (k) jbody))) (_ j args))
     ;;
     ;; 4. Sequence
     ;;    (letcont/k ((j (begin jbody))) (begin j exprs))
     ;;
     ;; 5. Constant
     ;;    (letcont/k ((j (letval/k ((v [constant])) vbody))) cbody)
     ;;

     (parameterize ((current-def (id-name jname)))
       (rec-register! (current-def))
       (match expr
         ;; (($ letcont/k ($ bind-special-form/k _ (? lifted-closure? fname) func (? assign/k?)))
         ;;  (=> failed!)
         ;;  (cond
         ;;   ((toplevel? (current-env))
         ;;    (failed!))
         ;;   (else
         ;;    (env-local-push! (current-env) fname)
         ;;    (cc func))))
         (($ letcont/k ($ bind-special-form/k _ (? lifted-closure? fname) func fbody))
          (=> failed!)
          (cond
           ((and (in-function?) (not (toplevel? (current-env))))
            (env-local-push! (current-env) fname)
            (cc
             (make-seq/k
              (list kont name (acons 'keep-locals 1 attr))
              (list
               func
               fbody))))
           ((lambda/k? func)
            ;; At top level there is no frame to keep the closure in, and
            ;; nothing to capture: the continuation is used as a function
            ;; value in place (it is lifted to a global later).
            (cc (cfs fbody (list fname) (list func))))
           (else (failed!))))
         (($ letcont/k ($ bind-special-form/k _ jname
                          ($ lambda/k _ (jargs) jbody)
                          ($ app/k _ _ ((? (lambda (v)
                                             (and (not (id-eq? v jname))
                                                  (not (lambda/k? v))))
                                           arg)))))
          ;; 1. let-binding:
          ;;    (letcont/k ((j (lambda (x) jbody)))
          ;;      (j const-or-value-form))
          ;;    ==> (begin
          ;;          const-or-nonfunc as new-local
          ;;          jbody[k/new-local])
          ;;   NOTE: For function binding, we have letfun/k
          ;;   E.g: (let ((x (list-ref '(1 2 3) 0)))
          ;;          (display x))
          ;;        ==> (letcont/k ((j (lambda (x0) (display x0))))
          ;;              (j (list-ref '(1 2 3) 0)))
          ;;        ==> (begin
          ;;              (list-ref '(1 2 3) 0) as local-0
          ;;              (display local-0))
          ;;   NOTE: This conversion is necessary for appplicable-order before CFS.
          ;;
          (let ((tmpvar (if (toplevel? (current-env))
                            (new-id "#global-tmp-")
                            (new-id "#local-tmp-"))))
            (cond
             ((toplevel? (current-env))
              (cond
               ;; NOTE: This used to be `(or (id? arg) (app/k? arg))' with no
               ;; further check, unconditionally substituting `jargs' (the
               ;; let-bound variable, here still correctly alpha-renamed and
               ;; distinct from any same-named outer variable) with `arg'
               ;; (the right-hand-side expression) throughout `jbody' via
               ;; `cfs'. That is only sound when `jargs' is never the target
               ;; of a `set!' inside `jbody' -- otherwise the substitution
               ;; makes the `set!' operate directly on whatever `arg' is,
               ;; e.g. `(let ((tmp tmp)) (set! tmp x) ...)' at the top level
               ;; would collapse the fresh local `tmp' into the outer/global
               ;; `tmp' it was supposed to shadow. `any-effect-var?' (also
               ;; used by `normalize' and `elre' for the exact same purpose,
               ;; and already used two clauses below in this same file for
               ;; the analogous direct-application case) is the shared check
               ;; for this.
               ;;
               ;; That guard alone isn't sufficient, though: it only checks
               ;; whether the LET'S OWN bound variable (`jargs') gets
               ;; mutated. The symmetric failure mode is `arg' itself (when
               ;; it's a plain variable reference) getting mutated *later*
               ;; in `jbody', after the point where this binding is supposed
               ;; to freeze a snapshot of its value. Direct substitution
               ;; turns "read a value captured once, at binding time" into
               ;; "read the live variable, wherever it's referenced" --
               ;; sound only if that variable never changes over the
               ;; lifetime of `jbody'. This is exactly what broke the
               ;; hygienic `swap!' macro once its caller's own bindings (the
               ;; things `swap!'s temporary got substituted down to) were
               ;; themselves mutated by the swap: substituting away the
               ;; macro's `tmp' turned its "frozen copy of the original
               ;; value" into a second live reference to a variable that the
               ;; very next statement had already reassigned.
               ;; A call is substituted only where it is evaluated exactly
               ;; as often as before: one reference, not inside a function
               ;; (e.g. `(let ((v (make-vector 5))) ...)' must allocate one
               ;; vector however often a closure in the body refers to v).
               ((and (or (id? arg)
                         (and (app/k? arg)
                              (not (may-mutate-heap? jbody))
                              (single-direct-ref? jbody jargs)))
                     (not (any-effect-var? (list jargs)))
                     (not (and (id? arg) (mutates-var? jbody arg))))
                (cc (cfs jbody
                         (list jargs)
                         (list arg))))
               (else
                ;; NOTE: This used to do
                ;;   (top-level-set! (id-name tmpvar) (cc arg))
                ;; i.e. stash `arg''s CPS directly as `tmpvar''s *define-time*
                ;; initializer. `top-level-set!' just drops an entry into a
                ;; flat hash table (see (laco env)'s `*top-level*'), and
                ;; `top-level->body-list' dumps ALL such entries as `define's
                ;; ahead of the executable `begin' body, in unspecified
                ;; (hash-table) order -- there is no dependency tracking at
                ;; all. That's fine when the initializer is self-contained
                ;; (a constant, a fresh closure), but `arg' can itself be a
                ;; reference to another top-level variable, e.g.
                ;; `(let ((tmp tmp)) (set! tmp x) ...)' at the top level,
                ;; where `arg' is the outer `tmp'. Emitting that as a
                ;; define-time initializer can legally end up placed BEFORE
                ;; `tmp' itself is defined, which is not just wrong output
                ;; order -- it changes *when* `arg' is evaluated, silently
                ;; reading `tmp' at module-load time instead of at the point
                ;; in program order where the original `let' appeared. Left
                ;; alone this doesn't always fail loudly: it only threw
                ;; `cps->lir' here because forward references aren't
                ;; supported at all, but with a different shape it could
                ;; just as easily read a stale/placeholder value with no
                ;; error whatsoever.
                ;;
                ;; The fix follows the same convention `ast->cps' already
                ;; uses when a second top-level `define' for an existing
                ;; global is really an assignment (see the `def' case in
                ;; (laco cps)): `top-level-set!' only reserves the global's
                ;; slot (with an inert placeholder), and the actual value is
                ;; written via a real `assign/k', spliced into the `begin'
                ;; body in the correct program-order position -- exactly
                ;; where the eliminated `letcont/k' used to sit.
                ;; NOTE: `*laco/unspecified*' is not a placeholder
                ;; `create-constant-object' (in (laco object)) knows how to
                ;; build -- it only handles integer/list/char/real/complex/
                ;; rational/string/symbol/keyword/boolean/bytevector, and
                ;; throws "Invalid type `unspecified'!" the moment `cps->lir'
                ;; tries to turn this placeholder into a real constant object.
                ;; `gen-constant' (exported by (laco types), already used
                ;; throughout the compiler for turning a raw Scheme value into
                ;; the right constant/type pair) with `#f' gives a genuinely
                ;; constructible placeholder -- its value is never read before
                ;; the real `assign/k' below overwrites it, so any constructible
                ;; inert value works.
                (top-level-set! (id-name tmpvar) (new-constant/k (gen-constant #f)))
                (make-seq/k
                 (list kont name attr)
                 (list
                  (new-assign/k tmpvar (cc arg))
                  (cc (cfs jbody
                           (list jargs)
                           (list tmpvar))))))))
             (else
              (let ((def (id-name jargs)))
                (env-local-push! (current-env) tmpvar)
                (when (and def (not (has-renamed? def)))
                  ;; If the current-def was registered as a named-let var, then update
                  ;; its local name
                  ;; Why (after-rename def) rather than def here???
                  (renamed-update! def (id-name tmpvar))
                  ;; (format #t "RENAME:  ~a ------------------ ~a~%" def (id-name tmpvar))
                  ;; (read)
                  (set! def (after-rename def)))
                ;; Already renamed: the same binding converted again, in a
                ;; copy (e.g. the other arm of an `if').  This copy has its
                ;; own local, and recursive references to it must be found
                ;; as such (named-let), or they would be captured by value
                ;; before the assignment below.
                (when (and def (has-renamed? def)
                           (not (eq? def (id-name tmpvar)))
                           (not (eq? (after-rename def) (id-name tmpvar))))
                  (set! def (id-name tmpvar)))
                (parameterize ((current-def def))
                  ;; (pk "-------------------start---------------------")
                  ;; (pk "=============== current-def" (current-def))
                  ;; (pretty-print (cps->expr expr))
                  ;; (pk "-------------------end-----------------------")
                  ;; (pk "upper def" (id-name jargs))
                  ;; (pk "def" (current-def))
                  ;; (pk "after-name" (after-rename (id-name jargs)))
                  ;; (read)
                  (rec-register! def)
                  (cc
                   (make-seq/k
                    (list kont name (acons 'keep-locals 1 attr))
                    (list
                     arg
                     (cfs jbody
                          (list jargs)
                          (list tmpvar)))))))))))
         (($ letcont/k ($ bind-special-form/k _ jname
                          ($ letfun/k ($ bind-special-form/k _ fname func fbody))
                          ($ seq/k _ (e))))
          ;; 6. Function
          ;;    (letcont/k ((j (letval/k ((f function)) fbody))) (begin j))
          ;;   ==> fbody[f/function]
          (=> failed!)
          (cond
           ((not (id-eq? e jname))
            (failed!))
           (else
            (parameterize ((current-def (id-name fname)))
              (rec-register! (current-def))
              (cc (cfs fbody (list fname) (list func)))))))
         (($ letcont/k ($ bind-special-form/k _ jname (? lambda/k? jcont) body))
          ;; 7. Multi-use join-point continuation: bind once as a shared local
          ;;    closure instead of duplicating `jcont' into every branch arm
          ;;    (prevents 2^k blowup across chained `let*'/`if'/`cond' forms).
          (=> failed!)
          (if (and (in-function?)
                   (not (toplevel? (current-env)))
                   (null? (current-branch-path))
                   (= (length (lambda/k-args jcont)) 1)
                   (not (kont-eq? (car (lambda/k-args jcont)) (cps-kont jcont)))
                   (not (assoc-ref (cps-attr jcont) 'branch))
                   (not (assoc-ref (cps-attr jcont) 'rest))
                   (multi-ref? body jname)
                   (cps-size-exceeds? jcont 10))
              (begin
                (cps-property-set! jcont 'closure-lifted #t)
                (env-local-push! (current-env) jname)
                (cc
                 (make-seq/k
                  (list kont name (acons 'keep-locals 1 attr))
                  (list jcont body))))
              (failed!)))
         (else
          (cc (cfs body (list jname) (list jcont)))))))
    (($ letval/k ($ bind-special-form/k ($ cps _ kont name attr) var value body))
     (env-local-push! (current-env) var)
     (make-letval/k (list kont name attr)
                    var
                    (cc value)
                    (cc body)))
    (($ app/k _ ($ lambda/k ($ cps _ kont name attr) args body)
        es)
     (cond
      ((null? args)
       (cc (make-seq/k (list kont name attr) (append es (list body)))))
      ((and (= 1 (length args)) (= 1 (length es))
            (collection/k? (car es))
            (not (single-direct-ref? body (car args))))
       ;; Never duplicate a mutable heap allocation (`collection/k') across
       ;; multiple uses or into a nested closure: bind it once.
       (if (not (and (in-function?) (not (toplevel? (current-env)))))
           (let ((tmpvar (new-id "#global-tmp-")))
             (top-level-set! (id-name tmpvar) (new-constant/k (gen-constant #f)))
             (make-seq/k
              (list kont name attr)
              (list (new-assign/k tmpvar (cc (car es)))
                    (cc (cfs body args (list tmpvar))))))
           (let ((tmpvar (new-id "#local-tmp-"))
                 (v (cc (car es))))
             (env-local-push! (current-env) tmpvar)
             (set-object-property! v 'keep-value #t)
             (make-seq/k
              (list kont name (acons 'keep-locals 1 attr))
              (list v (cc (cfs body args (list tmpvar))))))))
      ((or (is-effect-var? (id-name (car args)))
           ;; ((lambda (x) body) e) with e a computation: evaluate e once
           ;; into the local x.  Substituting e for x would evaluate it at
           ;; every use and can put an expression in operator position,
           ;; e.g. (let ((same? (car o))) (same? a b)).
           (and (= 1 (length args)) (= 1 (length es))
                (or (app/k? (car es)) (bind-special-form/k? (car es)))))
       (let* ((new? (toplevel? (current-env)))
              (env (if new?
                       (new-env (id-name name) '() (fix-fv (free-vars body)))
                       (current-env))))
         (when new?
           (extend-env! (current-env) env))
         (env-local-push! env (car args))
         (parameterize ((current-env env))
           ;; 'env marks a scope of its own (a new frame); inside a function
           ;; the same environment and frame continue
           (cc (make-seq/k (list kont name (acons 'keep-locals (length es)
                                                   (if new?
                                                       (acons 'env env attr)
                                                       attr)))
                           (append es (list body)))))))
      (else (cc (cfs body args es)))))
    (($ app/k _ ($ lambda/k _ args ($ seq/k ($ cps _ kont name attr) exprs))
        es)
     (cond
      ((is-effect-var? (id-name (car args)))
       (let ((env (new-env (id-name name) '() (fix-fv (free-vars expr)))))
         (env-local-push! env (car args))
         (parameterize ((current-env env))
           (make-seq/k
            (list kont name (acons 'keep-locals 1 attr))
            ;; TODO: Seperate args and locals, and when we push locals,
            ;;       we have to fix the vm->sp.
            `(,(let ((l (new-local (car args) (cc (car es)))))
                 (set-object-property! l 'keep-value #t)
                 l)
              ,@(map cc exprs))))))
      (else
       (cc (cfs (lambda/k-body (app/k-func expr)) args es)))))
    (($ app/k ($ cps _ kont name attr) f args)
     (let* ((new-attr (if (kont-eq? kont f)
                          (assoc-set! attr 'keep-result? #t)
                          attr))
            (is-rec? (check-recursive (id-name f))))
       ;; (pk "-------------------start---------------------")
       ;; (pk "=============== current-def" (current-def))
       ;; (pretty-print (cps->expr expr))
       ;; (pk "-------------------end-----------------------")
       ;; (pk "is-rec?" is-rec?)
       ;; (pk "after-name" (after-rename (current-def)))
       ;; (pk "f" (id-name f))
       ;; (read)
       (when is-rec?
         ;; If these conditions are met, then it's a recursive named-let call:
         ;; 1. The var is inside a closure
         ;; 2. The var is equal to the current-def
         ;; 3. The var was renamed as a local-tmp-var
         ;; NOTE: We have to record it here, since it should be kept as free-var in
         ;;       closure-capture-fv.
         ;;(pk "check!!!!!!!!!!!!") (read)
         (named-let-register! (id-name f)))
       (make-app/k (list kont name new-attr)
                   (cc f)
                   (map (lambda (e) (cc e (if (and (primitive? f)
                                                   (lambda/k? e))
                                              'closure-in-pcall
                                              'closure)))
                        args))))
    (($ assign/k _ v e)
     (assign/k-var-set! expr (cc v))
     (assign/k-expr-set! expr (cc e))
     expr)
    (else expr)))

(define (var-conversion expr)
  (match expr
    ((? id? id)
     (let* ((env (current-env))
            (current-kont-label (cps->name-string (current-kont)))
            ;; FIXME: deal with it when current-kont is 'global
            (name (id-name id)))
       (cond
        ((top-level-ref name) (new-gvar id)) ; check if it's global
        ((not (toplevel? env)) ; check if it's local var
         (cond
          ((bindings-index env id)
           => (lambda (offset)
                (new-lvar id offset)))
          ((and (not (string=? current-kont-label "global"))
                ;; check if it's free var
                (is-free-var? env id)
                (frees-index env id))
           values => (lambda (scope index)
                       (new-fvar id (env->name-string scope) index)))
          (else
           (throw 'laco-error var-conversion
                       "Undefined local variable `~a'!" name))))
        (else (throw 'laco-error var-conversion
                     "Undefined global variable `~a' in `~a'!"
                     name current-kont-label)))))
    (($ closure/k _ env body)
     (parameterize ((current-env (env-ref (cps->name expr)))
                    (current-kont (cps-kont expr)))
       ;; (pk "current-name" (id-name (cps-name expr))) (read)
       ;; (pk "current-kont" (id-name (current-kont))) (read)
       (closure/k-body-set! expr (var-conversion body)))
     expr)
    (($ app/k _ f args)
     (app/k-func-set! expr (var-conversion f))
     (app/k-args-set! expr (map var-conversion args))
     expr)
    ((? bind-special-form/k?)
     (let ((env (env-ref (id-name (bind-special-form/k-var expr)))))
       (parameterize ((current-env env))
         (bind-special-form/k-value-set!
          expr (var-conversion (bind-special-form/k-value expr)))
         (bind-special-form/k-body-set!
          expr (var-conversion (bind-special-form/k-body expr))))
       expr))
    (($ seq/k ($ cps _ _ _ attr) exprs)
     (cond
      ((assoc-ref attr 'env)
       => (lambda (env)
            (parameterize ((current-env env))
              (scoped-label! (cps->name-string expr))
              (seq/k-exprs-set! expr (map var-conversion exprs)))))
      (else (seq/k-exprs-set! expr (map var-conversion exprs))))
     expr)
    (($ branch/k _ cnd b1 b2)
     (branch/k-cnd-set! expr (var-conversion cnd))
     (branch/k-tbranch-set! expr (var-conversion b1))
     (branch/k-fbranch-set! expr (var-conversion b2))
     expr)
    (($ lambda/k _ _ body)
     (parameterize ((current-env (env-ref (cps->name expr)))
                    (current-kont (cps-kont expr)))
       ;; (pk "111current-name" (id-name (cps-name expr))) (read)
       ;; (pk "111current-kont" (id-name (current-kont))) (read)
       (lambda/k-body-set! expr (var-conversion body)))
     expr)
    (($ collection/k _ _ _ _ value)
     (collection/k-value-set! expr (map var-conversion value))
     expr)
    (($ assign/k _ v e)
     (assign/k-var-set! expr (var-conversion v))
     (assign/k-expr-set! expr (var-conversion e))
     expr)
    (else expr)))

(define-pass closure-conversion expr
  (let ((c (cc expr)))
    (when (and (getenv "LACO_PASS_DUMP")
               (equal? (getenv "LACO_PASS_DUMP") (format #f "~a" (current-def))))
      (format (current-error-port) "~%==== cc (before var-conversion)~%")
      ((@ (ice-9 pretty-print) pretty-print) (cps->expr c) (current-error-port)))
    (var-conversion c)))
