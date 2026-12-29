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

(define-module (laco pass func-inline)
  #:use-module (laco utils)
  #:use-module (laco cps)
  #:use-module (laco pass)
  #:use-module (laco types)
  #:use-module (laco env)
  #:use-module (laco module)
  #:use-module (laco primitives)
  #:use-module (laco pass normalize)
  #:use-module (srfi srfi-1)
  #:use-module (ice-9 match)
  #:export (inline-program!
            prune-unreachable-globals!))

;; ---------------------------------------------------------------------------
;; Local single-use & branch-lambda inlining pass (original per-function pass)
;; ---------------------------------------------------------------------------

(define (make-ref-table expr)
  (let ((vl (all-ref-vars expr))
        (ht (make-hash-table)))
    (for-each (lambda (v)
                (hash-set! ht v (1+ (hash-ref ht v 0))))
              vl)
    ht))

(define (is-inlineable? attr body)
  (or (assoc-ref attr 'branch)))

(define (duplicates-large-cont? fbody jcont)
  (and (lambda/k? fbody)
       (pair? (lambda/k-args fbody))
       (> (cps-size jcont) 16)
       (> (count-id-refs (lambda/k-body fbody) (car (lambda/k-args fbody))) 1)))

(define* (func-inline expr #:optional (refs (make-ref-table expr)))
  (define (inlineable-local-func? f) (= 2 (hash-ref refs f 0)))
  (match expr
    (($ letfun/k ($ bind-special-form/k _ fname ($ lambda/k ($ cps _ _ _ attr) () body) _))
     (=> failed!)
     (if (and (is-inlineable? attr body) (cps? body))
         body
         (failed!)))
    (($ lambda/k ($ cps _ _ _ attr) _ body)
     (=> failed!)
     (if (and (is-inlineable? attr body) (cps? body))
         (func-inline body refs)
         (failed!)))
    (($ letcont/k ($ bind-special-form/k _ jname jcont
                     ($ letfun/k ($ bind-special-form/k _ fname fbody body))))
     (=> fail!)
     (cond
      ((and (inlineable-local-func? fname)
            (not (duplicates-large-cont? fbody jcont)))
       (beta-reduction/preserving
        (cfs body
             (list jname fname)
             (list (func-inline jcont refs) (func-inline fbody refs)))))
      (else (fail!))))
    (($ app/k _ ($ lambda/k _ v body) e)
     (cond
      ((and (id? e) (top-level-ref e))
       => (lambda (func-body)
            (lambda/k-body-set! (app/k-func expr) (func-inline body refs))
            (app/k-args-set! expr (func-inline func-body refs))
            (beta-reduction/preserving expr)))
      (else
       (lambda/k-body-set! (app/k-func expr) (func-inline body refs))
       expr)))
    (($ app/k _ f args)
     (app/k-func-set! expr (func-inline f refs))
     (app/k-args-set! expr (map (lambda (a) (func-inline a refs)) args))
     expr)
    ((? bind-special-form/k?)
     (bind-special-form/k-value-set!
      expr
      (func-inline (bind-special-form/k-value expr) refs))
     (bind-special-form/k-body-set!
      expr
      (func-inline (bind-special-form/k-body expr) refs))
     expr)
    (($ lambda/k _ args body)
     (lambda/k-body-set! expr (func-inline body refs))
     expr)
    (($ assign/k _ v e)
     (assign/k-expr-set! expr (func-inline e refs))
     expr)
    (else expr)))

(define-pass function-inline expr (func-inline expr))

;; ---------------------------------------------------------------------------
;; Whole-program tier-aware multi-site direct-call inliner
;; ---------------------------------------------------------------------------
;;
;; Policy by target tier (`(target-tier)`):
;;   - `full'   (MCU / IoT, size-first): inline only tiny non-recursive
;;              procedures (<= 10 CPS nodes, 0 recursion unrolling) so code
;;              size stays tight or shrinks once dead wrappers are pruned.
;;   - `kernel' (performance-first): higher node budget (<= 30 CPS nodes) and
;;              up to 2 levels of unrolling for linear direct self-recursion
;;              (exactly 1 self-call site; multi-branch recursion is never
;;              unrolled).
;;
;; Safety invariants (also valid for side-effecting helpers such as record
;; mutators `vector-set!' and `learn-*-update!' wrappers):
;;   1. Callee must be a fixed-arity user function whose global name is never
;;      reassigned via `assign/k`, containing no nested user-function closures
;;      and no non-local control primitives (`raise`, `with-exception-handler`,
;;      `call/cc`, `%guard`, `dynamic-wind`, `apply`, `values`,
;;      `call-with-values`).
;;   2. Every inlined copy is freshly alpha-renamed via `clone-fresh`.
;;   3. Snapshot safety: an actual argument is substituted directly via `cfs`
;;      only when it is an immutable atomic value (constant or id not mutated
;;      anywhere via `assign/k`) AND the corresponding formal is not mutated
;;      via `assign/k` in the callee; otherwise it is bound through a
;;      `letcont/k` snapshot (marked with `effect-var-register!` when mutable
;;      so downstream passes preserve the snapshot).
;;   4. Join-point preservation: when the call site passes an inline `lambda/k`
;;      continuation, it is bound in a `letcont/k` join point so multi-exit
;;      callees never duplicate the caller's continuation (single-exit callees
;;      are immediately beta-reduced by the following cleanup round).

(define *unsafe-inline-prims*
  '(raise raise-continuable with-exception-handler call/cc
    call-with-current-continuation %guard dynamic-wind
    apply %apply values call-with-values))

(define (user-function-lambda? lam)
  (and (lambda/k? lam)
       (let ((fargs (lambda/k-args lam)))
         (and (pair? fargs)
              (kont-eq? (car fargs) (cps-kont lam))))))

(define (cps-size expr)
  (match expr
    (($ lambda/k _ _ body) (+ 1 (cps-size body)))
    (($ app/k _ f args) (+ 1 (cps-size f) (fold + 0 (map cps-size args))))
    (($ seq/k _ es) (+ 1 (fold + 0 (map cps-size es))))
    (($ branch/k _ c b1 b2) (+ 1 (cps-size c) (cps-size b1) (cps-size b2)))
    ((? bind-special-form/k?)
     (+ 1 (cps-size (bind-special-form/k-value expr))
          (cps-size (bind-special-form/k-body expr))))
    (($ assign/k _ _ rhs) (+ 1 (cps-size rhs)))
    (($ collection/k _ _ _ _ vals) (+ 1 (fold + 0 (map cps-size vals))))
    (else 0)))

(define (collect-mutated-into! expr ht)
  (match expr
    (($ assign/k _ v rhs)
     (when (id? v)
       (hash-set! ht (id-name v) #t))
     (collect-mutated-into! rhs ht))
    (($ lambda/k _ _ body) (collect-mutated-into! body ht))
    (($ app/k _ f args)
     (collect-mutated-into! f ht)
     (for-each (lambda (a) (collect-mutated-into! a ht)) args))
    (($ seq/k _ es)
     (for-each (lambda (e) (collect-mutated-into! e ht)) es))
    (($ branch/k _ c b1 b2)
     (collect-mutated-into! c ht)
     (collect-mutated-into! b1 ht)
     (collect-mutated-into! b2 ht))
    ((? bind-special-form/k?)
     (collect-mutated-into! (bind-special-form/k-value expr) ht)
     (collect-mutated-into! (bind-special-form/k-body expr) ht))
    (($ collection/k _ _ _ _ vals)
     (for-each (lambda (v) (collect-mutated-into! v ht)) vals))
    (else #f)))

(define (collect-program-mutated main-expr)
  (let ((ht (make-hash-table)))
    (top-level-for-each (lambda (_ e) (collect-mutated-into! e ht)))
    (collect-mutated-into! main-expr ht)
    ht))

;; Analyze a candidate top-level procedure `sym -> lam`.
;; Returns `(size . self-calls)` if eligible for inlining under `max-size` and
;; `allow-linear-unroll?`, or #f otherwise.
(define (analyze-callee sym lam mutated-ht max-size allow-linear-unroll?)
  (and (user-function-lambda? lam)
       (not (hash-ref mutated-ht sym))
       (not (assoc-ref (cps-attr lam) 'rest))
       (let ((size (cps-size (lambda/k-body lam))))
         (and (<= size max-size)
              (let ((ok? #t)
                    (self-calls 0))
                (define (scan e)
                  (when ok?
                    (match e
                      ((? user-function-lambda?)
                       ;; Nested user closure inside callee: skip.
                       (set! ok? #f))
                      (($ primitive _ pname _ _ _)
                       (when (memq pname *unsafe-inline-prims*)
                         (set! ok? #f)))
                      (($ app/k _ f args)
                       (when (and (id? f) (memq (id-name f) *unsafe-inline-prims*))
                         (set! ok? #f))
                       (when (and (id? f) (eq? (id-name f) sym))
                         (set! self-calls (+ self-calls 1)))
                       (scan f)
                       (for-each scan args))
                      (($ id _ nm _)
                       (when (memq nm *unsafe-inline-prims*)
                         (set! ok? #f)))
                      (($ lambda/k _ _ body) (scan body))
                      (($ seq/k _ es) (for-each scan es))
                      (($ branch/k _ c b1 b2) (scan c) (scan b1) (scan b2))
                      ((? bind-special-form/k?)
                       (scan (bind-special-form/k-value e))
                       (scan (bind-special-form/k-body e)))
                      (($ assign/k _ _ rhs) (scan rhs))
                      (($ collection/k _ _ _ _ vals) (for-each scan vals))
                      (else #f))))
                (scan (lambda/k-body lam))
                (and ok?
                     (or (= self-calls 0)
                         (and allow-linear-unroll? (= self-calls 1)))
                     (cons size self-calls)))))))

;; Count occurrences of `target-id` inside `expr`.
(define (count-id-refs expr target-id)
  (count (lambda (v) (and (id? v) (id-eq? v target-id)))
         (all-ref-vars expr)))

;; True when `body` is a single direct leaf application `(k (prim ...))` or
;; `(k val)` with no branches, sequences, assignments, or nested bindings, so
;; substituting a single-use non-atomic actual preserves exact evaluation order.
(define (single-leaf-body? body)
  (app/k? body))

;; Expand one call `(app/k f (call-k a1 ... an))` to `lam` safely.
;; Returns the expanded CPS node, or #f if inlining at this call site would
;; violate snapshot safety, duplicate non-atomic actuals, or duplicate a large
;; inline continuation.
(define (expand-inline-call lam call-k actuals program-mutated)
  (let* ((lam* (clone-fresh lam))
         (fargs (lambda/k-args lam*))
         (fk* (car fargs))
         (params* (cdr fargs))
         (body* (lambda/k-body lam*))
         (k-uses (count-id-refs body* fk*)))
    (cond
     ;; Never inline a non-CPS body or duplicate a large inline continuation.
     ((or (not (cps? body*))
          (and (lambda/k? call-k) (> k-uses 1) (> (cps-size call-k) 16)))
      #f)
     (else
      (let* ((callee-mutated (let ((ht (make-hash-table)))
                               (collect-mutated-into! body* ht)
                               ht))
             (leaf? (single-leaf-body? body*))
             (safe?
              (every
               (lambda (p a)
                 (let ((p-mut? (hash-ref callee-mutated (id-name p)))
                       (a-mut? (and (id? a) (hash-ref program-mutated (id-name a)))))
                   (and (not p-mut?)
                        (cond
                         ((constant/k? a) #t)
                         ((id? a) (not a-mut?))
                         ;; Non-atomic expression (e.g. `(car xs)`): allow
                         ;; direct substitution only in a single-leaf body
                         ;; where `p` is evaluated exactly once.
                         (else (and leaf? (= (count-id-refs body* p) 1)))))))
               params* actuals)))
        (and safe?
             (let ((out (cfs body* (cons fk* params*) (cons call-k actuals))))
               (and (cps? out) out))))))))

(define (contains-branch? expr)
  (match expr
    (($ branch/k _ _ _ _) #t)
    (($ lambda/k _ _ body) (contains-branch? body))
    ((? bind-special-form/k?)
     (or (contains-branch? (bind-special-form/k-value expr))
         (contains-branch? (bind-special-form/k-body expr))))
    (($ seq/k _ es) (any contains-branch? es))
    (($ app/k _ f args) (or (contains-branch? f) (any contains-branch? args)))
    (($ assign/k _ _ e) (contains-branch? e))
    (($ collection/k _ _ _ _ vals) (any contains-branch? vals))
    (_ #f)))

(define (inline-program! main-expr)
  (let* ((kernel? (eq? (target-tier) 'kernel))
         (max-size (if kernel? 30 10))
         (unroll-limit (if kernel? 2 0))
         (max-inlines (if kernel? 40 12))
         (program-mutated (collect-program-mutated main-expr))
         ;; Snapshot original top-level bodies so inlining is order-independent.
         (orig-bodies (make-hash-table))
         (callee-info (make-hash-table))
         (globals '()))
    (top-level-for-each
     (lambda (sym e)
       (set! globals (cons sym globals))
       (hash-set! orig-bodies sym e)))
    (set! globals (sort globals (lambda (a b)
                                  (string<? (symbol->string a)
                                            (symbol->string b)))))
    (for-each
     (lambda (sym)
       (let* ((e (hash-ref orig-bodies sym))
              (info (analyze-callee sym e program-mutated max-size
                                    (> unroll-limit 0))))
         (when info
           (hash-set! callee-info sym info))))
     globals)

    (define (inline-in-expr expr self-sym)
      (let ((budget max-inlines))
        (define (walk e active cur-kont tail?)
          (match e
            (($ app/k _ f args)
             (let* ((new-f (walk f active #f #f))
                    (new-args (map (lambda (a) (walk a active #f #f)) args)))
               (app/k-func-set! e new-f)
               (app/k-args-set! e new-args)
               (let* ((sym (and (id? new-f) (id-name new-f)))
                      (info (and sym (hash-ref callee-info sym)))
                      (lam (and info (hash-ref orig-bodies sym)))
                      (self-calls (and info (cdr info)))
                      (active-cell (and sym (assq sym active)))
                      (can-inline?
                       (and lam
                            (> budget 0)
                            (pair? new-args)
                            (= (length new-args) (length (lambda/k-args lam)))
                            ;; Only inline a branching callee at a true tail-call
                            ;; site of a user procedure (passing its own continuation
                            ;; `cur-kont'), because LIR's `tail-return' only wraps
                            ;; tail-position branches; non-tail branches whose arms
                            ;; allocate differing local counts mismatch at `fjump-end'.
                            (or (not (contains-branch? (lambda/k-body lam)))
                                (and self-sym
                                     cur-kont
                                     tail?
                                     (id? (car new-args))
                                     (kont-eq? (car new-args) cur-kont)))
                            (cond
                             ;; Never expand mutual-recursion cycle on non-self fn
                             ((and active-cell (= self-calls 0)) #f)
                             ;; Linear self-recursion: respect remaining unroll depth
                             ((and active-cell (= self-calls 1))
                              (> (cdr active-cell) 0))
                             ;; Fresh entry into linear self-recursive fn
                             ((= self-calls 1) (> unroll-limit 0))
                             ;; Non-recursive eligible callee
                             (else #t)))))
                 (if (not can-inline?)
                     e
                     (let* ((next-active
                             (cond
                              ((and active-cell (= self-calls 1))
                               (acons sym (- (cdr active-cell) 1)
                                      (alist-delete sym active eq?)))
                              ((= self-calls 1)
                               (acons sym (- unroll-limit 1) active))
                              (else
                               (acons sym 0 active))))
                            (expanded (expand-inline-call
                                       lam (car new-args) (cdr new-args)
                                       program-mutated)))
                       (if (not expanded)
                           e
                           (begin
                             (set! budget (- budget 1))
                             (walk expanded next-active cur-kont tail?))))))))
            (($ lambda/k _ args body)
             (if (user-function-lambda? e)
                 (lambda/k-body-set! e (walk body active (car args) #t))
                 (lambda/k-body-set! e (walk body active #f #f)))
             e)
            (($ seq/k _ es)
             (let loop ((xs es) (acc '()))
               (cond
                ((null? xs)
                 (seq/k-exprs-set! e (reverse acc)))
                ((null? (cdr xs))
                 (seq/k-exprs-set!
                  e (reverse (cons (walk (car xs) active cur-kont tail?) acc))))
                (else
                 (loop (cdr xs)
                       (cons (walk (car xs) active cur-kont #f) acc)))))
             e)
            (($ branch/k _ c b1 b2)
             (branch/k-cnd-set! e (walk c active cur-kont #f))
             (branch/k-tbranch-set! e (walk b1 active cur-kont tail?))
             (branch/k-fbranch-set! e (walk b2 active cur-kont tail?))
             e)
            ((? bind-special-form/k?)
             (bind-special-form/k-value-set!
              e (walk (bind-special-form/k-value e) active cur-kont #f))
             (bind-special-form/k-body-set!
              e (walk (bind-special-form/k-body e) active cur-kont tail?))
             e)
            (($ assign/k _ _ rhs)
             (assign/k-expr-set! e (walk rhs active cur-kont #f))
             e)
            (($ collection/k _ _ _ _ vals)
             (collection/k-value-set!
              e (map (lambda (x) (walk x active cur-kont #f)) vals))
             e)
            (else e)))
        ;; Inside a linear self-recursive function itself, allow at most 1
        ;; self-unroll step on kernel tier (2x loop unrolling); 0 on full tier.
        (let* ((self-info (and self-sym (hash-ref callee-info self-sym)))
               (init-active
                (cond
                 ((not self-sym) '())
                 ((and self-info (= (cdr self-info) 1) (> unroll-limit 0))
                  (list (cons self-sym 1)))
                 (else
                  (list (cons self-sym 0))))))
          (walk expr init-active #f #f))))

    ;; Inline inside top-level procedures (never into non-lambda global
    ;; initializers, which must stay valid for the global table / init hook)
    ;; and inside the main expression.
    (for-each
     (lambda (sym)
       (let ((e (top-level-ref sym)))
         (when (and e (lambda/k? e))
           (top-level-set! sym (inline-in-expr e sym)))))
     globals)
    (inline-in-expr main-expr #f)))

;; ---------------------------------------------------------------------------
;; Whole-program dead-procedure elimination (BFS reachability from main +
;; non-lambda global initializers)
;; ---------------------------------------------------------------------------
(define (prune-unreachable-globals! main-expr)
  (let ((reachable (make-hash-table))
        (queue '()))
    (define (mark-refs! expr)
      (for-each
       (lambda (v)
         (when (id? v)
           (let ((nm (id-name v)))
             (when (and (top-level-ref nm) (not (hash-ref reachable nm)))
               (hash-set! reachable nm #t)
               (set! queue (cons nm queue))))))
       (all-ref-vars expr)))
    ;; Main body and every non-lambda global (data, define-learn, side-effect
    ;; initializers) are roots.
    (mark-refs! main-expr)
    (top-level-for-each
     (lambda (sym e)
       (unless (lambda/k? e)
         (hash-set! reachable sym #t)
         (set! queue (cons sym queue)))))
    (let lp ()
      (unless (null? queue)
        (let ((sym (car queue)))
          (set! queue (cdr queue))
          (let ((e (top-level-ref sym)))
            (when e
              (mark-refs! e)))
          (lp))))
    ;; Delete unreachable pure procedure definitions.
    (let ((dead '()))
      (top-level-for-each
       (lambda (sym e)
         (when (and (lambda/k? e) (not (hash-ref reachable sym)))
           (set! dead (cons sym dead)))))
      (for-each
       (lambda (sym)
         (let ((e (top-level-ref sym)))
           (when e
             (remove-fvs! (map id-name (free-vars e #t)))
             (top-level-delete! sym))))
       dead))))
