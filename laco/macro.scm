;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2022-2026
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

(define-module (laco macro)
  #:use-module (laco utils)
  #:use-module (laco types)
  #:use-module (laco ast)
  #:use-module (laco env)
  #:use-module (laco records)
  #:use-module (laco primitives)
  #:use-module (laco reserved)
  #:use-module (ice-9 match)
  #:use-module (ice-9 control)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-2) ; for and-let*
  #:use-module (srfi srfi-11) ; for let-values
  #:export (macro-register!
            search-macro-def
            parse-macro-spec
            current-macro-context
            current-literal-match?
            current-expand-in-library?
            current-core-keyword?))

;;
;; R7RS-small (section 4.3) syntax-rules implementation.
;;
;; Pattern matching uses a per-rule immutable association list, supporting
;; `_`, literal identifiers (matched via `current-literal-match?`, which
;; `(laco library)` binds to lexical binding-identity comparison), custom
;; ellipsis identifiers, ellipsis-in-literals, ellipsis escaping
;; `(<ellipsis> <template>)`, constant datums (`equal?`), vectors, proper and
;; improper (dotted) lists at both top level and nested positions, static
;; pattern-variable ellipsis depth tracking, and consecutive/nested ellipses
;; in templates.
;;
;; Hygiene:
;; - Template-introduced bindings (`lambda`, `lambda*`, `let`, named `let`,
;;   `let*`, `letrec`, `letrec*`, `do`, `define`, `define*`, `define-syntax`,
;;   `let-syntax`, `letrec-syntax`) are renamed to per-expansion fresh
;;   symbols.  Call-site syntax substituted for pattern variables is wrapped
;;   temporarily in `(%%laco-template-value val)` so it stays opaque during
;;   renaming and is stripped immediately afterwards.
;; - Free identifiers in a template are wrapped in `(%%toplevel-ref sym)`.
;;   In R7RS library mode `(laco library)` resolves them against the macro's
;;   definition-site environment and locals into unique aliases; in legacy
;;   mode the parser/CPS stage resolves them against the top level.
;;

;; Built-in R7RS derived-expression macros for legacy (non-library) mode.
;; User `define-syntax` writes into `*macro-definition*` so built-ins are
;; never mutated and can be shadowed cleanly.
(define *standard-macros* (make-hash-table))

;; Global macro table for legacy mode.  Local macros (let-syntax/letrec-syntax)
;; are visible through `current-local-macros`.
(define *macro-definition* (make-hash-table))

(define (macro-register! name mexpr)
  (hash-set! *macro-definition* name mexpr))

(define (standard-macro-register! name mexpr)
  (hash-set! *standard-macros* name mexpr))

(define (search-toplevel-macro-def name)
  (or (hash-ref *macro-definition* name)
      (hash-ref *standard-macros* name)))

(define (search-macro-def name)
  (or (let ((locals (current-local-macros)))
        (and locals
             (let ((cell (assq name locals)))
               (and cell (cdr cell)))))
      (search-toplevel-macro-def name)))

(define current-ellipsis (make-parameter '...))

;; The `literals` list of the rule currently being matched.
(define current-literals (make-parameter '()))

;; Predicate `(pat-sym expr) -> boolean` used to match literal identifiers.
;; Defaults to `eq?` in legacy mode; `(laco library)` overrides this with
;; lexical binding-identity comparison (R7RS 4.3.2).
(define current-literal-match? (make-parameter eq?))

;; Set to #t by `(laco library)` while invoking a syntax transformer.
;; When #t:
;; - `hygienic-wrap-symbol` wraps all free template identifiers (including
;;   core keywords) in `(%%toplevel-ref sym)` so `(laco library)`'s
;;   `aliasize` binds them to the macro's definition site even if shadowed
;;   at the call site;
;; - `try-rule` returns the single-step expansion directly instead of
;;   calling legacy `macro-expand` (which would consult `*macro-definition*`).
(define current-expand-in-library? (make-parameter #f))

;; Predicate `(sym kw) -> boolean` recognizing core syntax forms even when
;; they arrive as hygienic aliases (`@@N`) from an outer macro-defining macro.
(define current-core-keyword?
  (make-parameter (lambda (s kw) (eq? s kw))))

(define (core-kw? s kw)
  (and (symbol? s) ((current-core-keyword?) s kw)))

;; Public parameter kept for parser/env diagnostics.
(define current-macro-context (make-parameter #f))

;; Private: alist of (name . transformer) for legacy let-syntax/letrec-syntax.
(define current-local-macros (make-parameter #f))

(define (ellipsis? x)
  (and (symbol? x)
       (eq? x (current-ellipsis))
       (not (memq x (current-literals)))))

(define (wildcard? x)
  (and (eq? x '_)
       (not (memq x (current-literals)))))

(define (alist-cell-ref alist key)
  (let ((cell (assq key alist)))
    (and cell (cdr cell))))

(define (binding-exists? var bindings)
  (assq var bindings))

(define (binding-value var bindings)
  (let ((cell (assq var bindings)))
    (and cell (cdr cell))))

(define (append-tail lst tail)
  (if (null? lst)
      tail
      (cons (car lst) (append-tail (cdr lst) tail))))

(define (collect-pattern-depth pat)
  (define (record! sym depth table)
    (let ((old (assq sym table)))
      (if old
          (if (eqv? (cdr old) depth)
              table
              (error "syntax-rules: inconsistent ellipsis depth for" sym))
          (acons sym depth table))))
  (define (walk p depth table)
    (cond
     ((symbol? p)
      (if (or (wildcard? p) (memq p (current-literals)) (ellipsis? p))
          table
          (record! p depth table)))
     ((vector? p)
      ;; Convert to list so ellipses inside vector patterns `#(x ...)` are
      ;; tracked with the exact same depth logic as list patterns.
      (walk (vector->list p) depth table))
     ((pair? p) ; proper or improper; the loop handles a dotted tail
      (let lp ((ps p) (pending #f) (tbl table))
        (cond
         ((null? ps)
          (if pending (walk pending depth tbl) tbl))
         ((not (pair? ps))
          (if pending
              (walk pending depth (walk ps depth tbl))
              (walk ps depth tbl)))
         (else
          (let ((e (car ps)))
            (cond
             ((ellipsis? e)
              (if pending
                  (lp (cdr ps) #f (walk pending (+ depth 1) tbl))
                  (error "syntax-rules: ellipsis must follow a pattern")))
             (else
              (let ((tbl2 (if pending (walk pending depth tbl) tbl)))
                (lp (cdr ps) e tbl2)))))))))
     (else table)))
  (walk pat 0 '()))

(define (validate-depth-table! bindings depth-table)
  (for-each
   (lambda (binding)
     (let* ((var (car binding))
            (value (cdr binding))
            (depth-cell (assq var depth-table)))
       (when depth-cell
         (let ((depth (cdr depth-cell)))
           (when (> depth 0)
             (let check ((v value) (d depth))
               (cond
                ((zero? d) #t)
                ((not (list? v))
                 (error "syntax-rules: ellipsis depth mismatch for" var value))
                (else
                 (for-each (lambda (e) (check e (- d 1))) v)))))))))
   bindings))

;; ---------------------------------------------------------------------------
;; Pattern & template sequence compilation
;; ---------------------------------------------------------------------------
;;
;; Pattern sequences compile to entries:
;;   (normal . pattern)
;;   (repeat . pattern)
;;
;; Template sequences compile to entries:
;;   (normal . expr)
;;   (repeat count . expr)   ; count >= 1 (supports consecutive `x ... ...`)
(define (compile-pattern-seq pats)
  (let loop ((ps pats)
             (acc '()))
    (cond
     ((null? ps) (reverse acc))
     ((not (pair? ps))
      (error "compile-pattern-seq: improper pattern"))
     (else
      (let ((p (car ps)))
        (cond
         ((ellipsis? p)
          (if (and (pair? acc) (eq? (caar acc) 'normal))
              (let ((prev (cdar acc)))
                (loop (cdr ps)
                      (cons (cons 'repeat prev) (cdr acc))))
              (error "syntax-rules: ellipsis must follow a pattern")))
         (else
          (loop (cdr ps)
                (cons (cons 'normal p) acc)))))))))

(define (compile-template-seq tmpls escape?)
  (if escape?
      (map (lambda (t) (cons 'normal t)) tmpls)
      (let loop ((ts tmpls)
                 (acc '()))
        (cond
         ((null? ts) (reverse acc))
         ((not (pair? ts))
          (error "compile-template-seq: improper template"))
         (else
          (let ((t (car ts)))
            (cond
             ((ellipsis? t)
              (cond
               ((and (pair? acc) (eq? (caar acc) 'normal))
                (let ((prev (cdar acc)))
                  (loop (cdr ts)
                        (cons (cons* 'repeat 1 prev) (cdr acc)))))
               ((and (pair? acc) (eq? (caar acc) 'repeat))
                (let ((cnt (cadar acc))
                      (prev (cddar acc)))
                  (loop (cdr ts)
                        (cons (cons* 'repeat (+ cnt 1) prev) (cdr acc)))))
               (else
                (error "syntax-rules: ellipsis must follow a template"))))
             (else
              (loop (cdr ts)
                    (cons (cons 'normal t) acc))))))))))

;; ---------------------------------------------------------------------------
;; Pattern matching
;; ---------------------------------------------------------------------------
(define (match-one-pattern pat expr)
  (cond
   ((and (symbol? pat) (memq pat (current-literals)))
    ;; A literal identifier from the rule's `literals` list must match via
    ;; `current-literal-match?` (checked BEFORE `_` and `<ellipsis>` per
    ;; R7RS 4.3.2), and does not bind.
    (and ((current-literal-match?) pat expr) '()))
   ((wildcard? pat) '())
   ((symbol? pat) `((,pat . ,expr)))
   ((vector? pat)
    (and (vector? expr)
         (match-one-pattern (vector->list pat) (vector->list expr))))
   ((list? pat)
    (let ((elems (compile-pattern-seq pat)))
      (match-seq elems expr '())))
   ((pair? pat)
    ;; Improper pattern (p ... . tail), possibly with an ellipsis: the
    ;; elements of the input's pair chain are matched against the proper
    ;; part, its final cdr against tail (R7RS 4.3.2).
    (let split ((p pat) (heads '()))
      (if (pair? p)
          (split (cdr p) (cons (car p) heads))
          (let ((ps (reverse heads)) (tail p))
            (let walk ((e expr) (elems '()))
              (if (pair? e)
                  (walk (cdr e) (cons (car e) elems))
                  (let* ((elems (reverse elems))
                         (seq (compile-pattern-seq ps))
                         (nfixed (count (lambda (x) (eq? (car x) 'normal)) seq))
                         (has-repeat? (any (lambda (x) (eq? (car x) 'repeat)) seq)))
                    (if has-repeat?
                        (let ((m (match-seq seq elems '()))
                              (t (match-one-pattern tail e)))
                          (and m t (merge-bindings m t)))
                        (and (>= (length elems) nfixed)
                             (let ((m (match-seq seq (list-head elems nfixed) '()))
                                   (t (match-one-pattern
                                       tail
                                       (let drop ((x expr) (n nfixed))
                                         (if (= n 0) x (drop (cdr x) (- n 1)))))))
                               (and m t (merge-bindings m t))))))))))))
   (else
    ;; Constant datum pattern (boolean, number, char, string, bytevector,
    ;; keyword): matches iff equal? (R7RS 4.3.2).
    (and (equal? pat expr) '()))))

(define (merge-bindings b1 b2)
  (let loop ((b b1))
    (if (null? b)
        b2
        (let* ((cell (car b))
               (old (assq (car cell) b2)))
          (cond
           ((not old) (cons cell (loop (cdr b))))
           ((equal? (cdr old) (cdr cell)) (loop (cdr b)))
           (else #f))))))

(define (pattern-vars pat)
  (cond
   ((or (wildcard? pat) (ellipsis? pat)) '())
   ((symbol? pat) (if (memq pat (current-literals)) '() (list pat)))
   ((pair? pat) (append (pattern-vars (car pat)) (pattern-vars (cdr pat))))
   ((vector? pat) (pattern-vars (vector->list pat)))
   (else '())))

(define (match-seq elems exprs env)
  (cond
   ((null? elems)
    (and (null? exprs) env))
   ((and (not (pair? exprs)) (not (eq? (car (car elems)) 'repeat))) #f)
   ((not (or (pair? exprs) (null? exprs))) #f)
   (else
    (let* ((e (car elems))
           (kind (car e))
           (pat (cdr e)))
      (case kind
        ((normal)
         (if (null? exprs)
             #f
             (let ((m (match-one-pattern pat (car exprs))))
               (and m
                    (let ((merged (merge-bindings env m)))
                      (and merged
                           (match-seq (cdr elems) (cdr exprs) merged)))))))
        ((repeat)
         (let try ((k (length exprs)))
           (if (< k 0)
               #f
               (let* ((matched (take exprs k))
                      (rest (drop exprs k))
                      (repeated
                       (let lp ((xs matched)
                                (acc '()))
                         (if (null? xs)
                             acc
                             (let ((r (match-one-pattern pat (car xs))))
                               (and r
                                    (lp (cdr xs)
                                        (append acc (list r)))))))))
                 (cond
                  ((and repeated
                        (let ((merged
                               (merge-bindings
                                env
                                (if (null? repeated)
                                    (map (lambda (v) (cons v '()))
                                         (pattern-vars pat))
                                    (collect-repeat-bindings repeated)))))
                          (and merged
                               (match-seq (cdr elems) rest merged))))
                   => identity)
                  (else (try (- k 1))))))))
        (else #f))))))

(define (collect-repeat-bindings repeat-alists)
  (define vars
    (delete-duplicates (append-map (lambda (alist) (map car alist))
                                   repeat-alists)
                       eq?))
  (define (val-for var)
    (map (lambda (alist) (alist-cell-ref alist var))
         repeat-alists))
  (map (lambda (v) (cons v (val-for v)))
       vars))

;; ---------------------------------------------------------------------------
;; Template expansion & hygiene
;; ---------------------------------------------------------------------------
(define (template-symbols expr)
  (cond
   ((symbol? expr) (list expr))
   ((pair? expr) (append (template-symbols (car expr))
                         (template-symbols (cdr expr))))
   ((vector? expr) (append-map template-symbols (vector->list expr)))
   (else '())))

(define *hygienic-prefix* (make-parameter "laco-hyg-"))

(define (new-hygienic-symbol orig)
  (gensym (string-append (*hygienic-prefix*)
                         (if (symbol? orig)
                             (symbol->string orig)
                             "s"))))

(define (template-value? x)
  (and (pair? x) (eq? (car x) '%%laco-template-value)))

(define (unwrap-template-values x)
  (cond
   ((template-value? x) (cadr x))
   ((pair? x) (cons (unwrap-template-values (car x))
                    (unwrap-template-values (cdr x))))
   ((vector? x) (list->vector (map unwrap-template-values (vector->list x))))
   (else x)))

(define (rename-one orig env)
  (if (template-value? orig)
      (values orig env)
      (let ((cell (assq orig env)))
        (if cell
            (values (cdr cell) env)
            (let ((fresh (new-hygienic-symbol orig)))
              (values fresh (acons orig fresh env)))))))

(define (rename-bindings originals env)
  (let loop ((olds originals) (e env) (news '()))
    (if (null? olds)
        (values (reverse news) e)
        (let-values (((fresh new-e) (rename-one (car olds) e)))
          (loop (cdr olds) new-e (cons fresh news))))))

;; Binders introduced by the template itself.  Formals that came from the
;; macro use (%%laco-template-value ...) are the user's own names and are
;; not renamed.
(define (extract-lambda-binders formals)
  (cond
   ((null? formals) '())
   ((template-value? formals) '())
   ((symbol? formals) (list formals))
   ((pair? formals)
    (let lp ((x formals) (acc '()))
      (cond
       ((null? x) (reverse acc))
       ((template-value? x) (reverse acc))
       ((symbol? x) (reverse (cons x acc))) ; dotted rest arg
       ((pair? x)
        (lp (cdr x) (if (template-value? (car x)) acc (cons (car x) acc))))
       (else (throw 'laco-error 'extract-lambda-binders
                    "malformed lambda formals" formals)))))
   (else (throw 'laco-error 'extract-lambda-binders
                "malformed lambda formals" formals))))

(define (extract-lambda*-binders formals)
  (cond
   ((template-value? formals) '())
   (else
    (let lp ((x formals) (acc '()))
      (cond
       ((null? x) (reverse acc))
       ((template-value? x) (reverse acc))
       ((keyword? x) (lp '() acc))
       ((symbol? x) (append (reverse acc) (list x))) ; dotted rest arg
       ((pair? x)
        (let ((a (car x)))
          (cond
           ((template-value? a) (lp (cdr x) acc))
           ((keyword? a) (lp (cdr x) acc))
           ((symbol? a) (lp (cdr x) (cons a acc)))
           ((pair? a)
            (if (and (symbol? (car a)) (not (template-value? a)))
                (lp (cdr x) (cons (car a) acc))
                (lp (cdr x) acc)))
           (else (lp (cdr x) acc)))))
       (else (throw 'laco-error 'extract-lambda*-binders
                    "malformed lambda* formals" formals)))))))

(define (rename-lambda-formals formals ids fresh-ids)
  (define (lookup s)
    (if (symbol? s)
        (let ((idx (list-index (lambda (x) (eq? x s)) ids)))
          (if idx (list-ref fresh-ids idx) s))
        s))
  (cond
   ((template-value? formals) formals)
   ((symbol? formals) (lookup formals))
   ((pair? formals)
    (let ((a (car formals))
          (d (cdr formals)))
      (cons (if (template-value? a)
                a
                (if (pair? a)
                    (rename-lambda-formals a ids fresh-ids)
                    (lookup a)))
            (cond
             ((null? d) '())
             ((template-value? d) d)
             ((pair? d) (rename-lambda-formals d ids fresh-ids))
             (else (lookup d))))))
   (else formals)))

(define (rename-lambda*-formals formals ids fresh-ids env)
  (define (fresh s)
    (if (symbol? s)
        (let ((idx (list-index (lambda (x) (eq? x s)) ids)))
          (if idx (list-ref fresh-ids idx) s))
        s))
  (define (transform-entry entry)
    (cond
     ((template-value? entry) entry)
     ((keyword? entry) entry)
     ((symbol? entry) (fresh entry))
     ((pair? entry)
      (let ((k (car entry)))
        (cond
         ((template-value? k)
          (cons k (hygienic-transform-list (cdr entry) env)))
         ((keyword? k) entry)
         ((symbol? k)
          (cons (fresh k)
                (hygienic-transform-list (cdr entry) env)))
         (else entry))))
     (else entry)))
  (cond
   ((template-value? formals) formals)
   ((symbol? formals) (fresh formals))
   ((pair? formals)
    (let lp ((x formals) (ret '()))
      (cond
       ((null? x) (reverse ret))
       ((template-value? x) (append-tail (reverse ret) x))
       ((pair? x)
        (lp (cdr x) (cons (transform-entry (car x)) ret)))
       (else
        (append-tail (reverse ret) (transform-entry x))))))
   (else formals)))

(define (hygienic-wrap-symbol sym env)
  (cond
   ((assq sym env) => cdr)
   ((or (eq? sym '%%toplevel-ref)
        (eq? sym '%%laco-template-value))
    sym)
   ((current-expand-in-library?)
    ;; In library mode, wrap every free identifier (including core keywords
    ;; and literals) so `(laco library)`'s `aliasize` resolves it in the
    ;; macro's definition environment even if shadowed at the call site.
    `(%%toplevel-ref ,sym))
   ((or (memq sym (current-literals))
        (is-reserved-symbol? sym)
        (memq sym '(cons list vector))
        (eq? sym (current-ellipsis)))
    sym)
   (else `(%%toplevel-ref ,sym))))

(define (hygienic-head sym env)
  (if (current-expand-in-library?)
      (hygienic-wrap-symbol sym env)
      sym))

(define (hygienic-transform-list exprs env)
  (cond
   ((null? exprs) '())
   ((template-value? exprs) exprs)
   ((pair? exprs)
    (cons (hygienic-transform (car exprs) env)
          (hygienic-transform-list (cdr exprs) env)))
   (else (hygienic-transform exprs env))))

(define (hygienic-transform-qq datum depth env)
  (cond
   ((template-value? datum) datum)
   ((and (pair? datum) (eq? (car datum) 'unquote)
         (pair? (cdr datum)) (null? (cddr datum)))
    (list 'unquote
          (if (= depth 1)
              (hygienic-transform (cadr datum) env)
              (hygienic-transform-qq (cadr datum) (- depth 1) env))))
   ((and (pair? datum) (eq? (car datum) 'unquote-splicing)
         (pair? (cdr datum)) (null? (cddr datum)))
    (list 'unquote-splicing
          (if (= depth 1)
              (hygienic-transform (cadr datum) env)
              (hygienic-transform-qq (cadr datum) (- depth 1) env))))
   ((and (pair? datum) (eq? (car datum) 'quasiquote)
         (pair? (cdr datum)) (null? (cddr datum)))
    (list 'quasiquote (hygienic-transform-qq (cadr datum) (+ depth 1) env)))
   ((pair? datum)
    (cons (hygienic-transform-qq (car datum) depth env)
          (hygienic-transform-qq (cdr datum) depth env)))
   ((vector? datum)
    (list->vector (map (lambda (e) (hygienic-transform-qq e depth env))
                       (vector->list datum))))
   (else datum)))

;; Scan a body/begin sequence for template-introduced `define`/`define*`/
;; `define-syntax` names so sibling forms in the same template share one
;; fresh hygienic symbol for each private definition.
(define (collect-template-def-names forms)
  (let lp ((fs forms) (acc '()))
    (cond
     ((or (null? fs) (not (pair? fs)) (template-value? fs))
      (reverse acc))
     (else
      (let ((f (car fs)))
        (lp (cdr fs)
            (cond
             ((and (pair? f)
                   (or (core-kw? (car f) 'define)
                       (core-kw? (car f) 'define*)
                       (core-kw? (car f) 'define-syntax))
                   (pair? (cdr f)))
              (let ((head (cadr f)))
                (cond
                 ((template-value? head) acc)
                 ((symbol? head) (cons head acc))
                 ((and (pair? head) (symbol? (car head))
                       (not (template-value? (car head))))
                  (cons (car head) acc))
                 (else acc))))
             (else acc))))))))

(define (hygienic-transform-body forms env)
  (let ((def-names (delete-duplicates (collect-template-def-names forms) eq?)))
    (let-values (((_ new-env) (rename-bindings def-names env)))
      (hygienic-transform-list forms new-env))))

;; Extract symbols in a nested `syntax-rules` pattern that act as inner
;; pattern variables (skipping template-values, literals, `_`, and ellipsis).
(define (collect-inner-pattern-vars pat lits ell)
  (cond
   ((template-value? pat) '())
   ((symbol? pat)
    (if (or (eq? pat '_) (eq? pat ell) (memq pat lits))
        '()
        (list pat)))
   ((pair? pat)
    (append (collect-inner-pattern-vars (car pat) lits ell)
            (collect-inner-pattern-vars (cdr pat) lits ell)))
   ((vector? pat)
    (collect-inner-pattern-vars (vector->list pat) lits ell))
   (else '())))

(define (hygienic-transform-syntax-rules expr env)
  (define (transform-rules ell lits rules)
    (map (lambda (rule)
           (if (and (pair? rule) (pair? (cdr rule)) (null? (cddr rule)))
               (let* ((pat (car rule))
                      (tmpl (cadr rule))
                      (pvars (if (pair? pat)
                                 (collect-inner-pattern-vars (cdr pat) lits ell)
                                 '()))
                      ;; Inner pattern vars, inner literals, `_`, and inner
                      ;; ellipsis must stay bare symbols in the inner template
                      ;; (not renamed or wrapped as outer free references).
                      (keep (delete-duplicates
                             (append pvars lits (list '_ ell))
                             eq?))
                      (inner-env (append (map (lambda (s) (cons s s)) keep) env)))
                 (list pat (hygienic-transform tmpl inner-env)))
               rule))
         rules))
  (let ((head (hygienic-head (car expr) env)))
    (match (cdr expr)
      (((lits ...) rules ...)
       `(,head ,lits ,@(transform-rules '... lits rules)))
      ((ell (lits ...) rules ...)
       `(,head ,ell ,lits ,@(transform-rules ell lits rules)))
      (else
       (cons head (hygienic-transform-list (cdr expr) env))))))

(define (hygienic-transform-define expr env)
  (let* ((kw (car expr))
         (is-def* (core-kw? kw 'define*))
         (head (hygienic-head kw env))
         (rest (cdr expr)))
    (cond
     ((not (pair? rest))
      (cons head (hygienic-transform-list rest env)))
     (else
      (let ((target (car rest))
            (tail (cdr rest)))
        (cond
         ((template-value? target)
          `(,head ,target ,@(hygienic-transform-list tail env)))
         ((symbol? target)
          (let ((new-name (or (assq-ref env target)
                              (new-hygienic-symbol target))))
            `(,head ,new-name ,@(hygienic-transform-list tail env))))
         ((pair? target)
          ;; Function definition shorthand: (define (name . formals) body ...)
          (let* ((fname (car target))
                 (formals (cdr target))
                 (new-fname (cond
                             ((template-value? fname) fname)
                             ((symbol? fname)
                              (or (assq-ref env fname)
                                  (new-hygienic-symbol fname)))
                             (else fname)))
                 (env0 (if (and (symbol? fname)
                                (not (template-value? fname))
                                (not (assq fname env)))
                           (acons fname new-fname env)
                           env))
                 (ids (if is-def*
                          (extract-lambda*-binders formals)
                          (extract-lambda-binders formals))))
            (let-values (((fresh-ids new-env) (rename-bindings ids env0)))
              (let ((new-formals
                     (if is-def*
                         (rename-lambda*-formals formals ids fresh-ids new-env)
                         (rename-lambda-formals formals ids fresh-ids))))
                `(,head (,new-fname . ,new-formals)
                        ,@(hygienic-transform-body tail new-env))))))
         (else
          (cons head (hygienic-transform-list rest env)))))))))

(define (hygienic-transform expr env)
  (cond
   ;; Values substituted from call-site expressions remain opaque.
   ((template-value? expr) expr)

   ;; Quoted data is not code; preserve the datum, wrap only `quote` head in
   ;; library mode.
   ((and (pair? expr) (core-kw? (car expr) 'quote)
         (pair? (cdr expr)) (null? (cddr expr)))
    (list (hygienic-head (car expr) env) (cadr expr)))

   ;; Quasiquote: leave literal data untouched, transform unquoted code.
   ((and (pair? expr) (core-kw? (car expr) 'quasiquote)
         (pair? (cdr expr)) (null? (cddr expr)))
    (list (hygienic-head (car expr) env)
          (hygienic-transform-qq (cadr expr) 1 env)))

   ((and (pair? expr)
         (or (core-kw? (car expr) 'unquote)
             (core-kw? (car expr) 'unquote-splicing)))
    (cons (car expr) (hygienic-transform-list (cdr expr) env)))

   ((and (pair? expr) (core-kw? (car expr) 'syntax-rules))
    (hygienic-transform-syntax-rules expr env))

   ((and (pair? expr)
         (or (core-kw? (car expr) 'define)
             (core-kw? (car expr) 'define*)))
    (hygienic-transform-define expr env))

   ((and (pair? expr) (core-kw? (car expr) 'define-syntax)
         (pair? (cdr expr)) (pair? (cddr expr)) (null? (cdddr expr)))
    (let* ((head (hygienic-head (car expr) env))
           (name (cadr expr))
           (spec (caddr expr))
           (new-name (cond
                      ((template-value? name) name)
                      ((symbol? name)
                       (or (assq-ref env name) (new-hygienic-symbol name)))
                      (else name))))
      `(,head ,new-name ,(hygienic-transform spec env))))

   ((and (pair? expr) (core-kw? (car expr) 'begin))
    `(,(hygienic-head (car expr) env) ,@(hygienic-transform-body (cdr expr) env)))

   ((and (pair? expr) (core-kw? (car expr) 'list))
    `(,(hygienic-head (car expr) env) ,@(hygienic-transform-list (cdr expr) env)))

   ((and (pair? expr) (core-kw? (car expr) 'cons)
         (list? (cdr expr)) (= (length (cdr expr)) 2))
    `(,(hygienic-head (car expr) env)
      ,(hygienic-transform (cadr expr) env)
      ,(hygienic-transform (caddr expr) env)))

   ((and (pair? expr) (core-kw? (car expr) 'vector))
    `(,(hygienic-head (car expr) env) ,@(hygienic-transform-list (cdr expr) env)))

   ((and (pair? expr) (core-kw? (car expr) 'set!)
         (list? (cdr expr)) (= (length (cdr expr)) 2))
    (let* ((head (hygienic-head (car expr) env))
           (target (cadr expr))
           (value (caddr expr))
           (resolve
            (lambda (e)
              (cond
               ((template-value? e) e)
               ((symbol? e) (hygienic-wrap-symbol e env))
               (else (hygienic-transform e env))))))
      `(,head ,(resolve target) ,(resolve value))))

   ((and (pair? expr) (core-kw? (car expr) 'lambda)
         (pair? (cdr expr)))
    (let* ((head (hygienic-head (car expr) env))
           (formals (cadr expr))
           (body (cddr expr))
           (ids (extract-lambda-binders formals)))
      (let-values (((fresh-ids new-env) (rename-bindings ids env)))
        `(,head ,(rename-lambda-formals formals ids fresh-ids)
                ,@(hygienic-transform-body body new-env)))))

   ((and (pair? expr) (core-kw? (car expr) 'lambda*)
         (pair? (cdr expr)))
    (let* ((head (hygienic-head (car expr) env))
           (formals (cadr expr))
           (body (cddr expr))
           (ids (extract-lambda*-binders formals)))
      (let-values (((fresh-ids new-env) (rename-bindings ids env)))
        `(,head ,(rename-lambda*-formals formals ids fresh-ids new-env)
                ,@(hygienic-transform-body body new-env)))))

   ((and (pair? expr) (core-kw? (car expr) 'let)
         (pair? (cdr expr)))
    (let* ((head (hygienic-head (car expr) env))
           (rest (cdr expr))
           (first (car rest)))
      (cond
       ;; named let: (let name ((k v) ...) body ...)
       ((and (or (symbol? first) (template-value? first))
             (pair? (cdr rest))
             (list? (cadr rest))
             (every (lambda (b) (and (list? b) (= (length b) 2))) (cadr rest)))
        (let* ((name first)
               (bindings (cadr rest))
               (body (cddr rest))
               (ks (map car bindings))
               (vs (map cadr bindings))
               (new-vs (map (lambda (v) (hygienic-transform v env)) vs)))
          (let-values (((new-name new-env0) (rename-one name env)))
            (let-values (((new-ks new-env) (rename-bindings ks new-env0)))
              `(,head ,new-name ,(map list new-ks new-vs)
                      ,@(hygienic-transform-body body new-env))))))
       ;; plain let: (let ((k v) ...) body ...)
       ((and (list? first)
             (every (lambda (b) (and (list? b) (= (length b) 2))) first))
        (let* ((bindings first)
               (body (cdr rest))
               (ks (map car bindings))
               (vs (map cadr bindings))
               (new-vs (map (lambda (v) (hygienic-transform v env)) vs)))
          (let-values (((new-ks new-env) (rename-bindings ks env)))
            `(,head ,(map list new-ks new-vs)
                    ,@(hygienic-transform-body body new-env)))))
       (else
        (cons head (hygienic-transform-list rest env))))))

   ((and (pair? expr) (core-kw? (car expr) 'let*)
         (pair? (cdr expr))
         (list? (cadr expr))
         (every (lambda (b) (and (list? b) (= (length b) 2))) (cadr expr)))
    (let* ((head (hygienic-head (car expr) env))
           (bindings (cadr expr))
           (body (cddr expr))
           (ks (map car bindings))
           (vs (map cadr bindings)))
      (let loop ((ks-left ks) (vs-left vs) (env-now env) (new-bindings '()))
        (if (null? ks-left)
            `(,head ,(reverse new-bindings)
                    ,@(hygienic-transform-body body env-now))
            (let* ((k (car ks-left))
                   (v (car vs-left))
                   (new-v (hygienic-transform v env-now)))
              (let-values (((new-k new-env) (rename-one k env-now)))
                (loop (cdr ks-left)
                      (cdr vs-left)
                      new-env
                      (cons (list new-k new-v) new-bindings))))))))

   ((and (pair? expr)
         (or (core-kw? (car expr) 'letrec)
             (core-kw? (car expr) 'letrec*))
         (pair? (cdr expr))
         (list? (cadr expr))
         (every (lambda (b) (and (list? b) (= (length b) 2))) (cadr expr)))
    (let* ((head (hygienic-head (car expr) env))
           (bindings (cadr expr))
           (body (cddr expr))
           (ks (map car bindings))
           (vs (map cadr bindings)))
      (let-values (((new-ks new-env) (rename-bindings ks env)))
        (let ((new-vs (map (lambda (v) (hygienic-transform v new-env)) vs)))
          `(,head ,(map list new-ks new-vs)
                  ,@(hygienic-transform-body body new-env))))))

   ((and (pair? expr) (core-kw? (car expr) 'do)
         (pair? (cdr expr)) (pair? (cddr expr))
         (list? (cadr expr))
         (every (lambda (b) (and (list? b) (<= 2 (length b) 3))) (cadr expr))
         (pair? (caddr expr)))
    (let* ((head (hygienic-head (car expr) env))
           (clauses (cadr expr))
           (test-clause (caddr expr))
           (body (cdddr expr))
           (ks (map car clauses))
           (inits (map cadr clauses))
           (steps (map cddr clauses))
           (new-inits (map (lambda (v) (hygienic-transform v env)) inits)))
      (let-values (((new-ks new-env) (rename-bindings ks env)))
        `(,head ,(map (lambda (k i s)
                        (cons* k i (hygienic-transform-list s new-env)))
                      new-ks new-inits steps)
                ,(hygienic-transform-list test-clause new-env)
                ,@(hygienic-transform-list body new-env)))))

   ((and (pair? expr) (core-kw? (car expr) 'let-syntax)
         (pair? (cdr expr))
         (list? (cadr expr))
         (every (lambda (b) (and (list? b) (= (length b) 2))) (cadr expr)))
    (let* ((head (hygienic-head (car expr) env))
           (bindings (cadr expr))
           (body (cddr expr))
           (ks (map car bindings))
           (specs (map (lambda (b) (hygienic-transform (cadr b) env)) bindings)))
      (let-values (((new-ks new-env) (rename-bindings ks env)))
        `(,head ,(map list new-ks specs)
                ,@(hygienic-transform-body body new-env)))))

   ((and (pair? expr) (core-kw? (car expr) 'letrec-syntax)
         (pair? (cdr expr))
         (list? (cadr expr))
         (every (lambda (b) (and (list? b) (= (length b) 2))) (cadr expr)))
    (let* ((head (hygienic-head (car expr) env))
           (bindings (cadr expr))
           (body (cddr expr))
           (ks (map car bindings)))
      (let-values (((new-ks new-env) (rename-bindings ks env)))
        (let ((specs (map (lambda (b) (hygienic-transform (cadr b) new-env))
                          bindings)))
          `(,head ,(map list new-ks specs)
                  ,@(hygienic-transform-body body new-env))))))

   ((symbol? expr)
    (hygienic-wrap-symbol expr env))

   ;; Self-evaluating vector datum (R7RS 6.8): leave elements untouched;
   ;; `unwrap-template-values` strips any substituted pattern values.
   ((vector? expr) expr)

   ((pair? expr)
    ;; Walk pair-by-pair (never `map`) so improper `(a . (%%laco-template-value b))`
    ;; tails hit the `template-value?` guard instead of being traversed.
    (cons (hygienic-transform (car expr) env)
          (hygienic-transform (cdr expr) env)))

   (else expr)))

(define (expand-one expr bindings depth-table escape?)
  (cond
   ;; Ellipsis escape `(<ellipsis> <template>)` (R7RS 4.3.2): disable ellipsis
   ;; recognition inside `<template>` while still substituting pattern vars.
   ((and (not escape?)
         (pair? expr)
         (ellipsis? (car expr))
         (pair? (cdr expr))
         (null? (cddr expr)))
    (expand-one (cadr expr) bindings depth-table #t))
   ((symbol? expr)
    (let ((cell (assq expr bindings)))
      (if cell
          (let ((depth-cell (assq expr depth-table)))
            (when (and depth-cell (> (cdr depth-cell) 0))
              (throw 'syntax-error
                     "syntax-rules: too few ellipses for pattern variable"
                     expr))
            `(%%laco-template-value ,(cdr cell)))
          expr)))
   ((vector? expr)
    (list->vector (expand-seq (vector->list expr) bindings depth-table escape?)))
   ((pair? expr)
    ;; Proper or improper list template (e ... . tail): expand the proper
    ;; prefix with `expand-seq` and join the expanded tail via `append-tail`.
    (let split ((p expr) (heads '()))
      (if (pair? p)
          (split (cdr p) (cons (car p) heads))
          (let ((expanded-heads
                 (expand-seq (reverse heads) bindings depth-table escape?))
                (expanded-tail
                 (if (null? p)
                     '()
                     (expand-one p bindings depth-table escape?))))
            (if (null? p)
                expanded-heads
                (append-tail expanded-heads expanded-tail))))))
   (else expr)))

(define (expand-seq expr bindings depth-table escape?)
  (let* ((elems (compile-template-seq expr escape?))
         (acc '()))
    (for-each
     (lambda (e)
       (case (car e)
         ((normal)
          (set! acc (append acc (list (expand-one (cdr e) bindings depth-table escape?)))))
         ((repeat)
          (set! acc (append acc (expand-repeat-entry (cddr e) (cadr e) bindings depth-table))))
         (else
          (error "expand-seq: bad compiled entry" e))))
     elems)
    acc))

(define (expand-repeat-entry expr count bindings depth-table)
  (let* ((vars (delete-duplicates (template-symbols expr) eq?))
         (list-vars
          (filter (lambda (v)
                    (and (binding-exists? v bindings)
                         (let ((depth-cell (assq v depth-table)))
                           (and depth-cell (> (cdr depth-cell) 0)))))
                  vars)))
    (when (null? list-vars)
      (throw 'syntax-error
             "syntax-rules: ellipsis in template with no repeated pattern variables"
             expr))
    (let* ((lens
            (map (lambda (v)
                   (let ((lv (binding-value v bindings)))
                     (if (list? lv)
                         (length lv)
                         (error "syntax-rules: ellipsis variable expected a list"
                                v lv))))
                 list-vars))
           (cnt (car lens)))
      (unless (every (lambda (n) (= n cnt)) (cdr lens))
        (error "syntax-rules: ellipsis repetition length mismatch" list-vars lens))
      (let ((next-depth-table
             (map (lambda (cell)
                    (if (memq (car cell) list-vars)
                        (cons (car cell) (- (cdr cell) 1))
                        cell))
                  depth-table)))
        (append-map
         (lambda (i)
           (let loop ((local bindings) (vs list-vars))
             (if (null? vs)
                 (if (= count 1)
                     (list (expand-one expr local next-depth-table #f))
                     (expand-repeat-entry expr (- count 1) local next-depth-table))
                 (let* ((v (car vs))
                        (lv (binding-value v bindings)))
                   (loop (bindings-extend local v (list-ref lv i))
                         (cdr vs))))))
         (iota cnt))))))

(define (bindings-extend bindings key value)
  (acons key value (alist-delete key bindings eq?)))

;; ---------------------------------------------------------------------------
;; Template instantiation
;; ---------------------------------------------------------------------------
(define (instantiate-template template literals bindings depth-table)
  (let* ((expanded (expand-one template bindings depth-table #f))
         (hygienic (hygienic-transform expanded '())))
    (unwrap-template-values hygienic)))

;; ---------------------------------------------------------------------------
;; Rule matching and syntax-transformer construction
;; ---------------------------------------------------------------------------
;; Unique sentinel so a rule whose valid expansion is `#f` (e.g. `(or)`) is
;; never mistaken for a match failure.
(define *no-match* (list 'no-match))

(define (try-rule ellipsis literals rule expr)
  (match rule
    ((pattern template)
     (parameterize ((current-ellipsis ellipsis)
                    (current-literals literals))
       (let* ((pattern-args (if (pair? pattern) (cdr pattern) '()))
              (depth-table (collect-pattern-depth pattern-args))
              (bindings (match-one-pattern pattern-args expr)))
         (if (not bindings)
             *no-match*
             (begin
               (validate-depth-table! bindings depth-table)
               (let ((out (instantiate-template template literals bindings depth-table)))
                 (if (current-expand-in-library?)
                     out
                     (macro-expand out))))))))
    ((pattern _ _ ...)
     (throw 'syntax-error "syntax-rules: rule must have exactly one template" rule))
    (_ *no-match*)))

(define (make-syntax-transformer ellipsis literals rules)
  (lambda (expr)
    (let/ec return
      (for-each
       (lambda (rule)
         (let ((expanded (try-rule ellipsis literals rule expr)))
           (unless (eq? expanded *no-match*)
             (return expanded))))
       rules)
      (throw 'syntax-error
             "source expression failed to match any pattern in form "
             expr))))

;; ---------------------------------------------------------------------------
;; Local syntax forms: let-syntax and letrec-syntax (legacy mode)
;; ---------------------------------------------------------------------------
(define (install-local-macros bindings)
  (map (lambda (b)
         (match b
           ((name spec)
            (cons name (parse-macro-spec spec (lambda (x) x))))
           (_ (error "syntax-rules: invalid local macro binding" b))))
       bindings))

(define (macro-expand-list lst)
  (cond
   ((null? lst) '())
   ((pair? lst) (cons (macro-expand (car lst)) (macro-expand-list (cdr lst))))
   (else (macro-expand lst))))

(define (macro-expand-qq datum depth)
  (cond
   ((and (pair? datum) (eq? (car datum) 'unquote)
         (pair? (cdr datum)) (null? (cddr datum)))
    (list 'unquote
          (if (= depth 1)
              (macro-expand (cadr datum))
              (macro-expand-qq (cadr datum) (- depth 1)))))
   ((and (pair? datum) (eq? (car datum) 'unquote-splicing)
         (pair? (cdr datum)) (null? (cddr datum)))
    (list 'unquote-splicing
          (if (= depth 1)
              (macro-expand (cadr datum))
              (macro-expand-qq (cadr datum) (- depth 1)))))
   ((and (pair? datum) (eq? (car datum) 'quasiquote)
         (pair? (cdr datum)) (null? (cddr datum)))
    (list 'quasiquote (macro-expand-qq (cadr datum) (+ depth 1))))
   ((pair? datum)
    (cons (macro-expand-qq (car datum) depth)
          (macro-expand-qq (cdr datum) depth)))
   ((vector? datum)
    (list->vector (map (lambda (e) (macro-expand-qq e depth))
                       (vector->list datum))))
   (else datum)))

(define (macro-expand expr)
  (cond
   ((symbol? expr) expr)
   ((not (pair? expr)) expr)
   ((null? expr) expr)
   ((eq? (car expr) 'quote) expr)
   ((eq? (car expr) 'syntax-rules) expr)
   ((and (eq? (car expr) 'quasiquote) (pair? (cdr expr)) (null? (cddr expr)))
    (list 'quasiquote (macro-expand-qq (cadr expr) 1)))
   ((eq? (car expr) '%%toplevel-ref) expr)
   ((eq? (car expr) '%%laco-template-value)
    (macro-expand (cadr expr)))
   (else
    (let ((head (car expr)))
      (cond
       ;; A macro introduced hygienically from another macro's template
       ;; carries `(%%toplevel-ref name)` so it resolves to the top-level
       ;; macro even when shadowed locally at the call site.
       ((and (pair? head) (eq? (car head) '%%toplevel-ref)
             (pair? (cdr head)) (symbol? (cadr head)) (null? (cddr head))
             (search-toplevel-macro-def (cadr head)))
        => (lambda (m) (macro-expand (m (cdr expr)))))
       ((and (symbol? head) (search-macro-def head))
        => (lambda (m) (macro-expand (m (cdr expr)))))
       (else
        (cons (macro-expand head)
              (macro-expand-list (cdr expr)))))))))

(define (make-let-syntax-expander recursive?)
  (lambda (rest)
    (match rest
      (((bindings ...) body ...)
       (let* ((outer (or (current-local-macros) '()))
              (local-macros (install-local-macros bindings))
              (all-locals (append local-macros outer))
              (expanded-body
               (parameterize ((current-local-macros all-locals))
                 (macro-expand `(begin ,@body)))))
         (match expanded-body
           (('begin inner ...) `(begin ,@inner))
           (other other))))
      (_ (throw 'syntax-error "bad let-syntax/letrec-syntax form" rest)))))

(define let-syntax-expander
  (make-let-syntax-expander #f))
(define letrec-syntax-expander
  (make-let-syntax-expander #t))

(standard-macro-register! 'let-syntax let-syntax-expander)
(standard-macro-register! 'letrec-syntax letrec-syntax-expander)

;; ---------------------------------------------------------------------------
;; Public entry: parse a syntax-rules spec.
;; ---------------------------------------------------------------------------
(define (parse-macro-spec spec ast-converter)
  (match spec
    (('syntax-rules ((? symbol? literals) ...) rules ...)
     (make-syntax-transformer '... literals rules))
    (('syntax-rules (? symbol? ellipsis) ((? symbol? literals) ...) rules ...)
     (make-syntax-transformer ellipsis literals rules))
    (else (ast-converter spec))))

;; ---------------------------------------------------------------------------
;; Standard R7RS-small (section 7.3 & 5.5) derived macros for legacy mode.
;;
;; R7RS library programs get these same definitions from `(scheme base)`;
;; registering them in `*standard-macros*` keeps non-library legacy scripts
;; working identically without duplicating desugaring logic in `parser.scm`.
;; ---------------------------------------------------------------------------
(define (register-standard-syntax-rules! name spec)
  (standard-macro-register! name (parse-macro-spec spec identity)))

(register-standard-syntax-rules!
 'when
 '(syntax-rules ()
    ((when test result1 result2 ...)
     (if test (begin result1 result2 ...)))))

(register-standard-syntax-rules!
 'unless
 '(syntax-rules ()
    ((unless test result1 result2 ...)
     (if test #f (begin result1 result2 ...)))))

(register-standard-syntax-rules!
 'and
 '(syntax-rules ()
    ((and) #t)
    ((and test) test)
    ((and test1 test2 ...)
     (if test1 (and test2 ...) #f))))

(register-standard-syntax-rules!
 'or
 '(syntax-rules ()
    ((or) #f)
    ((or test) test)
    ((or test1 test2 ...)
     (let ((x test1))
       (if x x (or test2 ...))))))

(register-standard-syntax-rules!
 'cond
 '(syntax-rules (else =>)
    ((cond (else result1 result2 ...))
     (begin result1 result2 ...))
    ((cond (test => result))
     (let ((temp test))
       (if temp (result temp))))
    ((cond (test => result) clause1 clause2 ...)
     (let ((temp test))
       (if temp
           (result temp)
           (cond clause1 clause2 ...))))
    ((cond (test)) test)
    ((cond (test) clause1 clause2 ...)
     (let ((temp test))
       (if temp temp (cond clause1 clause2 ...))))
    ((cond (test result1 result2 ...))
     (if test (begin result1 result2 ...)))
    ((cond (test result1 result2 ...) clause1 clause2 ...)
     (if test
         (begin result1 result2 ...)
         (cond clause1 clause2 ...)))))

(register-standard-syntax-rules!
 '%case-test
 '(syntax-rules ()
    ((%case-test key) #f)
    ((%case-test key d) (eqv? key 'd))
    ((%case-test key d1 d2 ...)
     (if (eqv? key 'd1) #t (%case-test key d2 ...)))))

(register-standard-syntax-rules!
 '%case-clauses
 '(syntax-rules (else =>)
    ((%case-clauses key) #f)
    ((%case-clauses key (else => result))
     (result key))
    ((%case-clauses key (else result1 result2 ...))
     (begin result1 result2 ...))
    ((%case-clauses key ((atoms ...) => result) clause ...)
     (if (%case-test key atoms ...)
         (result key)
         (%case-clauses key clause ...)))
    ((%case-clauses key ((atoms ...) result1 result2 ...) clause ...)
     (if (%case-test key atoms ...)
         (begin result1 result2 ...)
         (%case-clauses key clause ...)))))

(register-standard-syntax-rules!
 'case
 '(syntax-rules ()
    ((case key clause ...)
     (let ((atom-key key))
       (%case-clauses atom-key clause ...)))))

(register-standard-syntax-rules!
 'let*
 '(syntax-rules ()
    ((let* () body1 body2 ...)
     (let () body1 body2 ...))
    ((let* ((name1 val1)) body1 body2 ...)
     (let ((name1 val1)) body1 body2 ...))
    ((let* ((name1 val1) (name2 val2) ...) body1 body2 ...)
     (let ((name1 val1))
       (let* ((name2 val2) ...)
         body1 body2 ...)))))

(register-standard-syntax-rules!
 'do
 '(syntax-rules ()
    ((do ((var init step ...) ...)
         (test expr ...)
         command ...)
     (let loop ((var init) ...)
       (if test
           (begin #f expr ...)
           (begin
             command ...
             (loop (do "step" var step ...) ...)))))
    ((do "step" x) x)
    ((do "step" x y) y)))

(register-standard-syntax-rules!
 '%record-size
 '(syntax-rules ()
    ((%record-size acc) acc)
    ((%record-size acc f rest ...)
     (%record-size (+ acc 1) rest ...))))

(register-standard-syntax-rules!
 '%record-fields
 '(syntax-rules ()
    ((%record-fields idx (field accessor))
     (define (accessor r) (vector-ref r idx)))
    ((%record-fields idx (field accessor modifier))
     (begin
       (define (accessor r) (vector-ref r idx))
       (define (modifier r v) (vector-set! r idx v))))
    ((%record-fields idx (field accessor) rest1 rest ...)
     (begin
       (define (accessor r) (vector-ref r idx))
       (%record-fields (+ idx 1) rest1 rest ...)))
    ((%record-fields idx (field accessor modifier) rest1 rest ...)
     (begin
       (define (accessor r) (vector-ref r idx))
       (define (modifier r v) (vector-set! r idx v))
       (%record-fields (+ idx 1) rest1 rest ...)))))

(register-standard-syntax-rules!
 'define-record-type
 '(syntax-rules ()
    ((define-record-type name (ctor) pred)
     (begin
       (define tag (list 'name))
       (define name tag)
       (define (pred obj)
         (and (vector? obj)
              (= (vector-length obj) 1)
              (eq? (vector-ref obj 0) tag)))
       (define (ctor) (vector tag))))
    ((define-record-type name
       (ctor cfield ...)
       pred
       (field accessor modifier ...) ...)
     (begin
       (define tag (list 'name))
       (define name tag)
       (define (pred obj)
         (and (vector? obj)
              (= (vector-length obj) (%record-size 1 field ...))
              (eq? (vector-ref obj 0) tag)))
       (define ctor
         (let ((field #f) ...)
           (lambda (cfield ...)
             (vector tag field ...))))
       (%record-fields 1 (field accessor modifier ...) ...)))))

;; end of macro.scm
