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

;; R7RS-small libraries.
;;
;; This runs before the parser.  A program that uses `import' or
;; `define-library' is expanded here into one flat program, in which
;;
;;   * every library is read once and its body appears once, after the
;;     bodies of the libraries it imports (dependency order);
;;   * every top-level definition, of a library or of the program, gets a
;;     global name of its own, "@<library>/<name>" ("@main/<name>" for the
;;     program), so libraries cannot clash with each other or with laco's
;;     built-in names; identifiers are resolved through the environment of
;;     the library they appear in (its own definitions and its imports);
;;   * library macros (syntax-rules) are expanded here: the free identifiers
;;     of a template are resolved in the environment of the library that
;;     defined the macro, the identifiers that came from the macro use in the
;;     environment of the use;
;;   * local variables whose names are laco keywords or primitives (list,
;;     car, if, ...) are renamed, because the parser recognizes those by name;
;;   * only laco's core bindings keep their plain names: the special forms
;;     and the VM primitives, exported by the built-in library (laco core).
;;
;; The rest of the compiler sees an ordinary laco program, and dead-function
;; elimination drops what is not used.
;;
;; Supported: define-library, export (with rename), import with only /
;; except / prefix / rename, include, include-ci, include-library-declarations,
;; cond-expand (in library declarations, at top level and in bodies, with
;; `library' requirements), define-syntax / let-syntax / letrec-syntax with
;; syntax-rules, internal definitions produced by macros.
;;
;; Library files: (a b c) is looked up as a/b/c.sld in, in order, the
;; directory of the program, the directories given with -L, the ones in
;; LACO_LIBRARY_PATH (colon separated) and laco's own lib/ directory.

(define-module (laco library)
  #:use-module (laco utils)
  #:use-module (laco macro)
  #:use-module (laco match-compile)
  #:use-module (laco module)
  #:use-module (laco lef-meta)
  #:use-module (laco primitives)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-11)
  #:export (library-path
            uses-libraries?
            expand-program))

;; ---------------------------------------------------------------------------
;; Errors
;; ---------------------------------------------------------------------------

(define current-library-name (make-parameter 'main))

(define (lib-error fmt . args)
  (throw 'laco-error 'library
         (format #f "~a: ~a" (current-library-name) (apply format #f fmt args))))

;; ---------------------------------------------------------------------------
;; Bindings and environments
;; ---------------------------------------------------------------------------

;; kind: 'var   value: global name
;;       'core  value: laco keyword or primitive name (kept as is)
;;       'macro value: transformer, env: definition environment,
;;                     locals: definition-site locals (local macros)
(define-record-type <binding>
  (make-binding kind value env locals)
  binding?
  (kind binding-kind)
  (value binding-value)
  (env binding-env)
  (locals binding-locals))

(define (var-binding g) (make-binding 'var g #f '()))
(define (core-binding s) (make-binding 'core s #f '()))
(define (macro-binding t env locals) (make-binding 'macro t env locals))

(define (make-env) (make-hash-table))
(define (env-ref env s) (hash-ref env s))
(define (env-set! env s b) (hash-set! env s b))

;; Identifiers made while expanding a macro, for template identifiers that
;; must be resolved where the macro was defined: alias -> binding.
(define *aliases* (make-hash-table))
(define alias-counter 0)
(define (make-alias b)
  (set! alias-counter (+ 1 alias-counter))
  (let ((a (string->symbol (format #f "@@~a" alias-counter))))
    (hash-set! *aliases* a b)
    a))

;; Map fresh unbound template symbols (from `expand-macro`) back to their
;; original spellings so unbound literal keywords survive macro-to-macro
;; expansion while remaining distinct as introduced binders.
(define *fresh-orig* (make-hash-table))
(define (fresh-orig s)
  (or (hash-ref *fresh-orig* s) s))

(define (same-binding? b1 b2)
  (or (eq? b1 b2)
      (and (binding? b1) (binding? b2)
           (eq? (binding-kind b1) (binding-kind b2))
           (eq? (binding-value b1) (binding-value b2)))))

(define-record-type <lib>
  (make-lib name exports)
  lib?
  (name lib-name)
  (exports lib-exports)) ; external name -> binding

;; ---------------------------------------------------------------------------
;; The built-in library (laco core): special forms and VM primitives
;; ---------------------------------------------------------------------------

(define *core-syntax*
  '(quote quasiquote unquote unquote-splicing lambda lambda* define define*
          define-learn %match-compile
          set! if let letrec letrec* begin
          define-syntax let-syntax letrec-syntax syntax-rules else => _ ...
          cons list vector))

(define (core-names)
  (append *core-syntax*
          (filter (lambda (p)
                    (not (string-prefix? "reserved-" (symbol->string p))))
                  *prim-table*)))

(define (core-name? s)
  (memq s (core-names)))

(define *core-library* #f)
(define (core-library)
  (or *core-library*
      (let ((exports (make-env)))
        (for-each (lambda (s) (env-set! exports s (core-binding s)))
                  (core-names))
        (set! *core-library* (make-lib '(laco core) exports))
        *core-library*)))

;; ---------------------------------------------------------------------------
;; Libraries
;; ---------------------------------------------------------------------------

(define *libraries* (make-hash-table)) ; name -> lib, or 'loading
(define *output* '())                   ; flat program, reversed

(define (emit! form) (set! *output* (cons form *output*)))

(define library-path (make-parameter '()))
(define program-dir (make-parameter "."))

(define (builtin-lib-dir)
  (let ((f (search-path %load-path "laco/library.scm")))
    (if f
        (string-append (dirname f) "/lib")
        "lib")))

(define (search-dirs)
  (append (list (program-dir))
          (library-path)
          (let ((e (getenv "LACO_LIBRARY_PATH")))
            (if e (filter (lambda (s) (not (string-null? s)))
                          (string-split e #\:))
                '()))
          (list (builtin-lib-dir))))

(define (name->path name)
  (string-append
   (string-join (map (lambda (p) (if (number? p) (number->string p)
                                     (symbol->string p)))
                     name)
                "/")
   ".sld"))

(define (find-library-file name)
  (let ((rel (name->path name)))
    (any (lambda (d)
           (let ((f (string-append d "/" rel)))
             (and (file-exists? f) f)))
         (search-dirs))))

;; ---------------------------------------------------------------------------
;; Library tier classification (full / kernel)
;; ---------------------------------------------------------------------------

;; Libraries may declare `(laco-tier full ...)` / `(laco-category ...)`
;; directly in `define-library'.  This registry classifies built-in and
;; unmodified third-party (e.g. chibi SRFI) libraries that do not carry a
;; `laco-tier' form in their .sld file:
;;   (lib-name (allowed-tiers ...) category)
(define *library-tiers*
  '(;; kernel-safe (pure, exact/integer, bounded, no I/O or floats)
    ((scheme base)        (full kernel) core)
    ((scheme cxr)         (full kernel) data)
    ((scheme char)        (full kernel) data)
    ((scheme lazy)        (full kernel) control)
    ((laco match)         (full kernel) control)
    ((boom learn)         (full kernel) boom)
    ((boom model)         (full kernel) boom)
    ((srfi 2)             (full kernel) control)
    ((srfi 26)            (full kernel) control)
    ((srfi 133)           (full kernel) data)
    ((srfi 151)           (full kernel) bitwise)
    ;; full-tier / maker only (floats, I/O, display, apply/multi-values)
    ((scheme write)       (full)        io)
    ((scheme read)        (full)        io)
    ((scheme file)        (full)        io)
    ((scheme inexact)     (full)        float)
    ((scheme complex)     (full)        float)
    ((scheme case-lambda) (full)        control)
    ((srfi 1)             (full)        data)
    ((srfi 27)            (full)        float)
    ((srfi 28)            (full)        io)
    ((srfi 48)            (full)        io)
    ((srfi 144)           (full)        float)
    ((srfi 180)           (full)        data)))

(define (valid-tier? t)
  (and (memq t '(full kernel)) #t))

(define (registry-tiers name)
  (let ((entry (assoc name *library-tiers*)))
    (and entry (cadr entry))))

;; Extract `(laco-tier ...)` from a `(define-library name decl ...)` form,
;; returning the list of allowed tier symbols or #f if not declared.
(define (form-tiers form)
  (match form
    (('define-library _ decls ...)
     (let lp ((ds decls) (found #f))
       (if (null? ds)
           found
           (match (car ds)
             (('laco-tier ts ...)
              (when (or (null? ts) (not (every valid-tier? ts)))
                (lib-error "bad laco-tier declaration ~a" (car ds)))
              (lp (cdr ds) ts))
             (else (lp (cdr ds) found))))))
    (else #f)))

;; Effective allowed tiers for a library (in-file declaration overrides
;; registry; #f means unrestricted / allowed in all tiers).
(define (effective-library-tiers name form)
  (or (and form (form-tiers form))
      (registry-tiers name)))

(define (tier-allows? tiers)
  (or (not tiers)
      (and (memq (target-tier) tiers) #t)))

(define (check-library-tier! name form)
  (let ((tiers (effective-library-tiers name form)))
    (unless (tier-allows? tiers)
      (lib-error "library ~a is not allowed in ~a tier (allowed tiers: ~a)"
                 name (target-tier) tiers))))

(define (find-library-form name file)
  (let ((defs (filter (lambda (f)
                        (match f
                          (('define-library n . _) (equal? n name))
                          (else #f)))
                      (read-file file))))
    (and (pair? defs) (car defs))))

(define (library-available? name)
  (cond
   ((equal? name '(laco core)) #t)
   ((hash-ref *libraries* name) #t)
   ((find-library-file name)
    => (lambda (file)
         (let ((form (find-library-form name file)))
           (and form (tier-allows? (effective-library-tiers name form))))))
   (else #f)))

(define (lib-tag name)
  (string-join (map (lambda (p) (if (number? p) (number->string p)
                                    (symbol->string p)))
                    name)
               "."))

(define (read-file file)
  (call-with-input-file file
    (lambda (port)
      (let lp ((ret '()))
        (let ((e (read port)))
          (if (eof-object? e)
              (reverse ret)
              (lp (cons e ret))))))))

(define (load-library name)
  (cond
   ((equal? name '(laco core)) (core-library))
   ((hash-ref *libraries* name)
    => (lambda (l)
         (when (eq? l 'loading)
           (lib-error "circular import of ~a" name))
         l))
   (else
    (let ((file (find-library-file name)))
      (unless file
        (lib-error "library ~a not found (searched ~a)" name (search-dirs)))
      (let ((defs (filter (lambda (f)
                            (match f
                              (('define-library n . _) (equal? n name))
                              (else #f)))
                          (read-file file))))
        (when (null? defs)
          (lib-error "~a does not define library ~a" file name))
        (hash-set! *libraries* name 'loading)
        (let ((l (process-library (car defs) (dirname file))))
          (hash-set! *libraries* name l)
          l))))))

;; ---------------------------------------------------------------------------
;; cond-expand
;; ---------------------------------------------------------------------------

(define (features)
  (append '(r7rs laco animula ratios exact-closed)
          (if (eq? (target-tier) 'kernel)
              '(animula-kernel)
              '(animula-full))))

(define (requirement? r)
  (match r
    (('and rs ...) (every requirement? rs))
    (('or rs ...) (any requirement? rs))
    (('not r) (not (requirement? r)))
    (('library name) (and (library-available? name) #t))
    ('else #t)
    ((? symbol? f) (and (memq f (features)) #t))
    (else (lib-error "bad cond-expand requirement ~a" r))))

;; -> the body of the first clause that holds
(define (cond-expand-select clauses)
  (let lp ((cs clauses))
    (match cs
      (() '())
      (((req body ...) rest ...)
       (if (requirement? req) body (lp rest)))
      (else (lib-error "bad cond-expand ~a" clauses)))))

;; ---------------------------------------------------------------------------
;; Import sets
;; ---------------------------------------------------------------------------

;; -> alist (name . binding)
(define (import-set->alist set)
  (match set
    (('only s ids ...)
     (let ((a (import-set->alist s)))
       (map (lambda (id)
              (or (assq id a) (lib-error "only: ~a is not exported" id)))
            ids)))
    (('except s ids ...)
     (let ((a (import-set->alist s)))
       (for-each (lambda (id)
                   (unless (assq id a)
                     (lib-error "except: ~a is not exported" id)))
                 ids)
       (remove (lambda (p) (memq (car p) ids)) a)))
    (('prefix s p)
     (map (lambda (x) (cons (symbol-append p (car x)) (cdr x)))
          (import-set->alist s)))
    (('rename s (olds news) ...)
     (let ((a (import-set->alist s)))
       (for-each (lambda (o)
                   (unless (assq o a)
                     (lib-error "rename: ~a is not exported" o)))
                 olds)
       (map (lambda (x)
              (let ((i (list-index (lambda (o) (eq? o (car x))) olds)))
                (if i (cons (list-ref news i) (cdr x)) x)))
            a)))
    ((? list? name)
     (hash-map->list cons (lib-exports (load-library name))))
    (else (lib-error "bad import set ~a" set))))

(define (do-import! env sets)
  (for-each
   (lambda (set)
     (for-each (lambda (p)
                 (let ((old (env-ref env (car p))))
                   (when (and old (not (same-binding? old (cdr p))))
                     (lib-error "~a is imported twice with different bindings"
                                (car p))))
                 (env-set! env (car p) (cdr p)))
               (import-set->alist set)))
   sets))

;; ---------------------------------------------------------------------------
;; Inline rules (laco extension)
;; ---------------------------------------------------------------------------

;; A library may declare, for procedures it defines,
;;   (laco-inline (name kind op) ...)
;; so that calls are compiled to laco's binary primitive `op' instead of a
;; call of the (variadic) procedure; the procedure itself is still used when
;; it is passed as a value.  Kinds:
;;   (name fold op identity)  (+ a b c) => (op (op a b) c); () => identity
;;   (name minus op identity) as fold, but (- a) => (op identity a)
;;   (name chain op)          (< a b c) => (and (op a b) (op b c)), each
;;                            argument evaluated once
;;   (name direct op n)       exactly n arguments => (op args ...)
(define *inline-rules* (make-hash-table)) ; global name -> rule

(define (inline-call rule args)
  (match rule
    (('fold op id)
     (cond
      ((null? args) id)
      ((null? (cdr args)) (car args))
      (else (fold (lambda (a acc) `(,op ,acc ,a)) (car args) (cdr args)))))
    (('minus op id)
     (cond
      ((null? args) #f)
      ((null? (cdr args)) `(,op ,id ,(car args)))
      (else (fold (lambda (a acc) `(,op ,acc ,a)) (car args) (cdr args)))))
    (('chain op)
     (cond
      ((< (length args) 2) #f)
      ((= (length args) 2) `(,op ,@args))
      (else
       (let ((ts (map (lambda (_) (gensym "chain.")) args)))
         `(let ,(map list ts args)
            ,(let loop ((pairs (map (lambda (a b) `(,op ,a ,b))
                                    (drop-right ts 1) (cdr ts))))
               (if (null? (cdr pairs))
                   (car pairs)
                   `(if ,(car pairs) ,(loop (cdr pairs)) #f))))))))
    (('direct op n)
     (and (= n (length args)) `(,op ,@args)))
    (else #f)))

;; ---------------------------------------------------------------------------
;; Resolution
;; ---------------------------------------------------------------------------

;; Locals: alist name -> renamed symbol, or name -> macro binding.

(define rename-counter 0)
(define (local-name s locals)
  ;; Rename locals that shadow core names, `@`-prefixed globals, or an
  ;; enclosing local of the same name (ensuring distinct lexical bindings
  ;; have distinct symbols for R7RS literal-identity comparison).
  (if (or (core-name? s)
          (string-prefix? "@" (symbol->string s))
          (assq s locals))
      (begin
        (set! rename-counter (+ 1 rename-counter))
        (string->symbol (format #f "~a%~a" s rename-counter)))
      s))

(define (bind-locals syms locals)
  (fold (lambda (s l) (acons s (local-name s l) l)) locals syms))

;; identifier -> binding, or a symbol for a local variable, or #f
(define (lookup s env locals)
  (cond
   ((assq s locals) => cdr)
   ((hash-ref *aliases* s) => identity)
   ((env-ref env s) => identity)
   ;; laco's keywords and primitives are always reachable, so that macro
   ;; templates of built-in libraries keep working where they are used
   ((core-name? s) (core-binding s))
   (else #f)))

;; the core keyword an identifier stands for, or #f
(define (keyword-of s env locals)
  (and (symbol? s)
       (let ((b (lookup s env locals)))
         (and (binding? b) (eq? (binding-kind b) 'core)
              (memq (binding-value b) *core-syntax*)
              (binding-value b)))))

(define (macro-of s env locals)
  (and (symbol? s)
       (let ((b (lookup s env locals)))
         (and (binding? b) (eq? (binding-kind b) 'macro) b))))

;; Resolve a pattern keyword identifier in `%match-compile', handling both
;; direct source spellings and hygienic `@@N' macro aliases.
(define (match-kw-of s env locals)
  (and (symbol? s)
       (let ((b (lookup s env locals)))
         (cond
          ((and (binding? b) (eq? (binding-kind b) 'core)
                (memq (binding-value b)
                      '(else => _ ... quote quasiquote unquote unquote-splicing not)))
           (binding-value b))
          ((symbol? b) #f) ; shadowed by a local variable
          ((memq (fresh-orig s) '(? and or ___))
           (fresh-orig s))
          ((and (binding? b) (same-binding? b (env-ref env 'and))) 'and)
          ((and (binding? b) (same-binding? b (env-ref env 'or))) 'or)
          (else #f)))))

(define (resolve-id s env locals)
  (let ((b (lookup s env locals)))
    (cond
     ((symbol? b) b)
     ((not b) (lib-error "unbound identifier ~a" s))
     (else
      (case (binding-kind b)
        ((var) (binding-value b))
        ((core)
         ;; constructors as values: (map list a b), (apply vector xs)
         (case (binding-value b)
           ((list) '(lambda args args))
           ((cons) '(lambda (a d) (cons a d)))
           ((vector) '(lambda args (list->vector args)))
           (else (binding-value b))))
        ((macro) (lib-error "syntax ~a used as a variable" s)))))))

;; Normalize a macro spec whose `syntax-rules` head may be a hygienic alias
;; introduced by a macro-defining macro.
(define (parse-lib-macro-spec spec env locals)
  (if (and (pair? spec)
           (eq? (keyword-of (car spec) env locals) 'syntax-rules))
      (parse-macro-spec (cons 'syntax-rules (cdr spec)) identity)
      (lib-error "bad syntax-rules spec: ~a" spec)))

(define (bind-local-macros k names specs env locals)
  (let ((l2 (fold (lambda (n s l)
                    (acons n (macro-binding
                              (parse-lib-macro-spec s env locals) env
                              (if (eq? k 'letrec-syntax) '() locals))
                           l))
                  locals names specs)))
    ;; letrec-syntax: the macros see each other
    (when (eq? k 'letrec-syntax)
      (for-each (lambda (n)
                  (let ((b (assq-ref l2 n)))
                    (set-cdr! (assq n l2)
                              (macro-binding (binding-value b) env l2))))
                names))
    l2))

;; Expand one macro use; template identifiers become aliases bound in the
;; macro's definition environment, and literals match by lexical binding
;; identity (R7RS 4.3.2).
(define fresh-template-counter 0)
(define (expand-macro b form use-env use-locals)
  (let* ((def-env (binding-env b))
         (def-locals (binding-locals b))
         (lit-match?
          (lambda (pat expr)
            (and (symbol? expr)
                 (let ((b1 (lookup pat def-env def-locals))
                       (b2 (lookup expr use-env use-locals)))
                   (cond
                    ((and (not b1) (not b2))
                     (eq? (fresh-orig pat) (fresh-orig expr)))
                    ((and b1 b2)
                     (same-binding? b1 b2))
                    (else #f))))))
         (out (parameterize ((current-literal-match? lit-match?)
                             (current-expand-in-library? #t)
                             (current-core-keyword?
                              (lambda (s kw)
                                (eq? (keyword-of s def-env def-locals) kw))))
                ((binding-value b) (cdr form))))
         (fresh '()))
    (define (fresh-sym s)
      (or (assq-ref fresh s)
          (begin
            (set! fresh-template-counter (+ 1 fresh-template-counter))
            (let ((g (string->symbol (format #f "~a$~a" s fresh-template-counter))))
              (hash-set! *fresh-orig* g (fresh-orig s))
              (set! fresh (cons (cons s g) fresh))
              g))))
    (aliasize out def-env def-locals fresh-sym)))

(define (aliasize-qq x depth env locals fresh-sym)
  (match x
    (('unquote e)
     (list 'unquote
           (if (= depth 1)
               (aliasize e env locals fresh-sym)
               (aliasize-qq e (- depth 1) env locals fresh-sym))))
    (('unquote-splicing e)
     (list 'unquote-splicing
           (if (= depth 1)
               (aliasize e env locals fresh-sym)
               (aliasize-qq e (- depth 1) env locals fresh-sym))))
    (('quasiquote e)
     (list 'quasiquote (aliasize-qq e (+ depth 1) env locals fresh-sym)))
    ((a . d)
     (cons (aliasize-qq a depth env locals fresh-sym)
           (aliasize-qq d depth env locals fresh-sym)))
    ((? vector? v)
     (list->vector (map (lambda (e) (aliasize-qq e depth env locals fresh-sym))
                        (vector->list v))))
    (else x)))

(define (aliasize x env locals fresh-sym)
  (match x
    (('%%toplevel-ref (? symbol? s))
     (let ((b (lookup s env locals)))
       (cond
        ((symbol? b) b) ; a local variable of the definition site
        ((not b) (fresh-sym s))
        (else (make-alias b)))))
    ((head d)
     (=> fail)
     (let ((kw (match head
                 (('%%toplevel-ref (? symbol? s)) (keyword-of s env locals))
                 ((? symbol? s) (keyword-of s env locals))
                 (else #f))))
       (case kw
         ((quote)
          (list (aliasize head env locals fresh-sym) d))
         ((quasiquote)
          (list (aliasize head env locals fresh-sym)
                (aliasize-qq d 1 env locals fresh-sym)))
         (else (fail)))))
    ((a . d) (cons (aliasize a env locals fresh-sym)
                   (aliasize d env locals fresh-sym)))
    ((? vector? v) (list->vector (map (lambda (e) (aliasize e env locals fresh-sym))
                                      (vector->list v))))
    (else x)))

;; formals -> (values parameter-symbols rebuilt-formals-with-new-names)
(define (formals-ids formals)
  (match formals
    (() '())
    ((? symbol? s) (list s))
    (((? keyword? _) . rest) (formals-ids rest))
    (((? symbol? s) . rest) (cons s (formals-ids rest)))
    ((((? symbol? s) default) . rest) (cons s (formals-ids rest)))
    (else (lib-error "bad formals ~a" formals))))

(define (rename-formals formals locals env)
  (match formals
    (() '())
    ((? symbol? s) (assq-ref locals s))
    (((? keyword? k) . rest) (cons k (rename-formals rest locals env)))
    (((? symbol? s) . rest) (cons (assq-ref locals s)
                                  (rename-formals rest locals env)))
    ((((? symbol? s) default) . rest)
     (cons (list (assq-ref locals s) (rx default env locals))
           (rename-formals rest locals env)))))

;; expression
(define (rx x env locals)
  (cond
   ((symbol? x) (resolve-id x env locals))
   ((pair? x)
    (let ((head (car x)))
      (cond
       ((macro-of head env locals)
        => (lambda (b) (rx (expand-macro b x env locals) env locals)))
       ((and (eq? head 'cond-expand) (not (assq 'cond-expand locals)))
        (let ((body (cond-expand-select (cdr x))))
          (cond ((null? body) #f)
                ((null? (cdr body)) (rx (car body) env locals))
                (else `(begin ,@(map (lambda (e) (rx e env locals)) body))))))
       ((keyword-of head env locals)
        => (lambda (k) (rx-special k x env locals)))
       (else
        (let ((call (map-improper (lambda (e) (rx e env locals)) x)))
          (or (and (symbol? (car call)) (list? call)
                   (hash-ref *inline-rules* (car call))
                   (inline-call (hash-ref *inline-rules* (car call)) (cdr call)))
              call))))))
   ((vector? x) x) ; self-evaluating in R7RS
   (else x)))

(define (map-improper f l)
  (cond
   ((null? l) '())
   ((pair? l) (cons (f (car l)) (map-improper f (cdr l))))
   (else (f l))))

(define (rx-special k x env locals)
  (define (r e) (rx e env locals))
  (match (cons k (cdr x))
    (('quote d) `(quote ,d))
    (('quasiquote d) (list 'quasiquote (rx-qq d 1 env locals)))
    (((or 'unquote 'unquote-splicing) . _)
     (lib-error "~a outside quasiquote" k))
    (((and kw (or 'lambda 'lambda*)) formals body ...)
     (let ((l2 (bind-locals (formals-ids formals) locals)))
       `(,kw ,(rename-formals formals l2 env) ,@(rx-body body env l2))))
    (('set! v e)
     `(set! ,(resolve-id v env locals) ,(r e)))
    (('if . es) `(if ,@(map r es)))
    (('begin . es) `(begin ,@(map r es)))
    (('%match-compile expr clauses ...)
     (compile-match expr clauses
                    (lambda (e l) (rx e env l))
                    (lambda (bs l) (rx-body bs env l))
                    bind-locals
                    (lambda (s) (match-kw-of s env locals))
                    locals
                    lib-error))
    (('let (? symbol? name) ((vs es) ...) body ...)
     (let* ((l1 (bind-locals (list name) locals))
            (l2 (bind-locals vs l1)))
       `(let ,(assq-ref l1 name)
          ,(map (lambda (v e) (list (assq-ref l2 v) (r e))) vs es)
          ,@(rx-body body env l2))))
    (('let ((vs es) ...) body ...)
     (let ((l2 (bind-locals vs locals)))
       `(let ,(map (lambda (v e) (list (assq-ref l2 v) (r e))) vs es)
          ,@(rx-body body env l2))))
    (((and kw (or 'letrec 'letrec*)) ((vs es) ...) body ...)
     (let ((l2 (bind-locals vs locals)))
       `(,kw ,(map (lambda (v e) (list (assq-ref l2 v) (rx e env l2))) vs es)
             ,@(rx-body body env l2))))
    (((or 'let-syntax 'letrec-syntax) ((names specs) ...) body ...)
     (let* ((l2 (bind-local-macros k names specs env locals))
            (expanded (rx-body body env l2)))
       (cond
        ((null? expanded) #f)
        ((and (null? (cdr expanded))
              (not (and (pair? (car expanded))
                        (memq (caar expanded) '(define define*)))))
         (car expanded))
        ((any (lambda (f) (and (pair? f) (memq (car f) '(define define*))))
              expanded)
         `(let () ,@expanded))
        (else `(begin ,@expanded)))))
    (((or 'define 'define* 'define-learn 'define-syntax 'define-record-type) . _)
     (lib-error "definition in expression context: ~a" x))
    (((or 'cons 'list 'vector) . es) `(,k ,@(map r es)))
    (('syntax-rules . _) (lib-error "syntax-rules outside define-syntax"))
    (((or 'else '=> '_ '...) . _) (lib-error "misplaced ~a" k))
    (else (lib-error "bad ~a form: ~a" k x))))

(define (rx-qq d depth env locals)
  (match d
    (('unquote e)
     (list 'unquote
           (if (= depth 1) (rx e env locals) (rx-qq e (- depth 1) env locals))))
    (('unquote-splicing e)
     (list 'unquote-splicing
           (if (= depth 1) (rx e env locals) (rx-qq e (- depth 1) env locals))))
    (('quasiquote e) (list 'quasiquote (rx-qq e (+ depth 1) env locals)))
    ((a . b) (cons (rx-qq a depth env locals) (rx-qq b depth env locals)))
    (else d)))

;; Head form of a body item after macro expansion, begin splicing, and
;; let-syntax / letrec-syntax splicing (R7RS 4.3.1 / 5.3).
;; -> list of (form . locals)
(define (expand-heads forms env locals)
  (append-map
   (lambda (f)
     (let lp ((f f) (l locals))
       (cond
        ((and (pair? f) (macro-of (car f) env l))
         => (lambda (b) (lp (expand-macro b f env l) l)))
        ((and (pair? f) (eq? (keyword-of (car f) env l) 'begin))
         (expand-heads (cdr f) env l))
        ((and (pair? f) (memq (keyword-of (car f) env l) '(let-syntax letrec-syntax)))
         (match f
           ((kw ((names specs) ...) body ...)
            (let ((l2 (bind-local-macros (keyword-of kw env l) names specs env l)))
              (expand-heads body env l2)))
           (else (lib-error "bad ~a form: ~a" (car f) f))))
        ((and (pair? f) (eq? (car f) 'cond-expand) (not (assq 'cond-expand l)))
         (expand-heads (cond-expand-select (cdr f)) env l))
        (else (list (cons f l))))))
   forms))

(define (define-target f env locals)
  ;; -> (name . rest) for (define name e) / (define (name . formals) ...)
  (match f
    (((? (lambda (s) (memq (keyword-of s env locals) '(define define*))))
      ((? symbol? name) . formals) . body)
     (list name))
    (((? (lambda (s) (memq (keyword-of s env locals) '(define define*))))
      (? symbol? name) . _)
     (list name))
    (else #f)))

;; A lambda body: internal definitions (also from macros and spliced
;; let-syntax/letrec-syntax) and expressions.
(define (rx-body forms env locals)
  (let* ((items
          (let lp ((xs (expand-heads forms env locals))
                   (cur-macros '())
                   (out '()))
            (if (null? xs)
                (reverse out)
                (let* ((f (caar xs))
                       (l (append cur-macros (cdar xs))))
                  (cond
                   ((and (pair? f) (macro-of (car f) env l))
                    => (lambda (b)
                         (lp (append (expand-heads (list (expand-macro b f env l))
                                                   env l)
                                     (cdr xs))
                             cur-macros out)))
                   ((and (pair? f) (eq? (keyword-of (car f) env l) 'define-syntax))
                    (match f
                      ((_ name spec)
                       (let ((b (macro-binding
                                 (parse-lib-macro-spec spec env l) env l)))
                         (lp (cdr xs) (acons name b cur-macros) out)))
                      (else (lib-error "bad define-syntax ~a" f))))
                   (else
                    (lp (cdr xs) cur-macros (cons (cons f l) out))))))))
         (names (append-map (lambda (item)
                              (or (define-target (car item) env (cdr item)) '()))
                            items))
         (var-bindings (take (bind-locals names locals) (length names))))
    (map (lambda (item)
           (let* ((f (car item))
                  (l (append var-bindings (cdr item))))
             (if (define-target f env l)
                 (rx-define f env l (lambda (n) (assq-ref var-bindings n)))
                 (rx f env l))))
         items)))

;; (define name e) / (define (name . formals) body ...): name -> new-name
(define (rx-define f env locals name->new)
  (match f
    ((kw ((? symbol? name) . formals) . body)
     (let* ((k (keyword-of kw env locals))
            (l2 (bind-locals (formals-ids formals) locals)))
       `(,k (,(name->new name) . ,(rename-formals formals l2 env))
            ,@(rx-body body env l2))))
    ((kw (? symbol? name))
     `(,(keyword-of kw env locals) ,(name->new name)))
    ((kw (? symbol? name) e)
     `(,(keyword-of kw env locals) ,(name->new name) ,(rx e env locals)))
    (else (lib-error "bad definition ~a" f))))

;; ---------------------------------------------------------------------------
;; Top level of a library or of the program
;; ---------------------------------------------------------------------------

(define (global-name tag s)
  (string->symbol (format #f "@~a/~a" tag s)))

;; Process top-level forms in env; definitions become globals "@tag/name".
(define (process-toplevel forms env tag dir)
  ;; pass 1: expand heads, register definitions and macros in order
  ;; Each item is (form . locals) so spliced let-syntax/letrec-syntax scopes
  ;; stay attached to their enclosed forms through pass 2.
  (define items
    (let lp ((fs (map (lambda (f) (cons f '())) forms)) (out '()))
      (if (null? fs)
          (reverse out)
          (let* ((f (caar fs))
                 (l (cdar fs))
                 (rest (cdr fs)))
            (cond
             ((and (pair? f) (macro-of (car f) env l))
              => (lambda (b)
                   (lp (cons (cons (expand-macro b f env l) l) rest) out)))
             ((and (pair? f) (eq? (keyword-of (car f) env l) 'begin))
              (lp (append (map (lambda (e) (cons e l)) (cdr f)) rest) out))
             ((and (pair? f) (memq (keyword-of (car f) env l)
                                   '(let-syntax letrec-syntax)))
              (match f
                ((kw ((names specs) ...) body ...)
                 (let ((l2 (bind-local-macros (keyword-of kw env l)
                                              names specs env l)))
                   (lp (append (map (lambda (e) (cons e l2)) body) rest) out)))
                (else (lib-error "bad ~a form: ~a" (car f) f))))
             ((and (pair? f) (memq (car f) '(include include-ci)))
              (lp (append (map (lambda (e) (cons e l))
                               (read-includes (cdr f) dir))
                          rest)
                  out))
             ((and (pair? f) (eq? (car f) 'cond-expand))
              (lp (append (map (lambda (e) (cons e l))
                               (cond-expand-select (cdr f)))
                          rest)
                  out))
             ((and (pair? f) (eq? (car f) 'import))
              (lib-error "import must come first: ~a" f))
             ((and (pair? f) (eq? (keyword-of (car f) env l) 'define-syntax))
              (match f
                ((_ (? symbol? name) spec)
                 (env-set! env name
                           (macro-binding (parse-lib-macro-spec spec env l) env l))
                 (lp rest out))
                (else (lib-error "bad define-syntax ~a" f))))
             ((and (pair? f) (eq? (keyword-of (car f) env l) 'define-learn))
              (match f
                ((_ (? symbol? name) spec)
                 (let ((old (env-ref env name)))
                   (when (and old (eq? (binding-kind old) 'var)
                              (eq? (binding-value old) (global-name tag name)))
                     (lib-error "~a is defined twice" name)))
                 (let ((idx (learn-declare! spec))
                       (def-id (make-alias (core-binding 'define)))
                       (ref-id (make-alias (core-binding '%learn-ref))))
                   (env-set! env name (var-binding (global-name tag name)))
                   (lp rest (cons (cons `(,def-id ,name (,ref-id ,idx)) l) out))))
                (else (lib-error "bad define-learn ~a" f))))
             ((define-target f env l)
              => (lambda (n)
                   (let ((old (env-ref env (car n))))
                     (when (and old (eq? (binding-kind old) 'var)
                                (eq? (binding-value old) (global-name tag (car n))))
                       (lib-error "~a is defined twice" (car n))))
                   (env-set! env (car n) (var-binding (global-name tag (car n))))
                   (lp rest (cons (cons f l) out))))
             (else (lp rest (cons (cons f l) out))))))))
  ;; pass 2: resolve
  (for-each
   (lambda (item)
     (let ((f (car item))
           (l (cdr item)))
       (emit!
        (if (define-target f env l)
            (rx-define f env l (lambda (n) (global-name tag n)))
            (rx f env l)))))
   items))

(define (read-includes files dir)
  (append-map (lambda (f)
                (read-file (if (absolute-file-name? f)
                               f
                               (string-append dir "/" f))))
              files))

;; (define-library name decl ...) -> lib
(define (process-library form dir)
  (match form
    (('define-library name decls ...)
     (parameterize ((current-library-name name))
       (check-library-tier! name form)
       (let ((env (make-env))
             (exports '())
             (inlines '())
             (body '()))
         (let lp ((ds decls))
           (unless (null? ds)
             (match (car ds)
               (('export specs ...)
                (set! exports (append exports specs)))
               (('import sets ...)
                (do-import! env sets))
               (('begin forms ...)
                (set! body (append body forms)))
               (((or 'include 'include-ci) files ...)
                (set! body (append body (read-includes files dir))))
               (('include-library-declarations files ...)
                (lp (read-includes files dir)))
               (('cond-expand clauses ...)
                (lp (cond-expand-select clauses)))
               (('laco-inline rules ...)
                (set! inlines (append inlines rules)))
               (('laco-tier _ ...)
                #t)
               (('laco-category _ ...)
                #t)
               (else (lib-error "bad library declaration ~a" (car ds))))
             (lp (cdr ds))))
         ;; inline rules first: they apply inside the library too
         (for-each
          (lambda (r)
            (match r
              (((? symbol? n) kind op . more)
               (hash-set! *inline-rules* (global-name (lib-tag name) n)
                          (cons* kind op more)))
              (else (lib-error "bad laco-inline rule ~a" r))))
          inlines)
         (process-toplevel body env (lib-tag name) dir)
         (let ((ex (make-env)))
           (for-each
            (lambda (spec)
              (let-values (((in out) (match spec
                                       (('rename a b) (values a b))
                                       ((? symbol? s) (values s s))
                                       (else (lib-error "bad export ~a" spec)))))
                (let ((b (env-ref env in)))
                  (unless b (lib-error "exported ~a is not defined" in))
                  (env-set! ex out b))))
            exports)
           (make-lib name ex)))))
    (else (lib-error "bad define-library ~a" form))))

;; ---------------------------------------------------------------------------
;; Program
;; ---------------------------------------------------------------------------

(define (uses-libraries? exprs)
  (any (lambda (e)
         (and (pair? e) (memq (car e) '(import define-library))))
       exprs))

;; Program forms (top-level imports, define-library forms, body) -> the
;; flat program (list of forms) for the parser.
(define (expand-program exprs filename)
  (set! *output* '())
  (hash-clear! *libraries*)
  (hash-clear! *aliases*)
  (hash-clear! *fresh-orig*)
  (hash-clear! *inline-rules*)
  (parameterize ((program-dir (dirname filename))
                 (current-library-name 'main))
    ;; libraries defined in the program file itself
    (for-each (lambda (e)
                (match e
                  (('define-library name . _)
                   (hash-set! *libraries* name 'loading)
                   (hash-set! *libraries* name
                              (process-library e (program-dir))))
                  (else #f)))
              exprs)
    (let* ((rest (remove (lambda (e) (and (pair? e) (eq? (car e) 'define-library)))
                         exprs))
           (imports (take-while (lambda (e) (and (pair? e) (eq? (car e) 'import)))
                                rest))
           (body (drop-while (lambda (e) (and (pair? e) (eq? (car e) 'import)))
                             rest))
           (env (make-env)))
      (for-each (lambda (i) (do-import! env (cdr i))) imports)
      (process-toplevel body env "main" (program-dir))
      (reverse *output*))))
