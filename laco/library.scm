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
          define-learn
          set! if cond case and or when unless let let* letrec letrec* begin
          do define-syntax let-syntax letrec-syntax syntax-rules else => _ ...
          cons list vector define-record-type))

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
    ((boom learn)         (full kernel) boom)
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
    ((srfi 144)           (full)        float)))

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

(define (same-binding? a b)
  (or (eq? a b)
      (and (memq (binding-kind a) '(var core))
           (eq? (binding-kind a) (binding-kind b))
           (eq? (binding-value a) (binding-value b)))))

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
            (and ,@(map (lambda (a b) `(,op ,a ,b))
                        (drop-right ts 1) (cdr ts))))))))
    (('direct op n)
     (and (= n (length args)) `(,op ,@args)))
    (else #f)))

;; ---------------------------------------------------------------------------
;; Resolution
;; ---------------------------------------------------------------------------

;; Locals: alist name -> renamed symbol, or name -> macro binding.

(define rename-counter 0)
(define (local-name s)
  ;; the parser recognizes keywords and primitives by name: rename such
  ;; locals; keep the others (readable output)
  (if (or (core-name? s) (string-prefix? "@" (symbol->string s)))
      (begin
        (set! rename-counter (+ 1 rename-counter))
        (string->symbol (format #f "~a%~a" s rename-counter)))
      s))

(define (bind-locals syms locals)
  (fold (lambda (s l) (acons s (local-name s) l)) locals syms))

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

;; Expand one macro use; template identifiers become aliases bound in the
;; macro's definition environment.  Unbound template identifiers (such as
;; binder names passed to helper macros, e.g. SRFI-26 cut/cute) get one fresh
;; symbol per expansion so distinct steps never collide; any real unbound
;; reference is still caught by `resolve-id'.
(define fresh-template-counter 0)
(define (expand-macro b form)
  (let ((out ((binding-value b) (cdr form)))
        (fresh '()))
    (define (fresh-sym s)
      (or (assq-ref fresh s)
          (begin
            (set! fresh-template-counter (+ 1 fresh-template-counter))
            (let ((g (string->symbol (format #f "~a$~a" s fresh-template-counter))))
              (set! fresh (cons (cons s g) fresh))
              g))))
    (aliasize out (binding-env b) (binding-locals b) fresh-sym)))

(define (aliasize x env locals fresh-sym)
  (match x
    (('%%toplevel-ref (? symbol? s))
     (let ((b (lookup s env locals)))
       (cond
        ((symbol? b) b) ; a local variable of the definition site
        ((not b) (fresh-sym s))
        (else (make-alias b)))))
    (('quote _) x)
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
        => (lambda (b) (rx (expand-macro b x) env locals)))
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

(define (else? s env locals)
  (and (symbol? s) (not (assq s locals))
       (or (eq? s 'else) (eq? (keyword-of s env locals) 'else))))

(define (arrow? s env locals)
  (and (symbol? s) (not (assq s locals))
       (or (eq? s '=>) (eq? (keyword-of s env locals) '=>))))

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
    (('and . es) `(and ,@(map r es)))
    (('or . es) `(or ,@(map r es)))
    (('when t . es) `(when ,(r t) ,@(rx-body es env locals)))
    (('unless t . es) `(unless ,(r t) ,@(rx-body es env locals)))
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
    (('let* ((vs es) ...) body ...)
     (let lp ((vs vs) (es es) (l locals) (out '()))
       (if (null? vs)
           `(let* ,(reverse out) ,@(rx-body body env l))
           (let ((l2 (bind-locals (list (car vs)) l)))
             (lp (cdr vs) (cdr es) l2
                 (cons (list (assq-ref l2 (car vs)) (rx (car es) env l))
                       out))))))
    (((and kw (or 'letrec 'letrec*)) ((vs es) ...) body ...)
     (let ((l2 (bind-locals vs locals)))
       `(,kw ,(map (lambda (v e) (list (assq-ref l2 v) (rx e env l2))) vs es)
             ,@(rx-body body env l2))))
    (('do ((vs inits steps ...) ...) (test res ...) body ...)
     (let ((l2 (bind-locals vs locals)))
       `(do ,(map (lambda (v i s)
                    `(,(assq-ref l2 v) ,(r i) ,@(map (lambda (e) (rx e env l2)) s)))
                  vs inits steps)
            (,(rx test env l2) ,@(map (lambda (e) (rx e env l2)) res))
          ,@(map (lambda (e) (rx e env l2)) body))))
    (('cond clauses ...)
     `(cond
       ,@(map (lambda (c)
                (match c
                  (((? (lambda (s) (else? s env locals))) es ...)
                   `(else ,@(map r es)))
                  ((t (? (lambda (s) (arrow? s env locals))) f)
                   `(,(r t) => ,(r f)))
                  ((t es ...) `(,(r t) ,@(map r es)))
                  (else (lib-error "bad cond clause ~a" c))))
              clauses)))
    (('case key clauses ...)
     `(case ,(r key)
        ,@(map (lambda (c)
                 (match c
                   (((? (lambda (s) (else? s env locals)))
                     (? (lambda (s) (arrow? s env locals))) f)
                    `(else => ,(r f)))
                   (((? (lambda (s) (else? s env locals))) es ...)
                    `(else ,@(map r es)))
                   (((ds ...) (? (lambda (s) (arrow? s env locals))) f)
                    `(,ds => ,(r f)))
                   (((ds ...) es ...) `(,ds ,@(map r es)))
                   (else (lib-error "bad case clause ~a" c))))
               clauses)))
    (((or 'let-syntax 'letrec-syntax) ((names specs) ...) body ...)
     (let ((l2 (fold (lambda (n s l)
                       (acons n (macro-binding
                                 (parse-macro-spec s identity) env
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
       `(let () ,@(rx-body body env l2))))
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

;; Head form of a body item after macro expansion and begin splicing.
;; -> list of forms
(define (expand-heads forms env locals)
  (append-map
   (lambda (f)
     (let lp ((f f))
       (cond
        ((and (pair? f) (macro-of (car f) env locals))
         => (lambda (b) (lp (expand-macro b f))))
        ((and (pair? f) (eq? (keyword-of (car f) env locals) 'begin))
         (expand-heads (cdr f) env locals))
        ((and (pair? f) (eq? (car f) 'cond-expand) (not (assq 'cond-expand locals)))
         (expand-heads (cond-expand-select (cdr f)) env locals))
        (else (list f)))))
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

;; A lambda body: internal definitions (also from macros) and expressions.
(define (rx-body forms env locals)
  (let* ((fs (expand-heads forms env locals))
         ;; local macros first, in order
         (locals
          (fold (lambda (f l)
                  (if (and (pair? f)
                           (eq? (keyword-of (car f) env l) 'define-syntax))
                      (match f
                        ((_ name spec)
                         (acons name (macro-binding (parse-macro-spec spec identity)
                                                    env l)
                                l)))
                      l))
                locals fs))
         (fs (remove (lambda (f)
                       (and (pair? f)
                            (eq? (keyword-of (car f) env locals) 'define-syntax)))
                     fs))
         (names (append-map (lambda (f) (or (define-target f env locals) '()))
                            fs))
         (l2 (bind-locals names locals)))
    (map (lambda (f)
           (if (define-target f env l2)
               (rx-define f env l2 (lambda (n) (assq-ref l2 n)))
               (rx f env l2)))
         fs)))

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
  (define items
    (let lp ((fs forms) (out '()))
      (if (null? fs)
          (reverse out)
          (let ((f (car fs)))
            (cond
             ((and (pair? f) (macro-of (car f) env '()))
              => (lambda (b) (lp (cons (expand-macro b f) (cdr fs)) out)))
             ((and (pair? f) (eq? (keyword-of (car f) env '()) 'begin))
              (lp (append (cdr f) (cdr fs)) out))
             ((and (pair? f) (memq (car f) '(include include-ci)))
              (lp (append (read-includes (cdr f) dir) (cdr fs)) out))
             ((and (pair? f) (eq? (car f) 'cond-expand))
              (lp (append (cond-expand-select (cdr f)) (cdr fs)) out))
             ((and (pair? f) (eq? (car f) 'import))
              (lib-error "import must come first: ~a" f))
             ((and (pair? f) (eq? (keyword-of (car f) env '()) 'define-syntax))
              (match f
                ((_ (? symbol? name) spec)
                 (env-set! env name
                           (macro-binding (parse-macro-spec spec identity) env '()))
                 (lp (cdr fs) out))
                (else (lib-error "bad define-syntax ~a" f))))
             ((and (pair? f) (eq? (keyword-of (car f) env '()) 'define-learn))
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
                   (lp (cdr fs) (cons `(,def-id ,name (,ref-id ,idx)) out))))
                (else (lib-error "bad define-learn ~a" f))))
             ((define-target f env '())
              => (lambda (n)
                   (let ((old (env-ref env (car n))))
                     (when (and old (eq? (binding-kind old) 'var)
                                (eq? (binding-value old) (global-name tag (car n))))
                       (lib-error "~a is defined twice" (car n))))
                   (env-set! env (car n) (var-binding (global-name tag (car n))))
                   (lp (cdr fs) (cons f out))))
             (else (lp (cdr fs) (cons f out))))))))
  ;; pass 2: resolve
  (for-each
   (lambda (f)
     (emit!
      (if (define-target f env '())
          (rx-define f env '() (lambda (n) (global-name tag n)))
          (rx f env '()))))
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
