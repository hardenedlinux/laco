;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2026
;;      "Mu Lei" known as "NalaGinrut" <mulei@gnu.org>
;;  Laco is free software: you can redistribute it and/or modify
;;  it under the terms of the GNU General Public License published
;;  by the Free Software Foundation, either version 3 of the License,
;;  or (at your option) any later version.
;;
;;  Laco is distributed in the hope that it will be useful, but WITHOUT
;;  ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
;;  or FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public
;;  License for more details.
;;
;;  You should have received a copy of the GNU General Public License
;;  along with this program. If not, see <http://www.gnu.org/licenses/>.

;; Compile-time decision-tree pattern compiler for `(laco match)'.
;;
;; Why compile patterns into a decision tree at expansion time:
;;   1. Shared-prefix factoring: adjacent clauses that match common S-expr
;;      prefixes (e.g. multiple `(verdict (status attack) ...)' rules) test
;;      each shared `pair?', tag symbol (`eq?'), and uniform sub-structure
;;      only ONCE, turning O(clauses * depth) linear probing into a single
;;      compact tree with zero auxiliary `next' functions for common prefixes.
;;   2. Single-pass test-and-bind with deferred accessors: `car'/`cdr'/
;;      `vector-ref' expressions that are only referenced once (atoms, `null?',
;;      single-arg predicates, plain variable bindings) are emitted inline
;;      without allocating temporary `let' stack slots; wildcards (`_') emit
;;      zero accessor instructions.
;;   3. Strict Scheme order preservation: grouping only merges contiguous
;;      runs of mutually exclusive constructors/constants and uniform pure
;;      columns (never reordering across predicates, `or', `not', `...', or
;;      wildcards), so side effects and `(=> fail)' backtracking remain 100%
;;      faithful to top-to-bottom `match' semantics.
;;   4. Pairs directly with `laco/sasm-opt.scm' (Pop-Slide Tail-Block Merging):
;;      simple fallback clauses (e.g. `(else 'fallback)') are inlined as leaf
;;      tail expressions and collapsed by the backend into a single shared
;;      tail block per function with 1-byte `pop' slides.

(define-module (laco match-compile)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:export (compile-match))

(define *mc-counter* 0)
(define (fresh-mc prefix)
  (set! *mc-counter* (+ *mc-counter* 1))
  (string->symbol (format #f "mc-~a-~a" prefix *mc-counter*)))

;; ---------------------------------------------------------------------------
;; Pattern AST
;; ---------------------------------------------------------------------------
;;   (wild)
;;   (var sym)
;;   (null)
;;   (atom val)             -- symbol / #t / #f (O(1) eq?)
;;   (lit val)              -- number / char / string / compound datum (equal?)
;;   (pair p1 p2)
;;   (vec (p1 ... pk))
;;   (pred expr subpats)    -- (? pred pat ...)
;;   (and p1 p2)
;;   (or (p1 ... pk))
;;   (not p)
;;   (rep p)                -- (p ...) / (p ___)

(define (parse-pat form kw-of)
  (define (kw? x k) (and (symbol? x) (eq? (kw-of x) k)))
  (cond
   ((kw? form '_) '(wild))
   ((null? form) '(null))
   ((boolean? form) `(atom ,form))
   ((symbol? form) `(var ,form))
   ((vector? form)
    `(vec ,(map (lambda (p) (parse-pat p kw-of)) (vector->list form))))
   ((pair? form)
    (let ((hd (car form)) (tl (cdr form)))
      (cond
       ((and (kw? hd 'quote) (pair? tl) (null? (cdr tl)))
        (let ((d (car tl)))
          (cond
           ((null? d) '(null))
           ((or (symbol? d) (boolean? d)) `(atom ,d))
           (else `(lit ,d)))))
       ((and (kw? hd 'quasiquote) (pair? tl) (null? (cdr tl)))
        (parse-qq (car tl) kw-of))
       ((and (kw? hd '?) (pair? tl))
        `(pred ,(car tl) ,(map (lambda (p) (parse-pat p kw-of)) (cdr tl))))
       ((kw? hd 'and)
        (parse-and-list tl kw-of))
       ((kw? hd 'or)
        `(or ,(map (lambda (p) (parse-pat p kw-of)) tl)))
       ((and (kw? hd 'not) (pair? tl) (null? (cdr tl)))
        `(not ,(parse-pat (car tl) kw-of)))
       ((and (pair? tl) (null? (cdr tl))
             (or (kw? (car tl) '...) (kw? (car tl) '___)))
        `(rep ,(parse-pat hd kw-of)))
       (else
        `(pair ,(parse-pat hd kw-of) ,(parse-pat tl kw-of))))))
   (else `(lit ,form))))

(define (parse-and-list pats kw-of)
  (cond
   ((null? pats) '(wild))
   ((null? (cdr pats)) (parse-pat (car pats) kw-of))
   (else `(and ,(parse-pat (car pats) kw-of)
               ,(parse-and-list (cdr pats) kw-of)))))

(define (parse-qq form kw-of)
  (define (kw? x k) (and (symbol? x) (eq? (kw-of x) k)))
  (cond
   ((null? form) '(null))
   ((or (symbol? form) (boolean? form)) `(atom ,form))
   ((vector? form)
    `(vec ,(map (lambda (q) (parse-qq q kw-of)) (vector->list form))))
   ((pair? form)
    (let ((hd (car form)) (tl (cdr form)))
      (cond
       ((and (kw? hd 'unquote) (pair? tl) (null? (cdr tl)))
        (parse-pat (car tl) kw-of))
       ((and (pair? hd) (kw? (car hd) 'unquote-splicing)
             (pair? (cdr hd)) (null? (cddr hd))
             (null? tl))
        (parse-pat (cadr hd) kw-of))
       (else
        `(pair ,(parse-qq hd kw-of) ,(parse-qq tl kw-of))))))
   (else `(lit ,form))))

;; Extract bound pattern variable symbols in left-to-right order (deduplicated).
(define (pat-vars pat)
  (define seen '())
  (define (walk p)
    (match p
      (('var s) (unless (memq s seen) (set! seen (cons s seen))))
      (('pair a b) (walk a) (walk b))
      (('vec ps) (for-each walk ps))
      (('pred _ ps) (for-each walk ps))
      (('and a b) (walk a) (walk b))
      (('or (p . _)) (walk p))
      (('rep p) (walk p))
      (_ #f)))
  (walk pat)
  (reverse seen))

;; True iff pattern has zero side effects and no backtracking/loops.
(define (pure-structural-pat? pat)
  (match pat
    ((or ('wild) ('var _) ('null) ('atom _) ('lit _)) #t)
    (('pair a b) (and (pure-structural-pat? a) (pure-structural-pat? b)))
    (('vec ps) (every pure-structural-pat? ps))
    (_ #f)))

;; ---------------------------------------------------------------------------
;; Clause representation
;; ---------------------------------------------------------------------------
;;   row = (pats fail-sym body-forms)
;;   where `pats' is a list of parsed patterns (length = number of columns),
;;   `fail-sym' is #f or the user's failure-continuation identifier from `(=> fail)',
;;   `body-forms' is the raw body expression list.

(define (parse-clause cl kw-of err-fn)
  (define (kw? x k) (and (symbol? x) (eq? (kw-of x) k)))
  (cond
   ((not (and (pair? cl) (pair? (cdr cl))))
    (err-fn "bad match clause: ~a" cl))
   ((kw? (car cl) 'else)
    (list (list '(wild)) #f (cdr cl)))
   ((and (pair? (cadr cl))
         (kw? (caadr cl) '=>)
         (pair? (cdadr cl))
         (null? (cddadr cl))
         (symbol? (cadadr cl))
         (pair? (cddr cl)))
    (list (list (parse-pat (car cl) kw-of)) (cadadr cl) (cddr cl)))
   (else
    (list (list (parse-pat (car cl) kw-of)) #f (cdr cl)))))

;; True iff an already-compiled expression is small enough to inline as a
;; leaf failure target (letting Layer 2B Pop-Slide Tail-Merge collapse all
;; duplicates into a single shared block with zero auxiliary functions).
(define (simple-fail-expr? expr)
  (or (symbol? expr)
      (boolean? expr)
      (number? expr)
      (char? expr)
      (string? expr)
      (and (pair? expr) (eq? (car expr) 'quote))))

;; ---------------------------------------------------------------------------
;; Column representation & helpers
;; ---------------------------------------------------------------------------
;;   A column is either:
;;     - a local symbol `v' (already bound in current scope), or
;;     - a deferred accessor list like `(car v)', `(cdr v)', `(vector-ref v k)'.
;;   Materializing a column binds it once with `(let ((tmp expr)) ...)' when
;;   it will be referenced multiple times.

(define (with-var col k)
  (if (symbol? col)
      (k col)
      (let ((tmp (fresh-mc "v")))
        `(let ((,tmp ,col))
           ,(k tmp)))))

(define (list-replace-at lst idx new-items)
  (let lp ((xs lst) (i 0) (acc '()))
    (if (= i idx)
        (append (reverse acc) new-items (cdr xs))
        (lp (cdr xs) (+ i 1) (cons (car xs) acc)))))

(define (list-remove-at lst idx)
  (list-replace-at lst idx '()))

(define (trivial-pat? p)
  (match p
    ((or ('wild) ('var _)) #t)
    (_ #f)))

(define (const-pat? p)
  (match p
    ((or ('null) ('atom _) ('lit _)) #t)
    (_ #f)))

(define (const-key p)
  (match p
    (('null) '(null))
    (('atom v) (cons 'atom v))
    (('lit v) (cons 'lit v))))

(define (emit-const-test expr p)
  (match p
    (('null) `(null? ,expr))
    (('atom v) (if (boolean? v) `(eq? ,expr ,v) `(eq? ,expr (quote ,v))))
    (('lit v) `(equal? ,expr (quote ,v)))))

;; Take maximal leading prefix of `lst' satisfying `pred'.
(define (take-run pred lst)
  (let lp ((xs lst) (acc '()))
    (if (and (pair? xs) (pred (car xs)))
        (lp (cdr xs) (cons (car xs) acc))
        (values (reverse acc) xs))))

;; Check whether column `j' is a 100% uniform pure column across ALL rows:
;; every row has a pure structural pattern in cols 0..j, AND every row has
;; the exact same single constructor/constant at col j.
;; Splitting on such a column first factors shared tests (e.g. a shared
;; `(confidence ,c)' field after a 4-way `(category ...)' switch) without
;; changing semantics.
(define (uniform-column-index rows ncols)
  (define (prefix-pure? row j)
    (let ((pats (car row)))
      (let lp ((i 0))
        (if (> i j)
            #t
            (and (pure-structural-pat? (list-ref pats i))
                 (lp (+ i 1)))))))
  (define (col-signature p)
    (match p
      (('pair _ _) '(pair))
      (('null) '(null))
      (('atom v) (cons 'atom v))
      (('lit v) (cons 'lit v))
      (('vec ps) (cons 'vec (length ps)))
      (_ #f)))
  (if (< (length rows) 2)
      #f
      (let lp ((j 0))
        (if (>= j ncols)
            #f
            (let ((sig (col-signature (list-ref (caar rows) j))))
              (if (and sig
                       (every (lambda (r)
                                (and (prefix-pure? r j)
                                     (equal? (col-signature (list-ref (car r) j)) sig)))
                              rows))
                  j
                  (lp (+ j 1))))))))

;; Choose column to inspect next:
;;   1. Prefer leftmost 100%-uniform pure column (factors out shared structure
;;      across all rows before branching on multi-way tags).
;;   2. Otherwise pick the leftmost non-trivial column of row 0.
(define (pick-column rows ncols)
  (or (uniform-column-index rows ncols)
      (let ((p0 (caar rows)))
        (let lp ((j 0))
          (if (not (trivial-pat? (list-ref p0 j)))
              j
              (lp (+ j 1)))))))

;; ---------------------------------------------------------------------------
;; Main compiler entry
;; ---------------------------------------------------------------------------
(define (compile-match expr raw-clauses rx-expr rx-body bind-locals kw-of locals err-fn)
  (define (compile-body body-forms cur-locals)
    (let ((es (rx-body body-forms cur-locals)))
      (cond
       ((null? es) #f)
       ((null? (cdr es)) (car es))
       (else `(begin ,@es)))))

  ;; Bind trivial (var sym) patterns in `pats' against `cols', then call `k'.
  (define (bind-row-vars cols pats cur-locals k)
    (let lp ((cs cols) (ps pats) (l cur-locals) (bindings '()))
      (if (null? cs)
          (let ((body (k l)))
            (if (null? bindings)
                body
                `(let ,(reverse bindings) ,body)))
          (match (car ps)
            (('var s)
             (let* ((l2 (bind-locals (list s) l))
                    (rn (assq-ref l2 s)))
               (lp (cdr cs) (cdr ps) l2 (cons (list rn (car cs)) bindings))))
            (('wild)
             (lp (cdr cs) (cdr ps) l bindings))
            (_ (err-fn "internal: non-trivial pat in bind-row-vars"))))))

  ;; Wrap a remainder matrix into a reusable failure expression `fk'.
  ;; If `rest-rows' is empty, reuse outer `fail-expr'.
  ;; If compiling `rest-rows' produces a simple constant (e.g. `'fallback'),
  ;; inline it directly (Layer 2B tail-merge collapses all copies into one).
  ;; Otherwise bind a zero-argument local failure thunk `(let ((fail ...)) ...)'.
  (define (with-remainder cols rest-rows cur-locals fail-expr body-fn)
    (if (null? rest-rows)
        (body-fn fail-expr)
        (let ((rem (compile-matrix cols rest-rows cur-locals fail-expr)))
          (if (simple-fail-expr? rem)
              (body-fn rem)
              (let ((fn (fresh-mc "fail")))
                `(let ((,fn (lambda () ,rem)))
                   ,(body-fn `(,fn))))))))

  ;; Compile a single pattern `pat' against `col' with explicit success `kt-fn'
  ;; (taking updated locals) and failure `fk'.  Used for `not', `or', `rep'.
  (define (compile-single col pat cur-locals kt-fn fk)
    (match pat
      (('wild) (kt-fn cur-locals))
      (('var s)
       (let* ((l2 (bind-locals (list s) cur-locals))
              (rn (assq-ref l2 s)))
         `(let ((,rn ,col)) ,(kt-fn l2))))
      ((or ('null) ('atom _) ('lit _))
       `(if ,(emit-const-test col pat) ,(kt-fn cur-locals) ,fk))
      (('pair a b)
       (with-var col
         (lambda (v)
           `(if (pair? ,v)
                ,(compile-single
                  `(car ,v) a cur-locals
                  (lambda (l1)
                    (compile-single `(cdr ,v) b l1 kt-fn fk))
                  fk)
                ,fk))))
      (('vec ps)
       (with-var col
         (lambda (v)
           (let ((len (length ps)))
             `(if (vector? ,v)
                  (if (= (vector-length ,v) ,len)
                      ,(let lp ((i 0) (rem ps) (l cur-locals))
                         (if (null? rem)
                             (kt-fn l)
                             (if (equal? (car rem) '(wild))
                                 (lp (+ i 1) (cdr rem) l)
                                 (compile-single
                                  `(vector-ref ,v ,i) (car rem) l
                                  (lambda (l1) (lp (+ i 1) (cdr rem) l1))
                                  fk))))
                      ,fk)
                  ,fk)))))
      (('pred pred-expr subpats)
       (if (null? subpats)
           `(if (,(rx-expr pred-expr cur-locals) ,col) ,(kt-fn cur-locals) ,fk)
           (with-var col
             (lambda (v)
               `(if (,(rx-expr pred-expr cur-locals) ,v)
                    ,(let lp ((sp subpats) (l cur-locals))
                       (if (null? sp)
                           (kt-fn l)
                           (compile-single v (car sp) l
                                           (lambda (l1) (lp (cdr sp) l1))
                                           fk)))
                    ,fk)))))
      (('and a b)
       (with-var col
         (lambda (v)
           (compile-single v a cur-locals
                           (lambda (l1) (compile-single v b l1 kt-fn fk))
                           fk))))
      (('not p)
       (let ((ok (fresh-mc "ok")))
         `(let ((,ok (lambda () ,(kt-fn cur-locals))))
            ,(compile-single col p cur-locals (lambda (_) fk) `(,ok)))))
      (('or ps)
       (cond
        ((null? ps) fk)
        ((null? (cdr ps)) (compile-single col (car ps) cur-locals kt-fn fk))
        (else
         (with-var col
           (lambda (v)
             (let* ((vars (pat-vars (car ps)))
                    (ok (fresh-mc "ok"))
                    (l-ok (bind-locals vars cur-locals))
                    (ok-params (map (lambda (s) (assq-ref l-ok s)) vars)))
               `(let ((,ok (lambda ,ok-params ,(kt-fn l-ok))))
                  ,(let lp ((bs ps))
                     (if (null? (cdr bs))
                         (compile-single
                          v (car bs) cur-locals
                          (lambda (lb)
                            `(,ok ,@(map (lambda (s) (assq-ref lb s)) vars)))
                          fk)
                         (let ((nxt (fresh-mc "or")))
                           `(let ((,nxt (lambda () ,(lp (cdr bs)))))
                              ,(compile-single
                                v (car bs) cur-locals
                                (lambda (lb)
                                  `(,ok ,@(map (lambda (s) (assq-ref lb s)) vars)))
                                `(,nxt)))))))))))))
      (('rep p)
       (with-var col
         (lambda (v)
           (let ((vars (pat-vars p)))
             (cond
              ((null? vars)
               (let ((lp (fresh-mc "lp")) (xs (fresh-mc "xs")))
                 `(let ,lp ((,xs ,v))
                    (if (null? ,xs)
                        ,(kt-fn cur-locals)
                        (if (pair? ,xs)
                            ,(compile-single `(car ,xs) p cur-locals
                                             (lambda (_) `(,lp (cdr ,xs)))
                                             fk)
                            ,fk)))))
              ((and (null? (cdr vars)) (equal? p `(var ,(car vars))))
               ;; Fast path: plain identifier `(xs ...)' only validates proper
               ;; list structure with zero cons/reverse allocation.
               (let* ((lp (fresh-mc "lp"))
                      (xs (fresh-mc "xs"))
                      (s (car vars))
                      (l2 (bind-locals (list s) cur-locals))
                      (rn (assq-ref l2 s)))
                 `(let ,lp ((,xs ,v))
                    (if (null? ,xs)
                        (let ((,rn ,v)) ,(kt-fn l2))
                        (if (pair? ,xs)
                            (,lp (cdr ,xs))
                            ,fk)))))
              (else
               (let* ((rev (fresh-mc "rev"))
                      (rl (fresh-mc "l"))
                      (rlp (fresh-mc "rlp"))
                      (rin (fresh-mc "in"))
                      (rout (fresh-mc "out"))
                      (lp (fresh-mc "lp"))
                      (xs (fresh-mc "xs"))
                      (accs (map (lambda (_) (fresh-mc "acc")) vars))
                      (l2 (bind-locals vars cur-locals))
                      (rns (map (lambda (s) (assq-ref l2 s)) vars)))
                 `(let ((,rev (lambda (,rl)
                                (let ,rlp ((,rin ,rl) (,rout (quote ())))
                                  (if (null? ,rin)
                                      ,rout
                                      (,rlp (cdr ,rin) (cons (car ,rin) ,rout)))))))
                    (let ,lp ((,xs ,v) ,@(map (lambda (a) `(,a (quote ()))) accs))
                      (if (null? ,xs)
                          (let ,(map (lambda (rn a) `(,rn (,rev ,a))) rns accs)
                            ,(kt-fn l2))
                          (if (pair? ,xs)
                              ,(compile-single
                                `(car ,xs) p cur-locals
                                (lambda (le)
                                  `(,lp (cdr ,xs)
                                        ,@(map (lambda (s a)
                                                 `(cons ,(assq-ref le s) ,a))
                                               vars accs)))
                                fk)
                              ,fk)))))))))))))

  ;; Core decision-tree compiler for pattern matrix `(cols, rows)'.
  (define (compile-matrix cols rows cur-locals fail-expr)
    (cond
     ((null? rows) fail-expr)
     ;; Case 1: Row 0 matches unconditionally (all wild/var).
     ((every trivial-pat? (caar rows))
      (let* ((row0 (car rows))
             (pats0 (car row0))
             (fail-sym (cadr row0))
             (body0 (caddr row0)))
        (if (not fail-sym)
            (bind-row-vars cols pats0 cur-locals
                           (lambda (l2) (compile-body body0 l2)))
            (let* ((rem (compile-matrix cols (cdr rows) cur-locals fail-expr))
                   (nxt (fresh-mc "next")))
              `(let ((,nxt (lambda () ,rem)))
                 ,(bind-row-vars
                   cols pats0 cur-locals
                   (lambda (l2)
                     (let* ((l3 (bind-locals (list fail-sym) l2))
                            (rfail (assq-ref l3 fail-sym)))
                       `(let ((,rfail ,nxt))
                          ,(compile-body body0 l3))))))))))
     (else
      (let* ((cidx (pick-column rows (length cols)))
             (col (list-ref cols cidx))
             (p0 (list-ref (caar rows) cidx)))
        (match p0
          ;; Expand `(and a b)' in row 0 into two columns on the same value.
          (('and a b)
           (with-var col
             (lambda (v)
               (let* ((new-cols (list-replace-at cols cidx (list v v)))
                      (new-rows
                       (cons
                        (list (list-replace-at (caar rows) cidx (list a b))
                              (cadar rows) (caddar rows))
                        (map (lambda (r)
                               (list (list-replace-at (car r) cidx
                                                      (list (list-ref (car r) cidx)
                                                            '(wild)))
                                     (cadr r) (caddr r)))
                             (cdr rows)))))
                 (compile-matrix new-cols new-rows cur-locals fail-expr)))))

          ;; Case 2: Pair prefix run -- test `(pair? v)' once, expand car/cdr.
          (('pair _ _)
           (call-with-values
               (lambda ()
                 (take-run (lambda (r)
                             (let ((p (list-ref (car r) cidx)))
                               (and (pair? p) (eq? (car p) 'pair))))
                           rows))
             (lambda (run rest)
               (with-remainder
                cols rest cur-locals fail-expr
                (lambda (fk)
                  (with-var col
                    (lambda (v)
                      (let* ((heads (map (lambda (r) (cadr (list-ref (car r) cidx))) run))
                             (tails (map (lambda (r) (caddr (list-ref (car r) cidx))) run))
                             (need-hd? (any (lambda (p) (not (equal? p '(wild)))) heads))
                             (need-tl? (any (lambda (p) (not (equal? p '(wild)))) tails))
                             (add-cols (append (if need-hd? `((car ,v)) '())
                                               (if need-tl? `((cdr ,v)) '())))
                             (new-cols (list-replace-at cols cidx add-cols))
                             (new-rows
                              (map (lambda (r hd tl)
                                     (let ((add-ps (append (if need-hd? (list hd) '())
                                                           (if need-tl? (list tl) '()))))
                                       (list (list-replace-at (car r) cidx add-ps)
                                             (cadr r) (caddr r))))
                                   run heads tails)))
                        `(if (pair? ,v)
                             ,(compile-matrix new-cols new-rows cur-locals fk)
                             ,fk)))))))))

          ;; Case 3: Constant / null / atom dispatch -- group mutually
          ;; exclusive constants into a tag switch.
          ((or ('null) ('atom _) ('lit _))
           (call-with-values
               (lambda ()
                 (take-run (lambda (r) (const-pat? (list-ref (car r) cidx))) rows))
             (lambda (run rest)
               (with-remainder
                cols rest cur-locals fail-expr
                (lambda (fk)
                  ;; Group rows in `run' by constant value preserving first-seen order.
                  (let* ((groups '()) ; alist of (key . (rep-pat . rev-rows))
                         (_ (for-each
                             (lambda (r)
                               (let* ((p (list-ref (car r) cidx))
                                      (k (const-key p))
                                      (entry (assoc k groups)))
                                 (if entry
                                     (set-cdr! (cdr entry) (cons r (cddr entry)))
                                     (set! groups
                                           (append groups (list (cons k (cons p (list r)))))))))
                             run))
                         (new-cols (list-remove-at cols cidx))
                         (emit-chain
                          (lambda (expr)
                            (let lp ((gs groups))
                              (if (null? gs)
                                  fk
                                  (let* ((g (car gs))
                                         (rep-p (cadr g))
                                         (grows (map (lambda (r)
                                                       (list (list-remove-at (car r) cidx)
                                                             (cadr r) (caddr r)))
                                                     (reverse (cddr g)))))
                                    `(if ,(emit-const-test expr rep-p)
                                         ,(compile-matrix new-cols grows cur-locals fk)
                                         ,(lp (cdr gs)))))))))
                    (if (> (length groups) 1)
                        (with-var col emit-chain)
                        (emit-chain col))))))))

          ;; Case 4: Fixed-length vector run -- test `(vector? v)' once,
          ;; then group by length and expand only non-wildcard indices.
          (('vec _)
           (call-with-values
               (lambda ()
                 (take-run (lambda (r)
                             (let ((p (list-ref (car r) cidx)))
                               (and (pair? p) (eq? (car p) 'vec))))
                           rows))
             (lambda (run rest)
               (with-remainder
                cols rest cur-locals fail-expr
                (lambda (fk)
                  (with-var col
                    (lambda (v)
                      (let ((groups '())) ; alist of (len . rev-rows)
                        (for-each
                         (lambda (r)
                           (let* ((len (length (cadr (list-ref (car r) cidx))))
                                  (entry (assv len groups)))
                             (if entry
                                 (set-cdr! entry (cons r (cdr entry)))
                                 (set! groups (append groups (list (cons len (list r))))))))
                         run)
                        `(if (vector? ,v)
                             ,(let lp ((gs groups))
                                (if (null? gs)
                                    fk
                                    (let* ((len (caar gs))
                                           (grows (reverse (cdar gs)))
                                           (active-idxs
                                            (filter
                                             (lambda (idx)
                                               (any (lambda (r)
                                                      (not (equal?
                                                            (list-ref (cadr (list-ref (car r) cidx)) idx)
                                                            '(wild))))
                                                    grows))
                                             (iota len)))
                                           (add-cols (map (lambda (idx) `(vector-ref ,v ,idx))
                                                          active-idxs))
                                           (new-cols (list-replace-at cols cidx add-cols))
                                           (new-rows
                                            (map (lambda (r)
                                                   (let ((ps (cadr (list-ref (car r) cidx))))
                                                     (list (list-replace-at
                                                            (car r) cidx
                                                            (map (lambda (idx) (list-ref ps idx))
                                                                 active-idxs))
                                                           (cadr r) (caddr r))))
                                                 grows)))
                                      `(if (= (vector-length ,v) ,len)
                                           ,(compile-matrix new-cols new-rows cur-locals fk)
                                           ,(lp (cdr gs))))))
                             ,fk)))))))))

          ;; Case 5: Single-row complex patterns (`pred', `or', `not', `rep').
          (_
           (let* ((row0 (car rows))
                  (rest (cdr rows))
                  (rem-cols (list-remove-at cols cidx))
                  (rem-row0 (list (list-remove-at (car row0) cidx)
                                  (cadr row0) (caddr row0))))
             (with-remainder
              cols rest cur-locals fail-expr
              (lambda (fk)
                (compile-single
                 col p0 cur-locals
                 (lambda (l1)
                   (compile-matrix rem-cols (list rem-row0) l1 fk))
                 fk))))))))))

  (let* ((v (fresh-mc "val"))
         (exp-expr (rx-expr expr locals))
         (parsed (map (lambda (cl) (parse-clause cl kw-of err-fn)) raw-clauses))
         (default-fail `(%error "match: no matching clause" (cons ,v (quote ())))))
    `(let ((,v ,exp-expr))
       ,(compile-matrix (list v) parsed locals default-fail))))
