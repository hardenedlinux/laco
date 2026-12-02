;; R7RS-small section 4.3 (macros), 5.5 (define-record-type), and 7.3
;; (derived expression macros) compliance test suite.

(define-library (macro-aux-rename-test)
  (export run-renamed-else)
  (import (rename (scheme base) (else otherwise)))
  (begin
    (define (run-renamed-else x)
      (cond ((= x 1) 'one)
            (otherwise 'other)))))

(define-library (macro-helper-lib)
  (export make-adder-macro)
  (import (scheme base))
  (begin
    (define (secret-add a b) (+ a b 100))
    (define-syntax make-adder-macro
      (syntax-rules ()
        ((_ mname k)
         (define-syntax mname
           (syntax-rules ()
             ((_ x (... ...))
              (list (secret-add k x) (... ...))))))))))

(import (scheme base)
        (chibi test)
        (macro-aux-rename-test)
        (macro-helper-lib))

(test-begin "r7rs-macros")

;; ------------------------------------------------------------------
;; 1. Constant datums in patterns (R7RS 4.3.2)
;; ------------------------------------------------------------------
(define-syntax match-const
  (syntax-rules ()
    ((_ 0) 'zero)
    ((_ 42) 'answer)
    ((_ #t) 'yes)
    ((_ #f) 'no)
    ((_ #\a) 'char-a)
    ((_ "hi") 'hello)
    ((_ ()) 'empty)
    ((_ x) (list 'other x))))

(test 'zero   (match-const 0))
(test 'answer (match-const 42))
(test 'yes    (match-const #t))
(test 'no     (match-const #f))
(test 'char-a (match-const #\a))
(test 'hello  (match-const "hi"))
(test 'empty  (match-const ()))
(test '(other 7) (match-const 7))

;; ------------------------------------------------------------------
;; 2. Custom ellipsis & literal ellipsis / wildcard (R7RS 4.3.2)
;; ------------------------------------------------------------------
(define-syntax custom-ell
  (syntax-rules ::: ()
    ((_ x :::) (list '... x :::))))

(test '(... 1 2 3) (custom-ell 1 2 3))

(define-syntax lit-ellipsis
  (syntax-rules (...)
    ((_ ...) 'got-dots)
    ((_ x)   (list 'not-dots x))))

(test 'got-dots (lit-ellipsis ...))
(test '(not-dots 5) (lit-ellipsis 5))

(define-syntax lit-underscore
  (syntax-rules (_)
    ((_ _) 'got-under)
    ((_ x) (list 'not-under x))))

(test 'got-under (lit-underscore _))
(test '(not-under 9) (lit-underscore 9))

;; ------------------------------------------------------------------
;; 3. Ellipsis escaping `(... ...)` and macro-defining macros
;; ------------------------------------------------------------------
(make-adder-macro add-ten 10)
(test '(111 112 113) (add-ten 1 2 3))

(define-syntax def-const-list
  (syntax-rules ()
    ((_ name)
     (define-syntax name
       (syntax-rules ()
         ((_ a (... ...)) (list 'name a (... ...))))))))

(def-const-list tag-items)
(test '(tag-items 1 2 3) (tag-items 1 2 3))

;; ------------------------------------------------------------------
;; 4. Top-level dotted patterns, vector templates, improper templates
;; ------------------------------------------------------------------
(define-syntax dotted-head
  (syntax-rules ()
    ((_ a . rest) (list a 'rest))))

(test '(1 (2 3)) (dotted-head 1 2 3))
(test '(1 ())    (dotted-head 1))

(define-syntax vec-dup
  (syntax-rules ()
    ((_ #(x ...)) #(x ... x ...))))

(test #(1 2 1 2) (vec-dup #(1 2)))
(test #()        (vec-dup #()))

(define-syntax improper-tmpl
  (syntax-rules ()
    ((_ (a ...) tail) '(a ... . tail))))

(test '(1 2 . 3) (improper-tmpl (1 2) 3))
(test '(1 2 3 4) (improper-tmpl (1 2) (3 4)))
(test '(1 2)     (improper-tmpl (1 2) ()))

;; ------------------------------------------------------------------
;; 5. Mixed-depth nested ellipses & consecutive ellipses `x ... ...`
;; ------------------------------------------------------------------
(define-syntax distribute
  (syntax-rules ()
    ((_ ((a (x ...)) ...))
     '(((a x) ...) ...))))

(test '(((p 1) (p 2)) ((q 3)))
      (distribute ((p (1 2)) (q (3)))))

(define-syntax flatten-2
  (syntax-rules ()
    ((_ ((x ...) ...))
     (list x ... ...))))

(test '(1 2 3 4 5) (flatten-2 ((1 2) () (3 4 5))))
(test '()          (flatten-2 ()))

;; ------------------------------------------------------------------
;; 6. Binding-identity literal matching & core-keyword referential transparency
;; ------------------------------------------------------------------
(test 2 (let ((else #f))
          (cond (else 1)
                (#t 2))))

(test 'ok (let ((=> #f))
            (cond (#t => 'ok))))

(test 'ok (let ((=> #f))
            (case 1
              ((1) => 'ok))))

(test 'one   (run-renamed-else 1))
(test 'other (run-renamed-else 9))

;; Macro expanding into `cond` with `else` (alias-preserved literal)
(define-syntax zero-or
  (syntax-rules ()
    ((_ n fallback)
     (cond ((= n 0) 'zero)
           (else fallback)))))

(test 'zero (zero-or 0 'nope))
(test 'yes  (zero-or 3 'yes))
(test 'yes  (let ((else #f) (cond 99) (if 88) (let 77))
              (zero-or 3 'yes)))

;; Shadowed local literal must not match outer local literal
(test 'no
      (let ((k 1))
        (let-syntax ((check-k (syntax-rules (k)
                                ((_ k) 'yes)
                                ((_ _) 'no))))
          (let ((k 2))
            (check-k k)))))

(test 'yes
      (let ((k 1))
        (let-syntax ((check-k (syntax-rules (k)
                                ((_ k) 'yes)
                                ((_ _) 'no))))
          (check-k k))))

;; ------------------------------------------------------------------
;; 7. Hygiene for quasiquote unquotes, define, and begin private defs
;; ------------------------------------------------------------------
(define-syntax qq-hyg
  (syntax-rules ()
    ((_ x)
     (let ((v 10))
       `(v ,v ,x)))))

(test '(v 10 99)
      (let ((v 99))
        (qq-hyg v)))

(define-syntax def-with-priv
  (syntax-rules ()
    ((_ pub-name delta)
     (begin
       (define (priv x) (+ x delta))
       (define (pub-name y) (priv y))))))

(def-with-priv inc-5 5)
(def-with-priv inc-9 9)
(test 15 (inc-5 10))
(test 19 (inc-9 10))

;; ------------------------------------------------------------------
;; 8. let-syntax / letrec-syntax scoping & definition splicing (R7RS 4.3.1/5.3)
;; ------------------------------------------------------------------
(let-syntax ((def-ten (syntax-rules ()
                        ((_ n) (define n 10)))))
  (def-ten spliced-top))

(test 10 spliced-top)

(test 42
      (let ()
        (let-syntax ((def-v (syntax-rules ()
                              ((_ n v) (define n v)))))
          (def-v a 20)
          (def-v b 22))
        (+ a b)))

(test 'outer
      (let-syntax ((f (syntax-rules () ((_ x) 'outer))))
        (let-syntax ((f (syntax-rules () ((_ x) 'inner)))
                     (g (syntax-rules () ((_ x) (f x)))))
          (g 1))))

(test 'inner
      (let-syntax ((f (syntax-rules () ((_ x) 'outer))))
        (letrec-syntax ((f (syntax-rules () ((_ x) 'inner)))
                        (g (syntax-rules () ((_ x) (f x)))))
          (g 1))))

;; Mutual recursion in letrec-syntax
(test '(a b a b)
      (letrec-syntax
          ((my-a (syntax-rules ()
                   ((_ ()) '())
                   ((_ (x . xs)) (cons 'a (my-b xs)))))
           (my-b (syntax-rules ()
                   ((_ ()) '())
                   ((_ (x . xs)) (cons 'b (my-a xs))))))
        (my-a (1 2 3 4))))

;; ------------------------------------------------------------------
;; 9. R7RS 7.3 derived expression macros
;; ------------------------------------------------------------------
;; and/or hygiene (caller variable named `cnd` or `x`)
(test 42 (let ((cnd 42)) (or #f cnd)))
(test 42 (let ((x 42))   (or #f x)))
(test 42 (let ((cnd 42)) (and #t cnd)))
(test #t (and))
(test #f (or))
(test #f (and #f (error "must short-circuit")))
(test 7  (or 7 (error "must short-circuit")))

;; cond single-expr clause, =>, else
(test 5  (cond ((+ 2 3))))
(test 5  (cond (#f) ((+ 2 3)) (else 99)))
(test 7  (cond ((assq 'a '((a . 7))) => cdr) (else 0)))

;; case with datums, =>, else =>, key evaluated once
(let ((hits 0))
  (define (get-key) (set! hits (+ hits 1)) 'b)
  (test 'found-b
        (case (get-key)
          ((a) 'found-a)
          ((b c) 'found-b)
          (else 'other)))
  (test 1 hits))
(test 20 (case 2 ((1 2) => (lambda (k) (* k 10))) (else 0)))
(test 99 (case 9 ((1 2) 0) (else => (lambda (k) (* k 11)))))
(test #f (case 9 ((1 2) 'no)))

;; when / unless
(let ((log '()))
  (when #t (set! log (cons 1 log)) (set! log (cons 2 log)))
  (when #f (set! log (cons 3 log)))
  (unless #f (set! log (cons 4 log)))
  (unless #t (set! log (cons 5 log)))
  (test '(4 2 1) log))

;; let*
(test 6 (let* ((a 1) (b (+ a 2)) (c (+ b 3))) c))
(test 9 (let* () (define k 9) k))

;; do (with and without step, empty command, 0 vars)
(test '(4 3 2 1 0)
      (do ((i 0 (+ i 1))
           (acc '() (cons i acc)))
          ((= i 5) acc)))
(test 10
      (do ((i 0 (+ i 1))
           (stay 10))
          ((= i 3) stay)))
(test 77 (do () (#t 77)))

;; ------------------------------------------------------------------
;; 10. R7RS 5.5 define-record-type (pure compile-time macro)
;; ------------------------------------------------------------------
(define-record-type empty-rec
  (make-empty)
  empty-rec?)

(define e0 (make-empty))
(test #t (empty-rec? e0))
(test #f (empty-rec? #(empty-rec)))
(test #f (empty-rec? 123))

;; Reordered subset constructor + mutable and immutable fields + same-name field
(define-record-type pt
  (make-pt y pt)
  pt?
  (pt pt-x)
  (y  pt-y set-pt-y!)
  (z  pt-z set-pt-z!))

(define p1 (make-pt 20 10))
(test #t (pt? p1))
(test #f (empty-rec? p1))
(test 10 (pt-x p1))
(test 20 (pt-y p1))
(test #f (pt-z p1))
(set-pt-y! p1 200)
(set-pt-z! p1 300)
(test 200 (pt-y p1))
(test 300 (pt-z p1))

;; Disjointness with another record type having the same field count
(define-record-type pt2
  (make-pt2 a b c)
  pt2?
  (a pt2-a)
  (b pt2-b)
  (c pt2-c))

(define p2 (make-pt2 1 2 3))
(test #t (pt2? p2))
(test #f (pt? p2))
(test #f (pt2? p1))

;; Local define-record-type inside a lambda body
(define (local-rec-test a b)
  (define-record-type box (make-box v) box? (v box-v set-box-v!))
  (let ((bx (make-box a)))
    (set-box-v! bx (+ (box-v bx) b))
    (and (box? bx) (box-v bx))))

(test 33 (local-rec-test 11 22))

(test-end)
