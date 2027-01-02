;; CPS optimization correctness suite:
;; - TCO: mutual tail recursion (O(1) stack), non-tail let recursion, local tail calls
;; - Known-call non-escaping lambda lifting: named let, nested loops, heap-mutating do,
;;   mutated-var non-lifting, escaping closures
;; - Multi-site inlining: set! aliasing snapshot safety, formal mutation safety,
;;   single-evaluation of side-effecting arguments, record accessors/mutators,
;;   linear and tree recursion

(import (scheme base)
        (chibi test))

(test-begin "cps-opt")

;; ------------------------------------------------------------------
;; 1. Proper Tail Calls (TCO)
;; ------------------------------------------------------------------
(define (my-even? n) (if (= n 0) #t (my-odd? (- n 1))))
(define (my-odd? n)  (if (= n 0) #f (my-even? (- n 1))))

;; Exceeds the VM's 1024 call-depth limit unless mutual tail calls are O(1) stack.
(test #t (my-even? 3000))
(test #f (my-even? 3001))
(test #t (my-odd? 3001))
(test #f (my-odd? 3000))

;; Non-tail self-recursion inside `let`: must NOT be mis-tagged as tail-rec.
(define (sum-nontail n)
  (if (= n 0)
      0
      (let ((r (sum-nontail (- n 1))))
        (+ r n))))

(test 55 (sum-nontail 10))

;; Tail call through nested branches and local helper.
(define (step-down n)
  (define (go k acc)
    (cond ((= k 0) acc)
          ((even? k) (go (- k 1) (+ acc k)))
          (else (go (- k 1) (+ acc 1)))))
  (go n 0))

(test 15 (step-down 6)) ; 6 + 1 + 4 + 1 + 2 + 1 = 15

;; ------------------------------------------------------------------
;; 2. Known-call non-escaping Lambda Lifting
;; ------------------------------------------------------------------
;; Named let capturing read-only outer parameter
(define (my-mem x xs)
  (let lp ((l xs))
    (cond ((null? l) #f)
          ((eq? x (car l)) l)
          (else (lp (cdr l))))))

(test '(2 3) (my-mem 2 '(1 2 3)))
(test #f     (my-mem 9 '(1 2 3)))

;; Nested named let (2-level lifted loops)
(define (grid-sum rows cols)
  (let outer ((r 0) (total 0))
    (if (= r rows)
        total
        (let inner ((c 0) (row-sum 0))
          (if (= c cols)
              (outer (+ r 1) (+ total row-sum))
              (inner (+ c 1) (+ row-sum (+ (* r 10) c))))))))

(test 99 (grid-sum 3 3)) ; (0+1+2) + (10+11+12) + (20+21+22) = 3 + 33 + 63 = 99

;; `do` loop mutating a captured heap vector (vector-set! does NOT rebind `v`)
(define (fill-squares n)
  (let ((v (make-vector n 0)))
    (do ((i 0 (+ i 1)))
        ((= i n) v)
      (vector-set! v i (* i i)))))

(test #(0 1 4 9 16) (fill-squares 5))

;; Local loop capturing a `set!`-mutated variable: must preserve live mutation
(define (count-with-mut limit)
  (let ((acc 0))
    (let lp ((i 0))
      (if (= i limit)
          acc
          (begin
            (set! acc (+ acc i))
            (lp (+ i 1)))))))

(test 45 (count-with-mut 10))

;; Escaping closure must still capture properly
(define (make-adder k)
  (lambda (x) (+ x k)))

(define add7 (make-adder 7))
(test 17 (add7 10))

;; ------------------------------------------------------------------
;; 3. Multi-site Inline & Side-Effect Snapshot Safety
;; ------------------------------------------------------------------
;; Classic set! aliasing test: callee mutates global `g` passed as actual `x`
(define g-alias 1)
(define (mutate-and-add x)
  (set! g-alias 99)
  (+ x g-alias))

(test 100 (mutate-and-add g-alias))
(test 99  g-alias)

;; Callee mutating its own formal parameter must not mutate caller variable
(define (bump-formal x)
  (set! x (+ x 10))
  x)

(let ((v 5))
  (test 15 (bump-formal v))
  (test 5  v))

;; Multi-use parameter with side-effecting actual: actual must evaluate ONCE
(define ticks 0)
(define (tick!)
  (set! ticks (+ ticks 1))
  ticks)

(define (double-val x) (+ x x))
(test 2 (double-val (tick!)))
(test 1 ticks)
(test 4 (double-val (tick!)))
(test 2 ticks)

;; Side-effecting record mutator & pure accessor inlining
(define-record-type vec2 (make-vec2 x y) vec2?
  (x vec2-x set-vec2-x!)
  (y vec2-y set-vec2-y!))

(define (vec2-scale! p k)
  (set-vec2-x! p (* (vec2-x p) k))
  (set-vec2-y! p (* (vec2-y p) k))
  (+ (vec2-x p) (vec2-y p)))

(let ((p (make-vec2 3 4)))
  (test 21 (vec2-scale! p 3))
  (test 9  (vec2-x p))
  (test 12 (vec2-y p)))

;; Linear tail recursion and tree recursion (fib must not explode)
(define (sum-tail n acc)
  (if (= n 0) acc (sum-tail (- n 1) (+ acc n))))
(define (fib n)
  (if (<= n 1) n (+ (fib (- n 1)) (fib (- n 2)))))

(test 5050 (sum-tail 100 0))
(test 55   (fib 10))

;; ------------------------------------------------------------------
;; 4. Lambda Lifting / cfs-walk inside closure/k
;; ------------------------------------------------------------------
;; Regression test: when a branchless helper is inlined in non-tail position
;; around a lifted callback that mutates a global, cfs-walk must descend into
;; nested closure/k nodes so lifted letfun bindings are rewritten consistently.
(define *ll-cb-count* 0)
(define (ll-make-box v)
  (let ((b (cons v #f)))
    (if (pair? b) b (error "unreachable"))))
(define (ll-apply-and-keep x proc)
  (let ((r (proc x)))
    (+ r 0)))
(define (ll-call-with-box v proc)
  (ll-apply-and-keep (ll-make-box v) proc))

(define (run-ll-cb-test)
  (ll-call-with-box 41
    (lambda (b)
      (set! *ll-cb-count* (+ *ll-cb-count* 1))
      (+ (car b) 1)))
  *ll-cb-count*)

(test 1 (run-ll-cb-test))

;; ------------------------------------------------------------------
;; 5. Tail-call closure TCO, cxr->list-ref folding, const eq?/not
;; ------------------------------------------------------------------
(define (tc-make-adder k) (lambda (x) (+ x k)))
(define (tc-clo-run n acc)
  (if (= n 0) acc (tc-clo-run (- n 1) ((tc-make-adder 1) acc))))
(test 2000 (tc-clo-run 2000 0))

(define (cxr-chain-test xs)
  (+ (car (cdr xs))
     (car (cdr (cdr xs)))
     (car (cdr (cdr (cdr xs))))))
(test 90 (cxr-chain-test '(10 20 30 40 50)))

(define (const-sym-dispatch mode)
  (cond
   ((eq? mode 'in) 1)
   ((eq? mode 'out) 2)
   ((eq? mode 'pull-up) 3)
   (else 0)))
(test 2 (const-sym-dispatch 'out))
(test 3 (const-sym-dispatch 'pull-up))
(test #t (not (eq? 'a 'b)))
(test #f (not (eq? 'a 'a)))

;; ------------------------------------------------------------------
;; 6. Join-point sharing: 12 chained let* over if (must stay O(N), not O(2^N))
;; ------------------------------------------------------------------
(define (join-chain-12 x)
  (let* ((a (if (> x 0) 1 2))
         (b (if (> x 1) 3 4))
         (c (if (> x 2) 5 6))
         (d (if (> x 3) 7 8))
         (e (if (> x 4) 9 10))
         (g (if (> x 5) 11 12))
         (h (if (> x 6) 13 14))
         (i (if (> x 7) 15 16))
         (j (if (> x 8) 17 18))
         (k (if (> x 9) 19 20))
         (l (if (> x 10) 21 22))
         (m (if (> x 11) 23 24)))
    (+ a b c d e g h i j k l m)))
(test 150 (join-chain-12 6))
(test 144 (join-chain-12 12))
(test 156 (join-chain-12 0))

(test-end)
