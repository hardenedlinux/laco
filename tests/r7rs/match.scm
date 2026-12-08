;; Tests for (laco match) compile-time S-expression pattern matching.

(import (scheme base)
        (laco match)
        (chibi test))

(test-begin "laco-match")

;; 1. Wildcard, variables, self-evaluating constants, empty list, quoted datums
(define (classify x)
  (match x
    (() 'empty)
    (0 'zero)
    (42 'answer)
    (#t 'yes)
    (#f 'no)
    (#\z 'char-z)
    ("ok" 'str-ok)
    ('ping 'sym-ping)
    ('(1 2) 'lit-pair)
    (_ 'other)))

(test 'empty    (classify '()))
(test 'zero     (classify 0))
(test 'answer   (classify 42))
(test 'yes      (classify #t))
(test 'no       (classify #f))
(test 'char-z   (classify #\z))
(test 'str-ok   (classify "ok"))
(test 'sym-ping (classify 'ping))
(test 'lit-pair (classify '(1 2)))
(test 'other    (classify 'nope))

;; 2. Proper lists, improper (dotted) pairs, nested destructuring
(test '(10 20 30)
      (match '(10 20 30)
        ((a b c) (list a b c))))

(test '(1 (2 3 4))
      (match '(1 2 3 4)
        ((hd . tl) (list hd tl))))

(test '(a b (c d))
      (match '((a . b) c d)
        (((x . y) . rest) (list x y rest))))

;; 3. Quasiquote S-expression patterns (including ,pat and ,@rest)
(define (eval-policy msg)
  (match msg
    (`(verdict (status attack)
               (confidence ,(? (lambda (c) (>= c 85)) c))
               (category ,cat) . ,_)
     (list 'kill cat c))
    (`(verdict (status attack) (confidence ,c) . ,_)
     (if (>= c 50)
         (list 'alert c)
         '(allow)))
    (`(verdict (status benign) ,@rest)
     (list 'allow (length rest)))
    (`(batch #(,a ,b))
     (+ a b))
    (else '(fallback))))

(test '(kill lateral-movement 95)
      (eval-policy '(verdict (status attack) (confidence 95)
                             (category lateral-movement) (note extra))))
(test '(alert 70)
      (eval-policy '(verdict (status attack) (confidence 70)
                             (category anomaly))))
(test '(allow)
      (eval-policy '(verdict (status attack) (confidence 20))))
(test '(allow 2)
      (eval-policy '(verdict (status benign) (confidence 99) (category benign))))
(test 30
      (eval-policy '(batch #(12 18))))
(test '(fallback)
      (eval-policy '(unknown 1)))

;; 4. Predicate guards, `and', `or' (with & without bindings), `not'
(test 100
      (match 10
        ((? integer? (? positive? n)) (* n 10))
        (_ 0)))

(test 'neg
      (match -3
        ((? integer? (? positive? n)) n)
        ((and x (? negative?)) 'neg)
        (_ 'other)))

(test '(pair-hit (1 2))
      (match '(1 2)
        ((and whole (a b)) (list 'pair-hit whole))
        (_ 'miss)))

(test 'matched-or-const
      (match 'warn
        ((or 'alert 'warn 'error) 'matched-or-const)
        (_ 'miss)))

(test 42
      (match '(b 42)
        ((or ('a x) ('b x) ('c x)) x)
        (_ 0)))

(test '(2 1)
      (match '(y 1 2)
        ((or ('x a b) ('y b a)) (list a b))
        (_ 'miss)))

(test 'not-zero
      (match 5
        ((not 0) 'not-zero)
        (_ 'zero)))

(test 'was-zero
      (match 0
        ((not 0) 'not-zero)
        (_ 'was-zero)))

;; 5. Explicit backtracking continuation `(=> fail)'
(define (guarded-match x)
  (match x
    ((a b) (=> fail)
     (if (= a b)
         (list 'same a)
         (fail)))
    ((a b)
     (list 'diff a b))
    (_ 'other)))

(test '(same 7)   (guarded-match '(7 7)))
(test '(diff 3 9) (guarded-match '(3 9)))
(test 'other      (guarded-match '(1 2 3)))

;; 6. List repetition `...' and `___' (zero-var validation & multi-var capture)
(test 'all-ints
      (match '(1 2 3 4)
        (((? integer?) ...) 'all-ints)
        (_ 'no)))

(test 'no
      (match '(1 2 "x" 4)
        (((? integer?) ...) 'all-ints)
        (_ 'no)))

(test '(tag (10 20 30))
      (match '(tag 10 20 30)
        (('tag xs ...) (list 'tag xs))
        (_ 'no)))

(test '((a b c) (1 2 3))
      (match '((a 1) (b 2) (c 3))
        (((k v) ...) (list k v))
        (_ 'no)))

(test '(() ())
      (match '()
        (((k v) ___) (list k v))
        (_ 'no)))

(test 'no-improper
      (match '((a 1) . tail)
        (((k v) ...) (list k v))
        (_ 'no-improper)))

;; 7. Vector patterns (including nested vectors & empty vector)
(test 'empty-vec
      (match #()
        (#() 'empty-vec)
        (_ 'no)))

(test 60
      (match #(10 #(20 30))
        (#(a #(b c)) (+ a b c))
        (_ 0)))

(test 'wrong-len
      (match #(1 2 3)
        (#(a b) (+ a b))
        (_ 'wrong-len)))

;; 8. match-lambda, match-let (parallel), match-let* (sequential)
(define sum-pair
  (match-lambda
    ((a . b) (+ a b))
    (_ 0)))

(test 15 (sum-pair '(7 . 8)))
(test 0  (sum-pair 'nope))

(test '(20 10)
      (let ((x 10) (y 20))
        (match-let (((a) (list y))
                    ((b) (list x)))
          (list a b))))

(test 105
      (match-let* (((a . b) '(5 . 100))
                   (total (+ a b)))
        total))

;; 9. Multi-expression bodies & non-match error (caught by guard)
(test 99
      (let ((acc 0))
        (match '(40 59)
          ((a b)
           (set! acc a)
           (+ acc b)))))

(test 'caught
      (guard (e ((error-object? e) 'caught))
        (match '(1 2 3)
          ((a b) (+ a b)))))

;; 10. Single-pass CPS edge cases: wildcard skipping, literal `_' in qq,
;;     plain-id `(var ...)' improper-list rejection, `(_ (=> fail) ...)'.
(test 'lit-underscore
      (match '(a _ b)
        (`(a _ b) 'lit-underscore)
        (_ 'miss)))

(test 'qq-wildcard-miss
      (match '(a x b)
        (`(a _ b) 'bad)
        (`(a ,_ b) 'qq-wildcard-miss)
        (_ 'other)))

(test '(10 30)
      (match #(10 20 30)
        (#(a _ c) (list a c))
        (_ 'miss)))

(test 'pair-wild
      (match '(1 . 2)
        ((_ . _) 'pair-wild)
        (_ 'miss)))

(test 'qq-splice-wild
      (match '(head 1 2 3)
        (`(head ,@_) 'qq-splice-wild)
        (_ 'miss)))

(test 'bad-improper-id-rep
      (match '(tag 10 . 20)
        (('tag xs ...) (list 'ok xs))
        (_ 'bad-improper-id-rep)))

(test 'fell-through
      (match 7
        (_ (=> fail) (fail))
        (7 'fell-through)
        (_ 'miss)))

(test 'not-compound
      (match '(a -1)
        ((not ('a (? positive?))) 'not-compound)
        (_ 'miss)))

(test 'not-compound-reject
      (match '(a 5)
        ((not ('a (? positive?))) 'bad)
        (_ 'not-compound-reject)))

;; 11. Decision-tree prefix factoring, uniform column factoring,
;;     interleaved duplicate constants, multi-length vector dispatch,
;;     and `(=> fail)' backtracking across shared prefixes.
(define (dt-policy msg)
  (match msg
    (`(verdict (status attack) (category lateral-movement) (confidence ,c) . ,_)
     (if (>= c 80) 'kill 'quarantine))
    (`(verdict (status attack) (category credential-access) (confidence ,c) . ,_)
     (if (>= c 75) 'quarantine 'monitor))
    (`(verdict (status attack) (category exfiltration) (confidence ,c) . ,_)
     (if (>= c 70) 'kill 'report))
    (`(verdict (status attack) (category anomaly) (confidence ,c) . ,_)
     (if (>= c 90) 'monitor 'report))
    (`(verdict (status benign) (confidence ,c) . ,_)
     (if (>= c 60) 'allow 'report))
    (`(event (kind exec) (uid ,u) . ,_)
     (if (= u 0) 'monitor 'allow))
    (else 'fallback)))

(test 'kill       (dt-policy '(verdict (status attack) (category lateral-movement) (confidence 92))))
(test 'quarantine (dt-policy '(verdict (status attack) (category lateral-movement) (confidence 60))))
(test 'quarantine (dt-policy '(verdict (status attack) (category credential-access) (confidence 80))))
(test 'monitor    (dt-policy '(verdict (status attack) (category credential-access) (confidence 50))))
(test 'kill       (dt-policy '(verdict (status attack) (category exfiltration) (confidence 70))))
(test 'report     (dt-policy '(verdict (status attack) (category exfiltration) (confidence 40))))
(test 'monitor    (dt-policy '(verdict (status attack) (category anomaly) (confidence 95))))
(test 'report     (dt-policy '(verdict (status attack) (category anomaly) (confidence 30))))
(test 'allow      (dt-policy '(verdict (status benign) (confidence 80))))
(test 'report     (dt-policy '(verdict (status benign) (confidence 40))))
(test 'monitor    (dt-policy '(event (kind exec) (uid 0))))
(test 'allow      (dt-policy '(event (kind exec) (uid 1000))))
(test 'fallback   (dt-policy '(verdict (status attack) (category unknown) (confidence 99))))
(test 'fallback   (dt-policy '(verdict (status attack) (category anomaly) (bad-field 99))))
(test 'fallback   (dt-policy '(other)))

;; Interleaved duplicate tag constants preserve top-to-bottom order.
(define (interleaved x)
  (match x
    (('a 1) 'a1)
    (('b 1) 'b1)
    (('a 2) 'a2)
    (('a _) 'a-any)
    (_ 'other)))

(test 'a1    (interleaved '(a 1)))
(test 'b1    (interleaved '(b 1)))
(test 'a2    (interleaved '(a 2)))
(test 'a-any (interleaved '(a 9)))
(test 'other (interleaved '(b 2)))

;; Multi-length vector dispatch + `(=> fail)' backtracking across shared prefix.
(define (vec-dispatch x)
  (match x
    (#('op a) (=> fail)
     (if (< a 0) (fail) (list 'pos1 a)))
    (#('op a) (list 'neg1 a))
    (#('op a b) (list 'two a b))
    (#('end) 'done)
    (_ 'other)))

(test '(pos1 5)   (vec-dispatch '#(op 5)))
(test '(neg1 -3)  (vec-dispatch '#(op -3)))
(test '(two 1 2)  (vec-dispatch '#(op 1 2)))
(test 'done       (vec-dispatch '#(end)))
(test 'other      (vec-dispatch '#(op 1 2 3)))

;; Hygienic use inside a user-defined syntax-rules macro.
(define-syntax my-classify
  (syntax-rules ()
    ((_ expr)
     (match expr
       ((or ('ok x) ('pass x)) (+ x 1))
       (_ 0)))))

(test 11 (my-classify '(ok 10)))
(test 21 (my-classify '(pass 20)))
(test 0  (my-classify '(fail 30)))

(test-end)
