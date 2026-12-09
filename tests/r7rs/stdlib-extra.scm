;; Tests for (scheme char), (scheme lazy), and (srfi 133).

(import (scheme base)
        (scheme char)
        (scheme lazy)
        (except (srfi 133) vector-copy vector-fill! vector-map vector-for-each
                vector->list list->vector)
        (prefix (only (srfi 133) vector-copy vector-fill! vector-map vector-for-each)
                s133:)
        (chibi test))

(test-begin "stdlib-extra")

;; ------------------------------------------------------------------
;; 1. (scheme char)
;; ------------------------------------------------------------------
(test #t (char-alphabetic? #\a))
(test #t (char-alphabetic? #\Z))
(test #f (char-alphabetic? #\5))
(test #t (char-numeric? #\0))
(test #t (char-numeric? #\9))
(test #f (char-numeric? #\a))
(test #t (char-whitespace? #\space))
(test #t (char-whitespace? #\newline))
(test #t (char-whitespace? #\tab))
(test #f (char-whitespace? #\x))
(test #t (char-upper-case? #\A))
(test #f (char-upper-case? #\a))
(test #t (char-lower-case? #\z))
(test #f (char-lower-case? #\Z))

(test 0  (digit-value #\0))
(test 7  (digit-value #\7))
(test #f (digit-value #\a))

(test #\A (char-upcase #\a))
(test #\A (char-upcase #\A))
(test #\5 (char-upcase #\5))
(test #\z (char-downcase #\Z))
(test #\z (char-downcase #\z))
(test #\m (char-foldcase #\M))

(test #t (char-ci=? #\a #\A #\a))
(test #f (char-ci=? #\a #\b))
(test #t (char-ci<? #\a #\B #\c))
(test #f (char-ci<? #\a #\A))
(test #t (char-ci<=? #\a #\A #\b))
(test #t (char-ci>? #\Z #\y #\X))
(test #t (char-ci>=? #\z #\Z #\a))

(test "HELLO 123!" (string-upcase "Hello 123!"))
(test "hello 123!" (string-downcase "HeLLo 123!"))
(test "abc"        (string-foldcase "AbC"))

(test #t (string-ci=? "Hello" "HELLO" "hello"))
(test #f (string-ci=? "Hello" "World"))
(test #t (string-ci<? "abc" "ABD" "abe"))
(test #t (string-ci<? "ab" "ABC"))
(test #t (string-ci<=? "abc" "ABC" "abd"))
(test #t (string-ci>? "Zebra" "apple"))
(test #t (string-ci>=? "Foo" "foo" "bar"))

;; ------------------------------------------------------------------
;; 2. (scheme lazy)
;; ------------------------------------------------------------------
(test #f (promise? 42))
(test #t (promise? (delay 42)))
(test #t (promise? (make-promise 42)))
(test 42 (force 42))
(test 42 (force (make-promise 42)))

;; Memoization: body runs exactly once.
(let* ((count 0)
       (p (delay (begin (set! count (+ count 1)) (* count 10)))))
  (test 0 count)
  (test 10 (force p))
  (test 10 (force p))
  (test 1 count))

;; Iterative delay-force stream (constant space).
(define (stream-count-down n)
  (delay-force
   (if (= n 0)
       (delay 'done)
       (stream-count-down (- n 1)))))

(test 'done (force (stream-count-down 50)))

;; Re-entrant forcing (R7RS 4.2.5): first value to finish wins.
(let* ((x 0)
       (p #f))
  (set! p (delay (begin
                   (set! x (+ x 1))
                   (if (> x 1)
                       x
                       (force p)))))
  (test 2 (force p))
  (test 2 (force p)))

;; ------------------------------------------------------------------
;; 3. (srfi 133)
;; ------------------------------------------------------------------
(test #t (vector-empty? #()))
(test #f (vector-empty? #(1)))

(test #(0 2 4 6) (vector-unfold (lambda (i) (* i 2)) 4))
(test #(0 1 4 9) (vector-unfold-right (lambda (i) (* i i)) 4))

(test #(20 30)   (s133:vector-copy #(10 20 30 40) 1 3))
(test #(30 20)   (vector-reverse-copy #(10 20 30 40) 1 3))
(test #(1 2 3 4 5) (vector-append #(1 2) #() #(3 4 5)))
(test #(1 2 3 4) (vector-concatenate (list #(1 2) #(3 4))))
(test #(2 3 8 9) (vector-append-subvectors #(1 2 3 4) 1 3 #(7 8 9 10) 1 3))

(test #t (vector= = #(1 2 3) #(1 2 3) #(1 2 3)))
(test #f (vector= = #(1 2 3) #(1 2 4)))
(test #f (vector= = #(1 2) #(1 2 3)))

(test 15 (vector-fold + 0 #(1 2 3 4 5)))
(test '(1 2 3) (vector-fold-right (lambda (acc x) (cons x acc)) '() #(1 2 3)))
(test #(2 4 6) (s133:vector-map (lambda (x) (* x 2)) #(1 2 3)))
(test #(11 22 33) (s133:vector-map + #(1 2 3) #(10 20 30)))

(let ((v (vector 1 2 3 4)))
  (vector-map! (lambda (x) (+ x 10)) v)
  (test #(11 12 13 14) v))

(let ((sum 0))
  (s133:vector-for-each (lambda (x) (set! sum (+ sum x))) #(5 10 15))
  (test 30 sum))

(test 3 (vector-count even? #(1 2 3 4 5 6)))
(test #(1 3 6 10) (vector-cumulate + 0 #(1 2 3 4)))

(test 2  (vector-index even? #(1 3 4 5 6)))
(test #f (vector-index even? #(1 3 5)))
(test 4  (vector-index-right even? #(1 3 4 5 6)))
(test 1  (vector-skip odd? #(1 2 3 4)))
(test 3  (vector-skip-right odd? #(1 2 3 4 5)))

(define (int-cmp a b) (cond ((< a b) -1) ((> a b) 1) (else 0)))
(test 3  (vector-binary-search #(10 20 30 40 50) 40 int-cmp))
(test #f (vector-binary-search #(10 20 30 40 50) 35 int-cmp))

(test #t (vector-any even? #(1 3 4 5)))
(test #f (vector-any even? #(1 3 5)))
(test #t (vector-every positive? #(1 2 3)))
(test #f (vector-every positive? #(1 -2 3)))

(let-values (((part n) (vector-partition even? #(1 2 3 4 5 6))))
  (test #(2 4 6 1 3 5) part)
  (test 3 n))

(let ((v (vector 1 2 3 4 5)))
  (vector-swap! v 0 4)
  (test #(5 2 3 4 1) v)
  (vector-reverse! v 1 4)
  (test #(5 4 3 2 1) v)
  (s133:vector-fill! v 0 2 4)
  (test #(5 4 0 0 1) v))

;; Overlapping rightward vector-copy! and reverse-copy!
(let ((v (vector 1 2 3 4 5)))
  (vector-copy! v 2 v 0 3)
  (test #(1 2 1 2 3) v)
  (vector-reverse-copy! v 0 v 2 5)
  (test #(3 2 1 2 3) v))

(let ((v (make-vector 5 0)))
  (vector-unfold! (lambda (i) (* i 10)) v 1 4)
  (test #(0 10 20 30 0) v)
  (vector-unfold-right! (lambda (i) (+ i 1)) v 0 2)
  (test #(1 2 20 30 0) v))

(test '(4 3 2) (reverse-vector->list #(1 2 3 4 5) 1 4))
(test #(3 2 1) (reverse-list->vector '(1 2 3)))

(test-end)
