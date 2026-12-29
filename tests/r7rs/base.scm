;; (scheme base) features of laco/Animula: n-ary procedures, multiple
;; values, guard/error, assignment conversion, quoted data.
(import (scheme base) (scheme write) (scheme cxr) (scheme case-lambda)
        (chibi test))

(define (run-tests)
  (test-begin "r7rs base")

  ;; variadic and n-ary procedures
  (test '(11 22) (map + '(1 2) '(10 20)))
  (test 10 (apply + 1 2 '(3 4)))
  (test -5 (- 5))
  (test '(1 2 3) (append '(1) '(2) '(3)))
  (test "abc" (string-append "a" "b" "c"))
  (test '(2 3) ((lambda (a . r) r) 1 2 3))
  (test 3 (let ((f (case-lambda ((a) a) ((a b) (+ a b))))) (f 1 2)))

  ;; multiple values
  (test-values (values 1 2) (values 1 2))
  (test 3 (call-with-values (lambda () (values 1 2)) +))
  (test '(1 2) (let-values (((a b) (values 1 2))) (list a b)))
  (test 7 (let () (define-values (x y) (values 3 4)) (+ x y)))

  ;; errors
  (test "oops" (guard (e (#t (error-object-message e))) (error "oops" 1)))
  (test 42 (guard (e ((number? e) e)) (raise 42)))
  (test-error (car '()))
  (test 'caught (guard (e (#t 'caught)) (vector-ref (vector 1) 5)))

  ;; assignment conversion: set! of variables used by closures and loops
  (test 3 (let ((s 0)) (for-each (lambda (i) (set! s (+ s i))) '(0 1 2)) s))
  (test 3 (let ((s 0)) (do ((i 0 (+ i 1))) ((= i 3)) (set! s (+ s i))) s))
  (test 3 (let ((s 0)) (let lp ((i 0)) (when (< i 3) (set! s (+ s i)) (lp (+ i 1)))) s))
  (test 2 (let ((n 0)) (define (inc!) (set! n (+ n 1))) (inc!) (inc!) n))
  (test '(1 2) (let* ((n 0) (c (lambda () (set! n (+ n 1)) n))) (let* ((a (c)) (b (c))) (list a b))))

  ;; quoted data and vectors
  (test '#(0 1 2) (vector 0 1 2))
  (test 2 (vector-ref '#(0 1 2) 2))
  (test '(a (b #(c))) '(a (b #(c))))
  (test '#(0 1 4) (let ((v (make-vector 3 0))) (for-each (lambda (i) (vector-set! v i (* i i))) '(0 1 2)) v))
  (test 'b (cadr '(a b c)))

  ;; bytevector <-> string (utf8->string / string->utf8)
  (test '#u8(97 98 99) (string->utf8 "abc"))
  (test '#u8(98 99) (string->utf8 "abcd" 1 3))
  (test "abc" (utf8->string '#u8(97 98 99)))
  (test "bc" (utf8->string '#u8(97 98 99 100) 1 3))

  (test-end))

(run-tests)
