;; A minimal (chibi test) for running chibi-scheme's library tests with laco.
;; Only the forms the vendored tests use: test, test-assert, test-values,
;; test-error, test-begin, test-end.  A failure prints the expression, the
;; expected and the actual value; test-end prints the totals and the last
;; line is "PASS" or "FAIL" for scripts.
(define-library (chibi test)
  (export test test-assert test-values test-error test-begin test-end)
  (import (scheme base) (scheme write))
  (begin
    (define *pass* 0)
    (define *fail* 0)
    (define (test-begin name)
      (display "-- ") (display name) (newline))
    (define (report-fail what expect got)
      (set! *fail* (+ *fail* 1))
      (display "FAIL: ") (write what) (newline)
      (display "  expected: ") (write expect) (newline)
      (display "  got:      ") (write got) (newline))
    (define (check what expect got)
      (if (equal? expect got)
          (set! *pass* (+ *pass* 1))
          (report-fail what expect got)))
    (define (test-end . name)
      (display *pass*) (display " passed, ")
      (display *fail*) (display " failed") (newline)
      (display (if (= *fail* 0) "PASS" "FAIL")) (newline))
    (define (%test-error what thunk)
      (let ((raised (guard (e (#t #t)) (thunk) #f)))
        (if raised
            (set! *pass* (+ *pass* 1))
            (report-fail what 'an-error 'no-error)))))
  (begin
    (define-syntax test
      (syntax-rules ()
        ((_ name expect expr) (check 'expr expect expr))
        ((_ expect expr) (check 'expr expect expr))))
    (define-syntax test-assert
      (syntax-rules ()
        ((_ expr) (check 'expr #t (if expr #t #f)))))
    (define-syntax test-values
      (syntax-rules ()
        ((_ expect expr)
         (check 'expr
                (call-with-values (lambda () expect) list)
                (call-with-values (lambda () expr) list)))))
    (define-syntax test-error
      (syntax-rules ()
        ((_ expr) (%test-error 'expr (lambda () expr)))))))
