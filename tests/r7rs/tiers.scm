;; Tests for library tier classification, (scheme inexact), (srfi 2), and
;; (srfi 26) in full tier.

(import (scheme base)
        (scheme inexact)
        (srfi 2)
        (srfi 26)
        (chibi test))

(test-begin "tiers-and-srfis")

;; cond-expand library availability in full tier
(test #t (cond-expand ((library (scheme inexact)) #t) (else #f)))
(test #t (cond-expand ((library (scheme write)) #t) (else #f)))
(test #t (cond-expand ((library (srfi 2)) #t) (else #f)))
(test #t (cond-expand ((library (srfi 26)) #t) (else #f)))

;; (scheme inexact) (full tier only)
(test #t (inexact? (inexact 4)))
(test #t (finite? (inexact 4)))
(test #f (nan? (inexact 4)))
(test #f (infinite? (inexact 4)))
(test #t (= (exact (sqrt 9)) 3))

;; (srfi 2): and-let*
(test #t (and-let* ()))
(test 7 (and-let* () 3 7))
(test 42 (and-let* ((x 42))))
(test #f (and-let* ((x #f))))
(test 3 (and-let* ((x 1) (y (+ x 2)))))
(test #f (and-let* ((x 1) (y #f) (z 99)) z))
(test 11 (and-let* (((> 5 3)) (x 10)) (+ x 1)))
(test #f (and-let* (((< 5 3)) (x 10)) (+ x 1)))
(test 7 (and-let* ((x 5) x) (+ x 2)))
(let ((x #f))
  (test #f (and-let* (x) 99)))

;; (srfi 26): cut and cute
(test 15 ((cut + 10 <>) 5))
(test 7 ((cut - <> 3) 10))
(test 6 ((cut - <> <>) 10 4))
(test 10 ((cut + 1 <> 3 <>) 2 4))
(define cut-rest-fn (cut list 1 <> <...>))
(test '(1 2 3 4) (cut-rest-fn 2 3 4))

;; cute evaluates non-slot expressions once at specialization time
(define cute-calls 0)
(define (cute-next) (set! cute-calls (+ cute-calls 1)) 10)
(define cute-fn (cute + (cute-next) <>))
(test 1 cute-calls)
(test 15 (cute-fn 5))
(test 18 (cute-fn 8))
(test 1 cute-calls)

(test-end)
