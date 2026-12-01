;; (boom learn) library: define-learn declarations and learning helpers.
(import (scheme base) (boom learn) (chibi test))

(define-learn rate (ewma 4))
(define-learn seen (cms 6 2))
(define-learn lat  (hist (-10 0 10 100)))
(define-learn head (lin 4 655 64 -1000 1000))

(define (run-tests)
  (test-begin "boom learn")

  (learn-ewma-update! rate 100)
  (learn-ewma-update! rate 100)
  (test 100 (learn-ewma-mean rate))

  (learn-cms-add! seen "execve" 5)
  (learn-cms-add! seen 42 3)
  (test 5 (learn-cms-query seen "execve"))
  (test 3 (learn-cms-query seen 42))

  (learn-hist-add! lat -20)
  (learn-hist-add! lat 5)
  (learn-hist-add! lat 50)
  (test 2 (learn-hist-quantile lat 32768))

  (learn-lin-update! head #u8(1 2 3 4) 100)
  (test #t (> (learn-lin-score head #u8(1 2 3 4)) 0))

  (learn-snapshot!)
  (test #t (equal? (learn-state-hash) (learn-reference-hash)))
  (learn-cms-add! seen "execve" 99)
  (test #f (equal? (learn-state-hash) (learn-reference-hash)))
  (learn-restore!)
  (test #t (equal? (learn-state-hash) (learn-reference-hash)))
  (test 5 (learn-cms-query seen "execve"))

  (test-end))

(run-tests)
