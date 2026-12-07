;; (boom model) library: model query helpers when no model is attached.
(import (scheme base) (boom model) (chibi test))

(define (run-tests)
  (test-begin "boom model")

  (test #f (model-loaded?))
  (test 0 (model-cost))
  (test #f (model-hash))

  (test-end))

(run-tests)
