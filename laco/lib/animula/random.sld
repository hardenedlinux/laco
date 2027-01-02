;; SPDX-License-Identifier: GPL-3.0-or-later
;; (animula random) -- Random number helpers over VOS primitives.

(define-library (animula random)
  (laco-tier full)
  (export
   random-bytes
   random-integer
   random-real)
  (import (scheme base)
          (only (laco core)
                random-bytes
                random-integer))
  (begin
    ;; Return an inexact real in [0.0, 1.0).
    (define (random-real)
      (/ (inexact (random-integer 1073741824))
         1073741824.0))))
