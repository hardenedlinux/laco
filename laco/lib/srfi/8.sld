;; SPDX-License-Identifier: GPL-3.0-or-later
;; (srfi 8) -- receive: binding to multiple values.

(define-library (srfi 8)
  (laco-tier full)
  (export receive)
  (import (scheme base))
  (begin
    (define-syntax receive
      (syntax-rules ()
        ((_ formals expression body ...)
         (call-with-values (lambda () expression)
                           (lambda formals body ...)))))))
