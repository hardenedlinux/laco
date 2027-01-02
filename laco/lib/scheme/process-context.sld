;; SPDX-License-Identifier: GPL-3.0-or-later
;; (scheme process-context) -- R7RS-small minimal process-context stubs.

(define-library (scheme process-context)
  (laco-tier full)
  (export command-line exit emergency-exit
          get-environment-variable get-environment-variables)
  (import (scheme base))
  (begin
    (define (command-line) '())
    (define (exit . o) (if (pair? o) (car o) 0))
    (define (emergency-exit . o) (if (pair? o) (car o) 0))
    (define (get-environment-variable name) #f)
    (define (get-environment-variables) '())))
