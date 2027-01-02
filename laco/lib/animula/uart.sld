;; SPDX-License-Identifier: GPL-3.0-or-later
;; (animula uart) -- UART serial helpers over VOS primitives.

(define-library (animula uart)
  (laco-tier full)
  (export
   uart-write!
   uart-read
   uart-write-string!)
  (import (scheme base)
          (only (laco core)
                uart-write!
                uart-read))
  (begin
    ;; Write a string over UART port.
    (define (uart-write-string! port s)
      (uart-write! port s))))
