;; SPDX-License-Identifier: GPL-3.0-or-later
;; (animula sys) -- System uptime, sleep, board id, and reset helpers.

(define-library (animula sys)
  (laco-tier full)
  (export
   uptime-ms
   sleep-us
   sleep-ms
   board-id
   reset!)
  (import (scheme base)
          (only (laco core)
                uptime-ms
                usleep
                get-board-id
                vm-reset!))
  (begin
    (define (sleep-us us)
      (usleep us))

    (define (sleep-ms ms)
      (usleep (* ms 1000)))

    (define (board-id)
      (get-board-id))

    (define (reset!)
      (vm-reset!))))
