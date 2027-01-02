;; SPDX-License-Identifier: GPL-3.0-or-later
;; (animula pwm) -- PWM output helpers over VOS primitives.

(define-library (animula pwm)
  (laco-tier full)
  (export
   pwm-set!
   pwm-duty!
   pwm-off!)
  (import (scheme base)
          (only (laco core)
                pwm-set!))
  (begin
    ;; Set PWM duty cycle as integer percent (0..100) for a given period in ns.
    (define (pwm-duty! ch period-ns percent)
      (let ((p (cond ((< percent 0) 0)
                     ((> percent 100) 100)
                     (else percent))))
        (pwm-set! ch period-ns (quotient (* period-ns p) 100))))

    ;; Turn off PWM output on channel ch.
    (define (pwm-off! ch)
      (pwm-set! ch 0 0))))
