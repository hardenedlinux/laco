;; SPDX-License-Identifier: GPL-3.0-or-later
;; (animula io) -- PWM, ADC, UART, and Watchdog helpers over VOS primitives.

(define-library (animula io)
  (laco-tier full)
  (export
   pwm-set!
   pwm-duty!
   adc-read
   uart-write!
   uart-read
   wdt-init!
   wdt-feed!)
  (import (scheme base)
          (only (laco core)
                pwm-set!
                adc-read
                uart-write!
                uart-read
                wdt-init!
                wdt-feed!))
  (begin
    ;; Set PWM duty cycle as integer percent (0..100) for a given period in ns.
    (define (pwm-duty! ch period-ns percent)
      (let ((p (cond ((< percent 0) 0)
                     ((> percent 100) 100)
                     (else percent))))
        (pwm-set! ch period-ns (quotient (* period-ns p) 100))))))
