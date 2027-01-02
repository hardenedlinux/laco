;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2026
;;      "Mu Lei" known as "NalaGinrut" <mulei@gnu.org>
;;  Laco is free software: you can redistribute it and/or modify
;;  it under the terms of the GNU General Public License published
;;  by the Free Software Foundation, either version 3 of the License,
;;  or (at your option) any later version.

;;  Laco is distributed in the hope that it will be useful,
;;  but WITHOUT ANY WARRANTY; without even the implied warranty of
;;  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
;;  GNU General Public License for more details.

;;  You should have received a copy of the GNU General Public License
;;  along with this program. If not, see <http://www.gnu.org/licenses/>.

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
