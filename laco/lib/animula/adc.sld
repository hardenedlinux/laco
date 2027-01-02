;; SPDX-License-Identifier: GPL-3.0-or-later
;; (animula adc) -- ADC sampling helpers over VOS primitives.

(define-library (animula adc)
  (laco-tier full)
  (export
   adc-read)
  (import (scheme base)
          (only (laco core)
                adc-read)))
