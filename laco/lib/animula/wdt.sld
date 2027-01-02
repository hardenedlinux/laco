;; SPDX-License-Identifier: GPL-3.0-or-later
;; (animula wdt) -- Hardware watchdog helpers over VOS primitives.

(define-library (animula wdt)
  (laco-tier full)
  (export
   wdt-init!
   wdt-feed!)
  (import (scheme base)
          (only (laco core)
                wdt-init!
                wdt-feed!)))
