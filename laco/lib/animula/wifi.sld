;; SPDX-License-Identifier: GPL-3.0-or-later
;; (animula wifi) -- Wi-Fi station helpers over VOS primitives.

(define-library (animula wifi)
  (laco-tier full)
  (export
   wifi-connect!
   wifi-disconnect!
   wifi-status
   wifi-connected?)
  (import (scheme base)
          (only (laco core)
                wifi-connect!
                wifi-disconnect!
                wifi-status))
  (begin
    (define (wifi-connected?)
      (let ((st (wifi-status)))
        (if st (= st 2) #f)))))
