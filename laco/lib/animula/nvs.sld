;; SPDX-License-Identifier: GPL-3.0-or-later
;; (animula nvs) -- Persistent key-value storage over VOS primitives.

(define-library (animula nvs)
  (laco-tier full)
  (export
   nvs-get
   nvs-set!
   nvs-delete!
   nvs-get-string
   nvs-set-string!)
  (import (scheme base)
          (only (laco core)
                nvs-get
                nvs-set!
                nvs-delete!))
  (begin
    ;; Read a UTF-8/Latin-1 string value from NVS, or #f if missing.
    (define (nvs-get-string key)
      (let ((bv (nvs-get key)))
        (if bv
            (utf8->string bv)
            #f)))

    ;; Store a string value under key in NVS.
    (define (nvs-set-string! key str)
      (nvs-set! key str))))
