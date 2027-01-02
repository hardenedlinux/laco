;; SPDX-License-Identifier: GPL-3.0-or-later
;; (scheme inexact) -- floating-point / transcendental operations (full tier).

(define-library (scheme inexact)
  (laco-tier full)
  (laco-category float)
  (export
   finite? infinite? nan? sqrt inexact
   sin cos tan asin acos atan exp log)
  (import (scheme base)
          (only (laco core)
                finite? infinite? nan? sqrt inexact
                sin cos tan asin acos %atan1 %atan2 exp %log1))
  (begin
    (define (atan y . o)
      (if (pair? o)
          (%atan2 y (car o))
          (%atan1 y)))
    (define (log z . o)
      (if (pair? o)
          (/ (%log1 z) (%log1 (car o)))
          (%log1 z)))))
