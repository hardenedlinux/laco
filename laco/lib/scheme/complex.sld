;; SPDX-License-Identifier: GPL-3.0-or-later
;; (scheme complex) -- R7RS-small complex arithmetic (full tier).

(define-library (scheme complex)
  (laco-tier full)
  (laco-category float)
  (export make-rectangular make-polar real-part imag-part magnitude angle)
  (import (only (laco core)
                make-rectangular make-polar real-part imag-part
                magnitude angle)))
