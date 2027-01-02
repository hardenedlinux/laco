;; SPDX-License-Identifier: GPL-3.0-or-later
;; (scheme time) -- R7RS-small time library (full tier).

(define-library (scheme time)
  (laco-tier full)
  (export current-jiffy jiffies-per-second current-second)
  (import (only (laco core) current-jiffy jiffies-per-second current-second)))
