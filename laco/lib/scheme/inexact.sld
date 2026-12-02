;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2026
;;      "Mu Lei" known as "NalaGinrut" <mulei@gnu.org>
;;  Laco is free software: you can redistribute it and/or modify
;;  it under the terms of the GNU General Public License published
;;  by the Free Software Foundation, either version 3 of the License,
;;  or (at your option) any later version.

;; (scheme inexact) -- floating-point / inexact operations (full tier only;
;; disallowed in kernel tier where FPU use is forbidden).
(define-library (scheme inexact)
  (laco-tier full)
  (laco-category float)
  (export finite? infinite? nan? sqrt inexact)
  (import (only (laco core) finite? infinite? nan? sqrt inexact)))
