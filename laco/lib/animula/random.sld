;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2027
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

;; (animula random) -- Random number helpers over VOS primitives.

(define-library (animula random)
  (laco-tier full)
  (export
   random-bytes
   random-integer
   random-real)
  (import (scheme base)
          (only (laco core)
                random-bytes
                random-integer))
  (begin
    ;; Return an inexact real in [0.0, 1.0).
    (define (random-real)
      (/ (inexact (random-integer 1073741824))
         1073741824.0))))
