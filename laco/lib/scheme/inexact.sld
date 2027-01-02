;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2020-2027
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
