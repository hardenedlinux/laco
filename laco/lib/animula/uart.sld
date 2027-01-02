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

;; (animula uart) -- UART serial helpers over VOS primitives.

(define-library (animula uart)
  (laco-tier full)
  (export
   uart-write!
   uart-read
   uart-write-string!)
  (import (scheme base)
          (only (laco core)
                uart-write!
                uart-read))
  (begin
    ;; Write a string over UART port.
    (define (uart-write-string! port s)
      (uart-write! port s))))
