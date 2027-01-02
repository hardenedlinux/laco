;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2026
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
