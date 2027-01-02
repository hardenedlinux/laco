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
