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

;; (scheme process-context) -- R7RS-small minimal process-context stubs.

(define-library (scheme process-context)
  (laco-tier full)
  (export command-line exit emergency-exit
          get-environment-variable get-environment-variables)
  (import (scheme base))
  (begin
    (define (command-line) '())
    (define (exit . o) (if (pair? o) (car o) 0))
    (define (emergency-exit . o) (if (pair? o) (car o) 0))
    (define (get-environment-variable name) #f)
    (define (get-environment-variables) '())))
