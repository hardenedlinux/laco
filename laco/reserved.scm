;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2025-2026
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

(define-module (laco reserved)
  #:export (is-reserved-symbol?))

;; NOTE: Core syntax forms and VM primitives; derived forms (cond, case,
;; and, or, when, unless, let*, do, define-record-type) are R7RS macros.
(define *reserved*
  `(quote quasiquote unquote unquote-splicing lambda lambda* if set!
          let letrec letrec* begin define define* delay
          let-syntax letrec-syntax syntax-rules define-syntax
          ,@(@@ (laco primitives) *prim-table*)))

(define (is-reserved-symbol? sym)
  (memq sym *reserved*))
