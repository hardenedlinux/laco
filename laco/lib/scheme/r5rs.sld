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

;; (scheme r5rs) -- R7RS-small R5RS compatibility re-exports.

(define-library (scheme r5rs)
  (laco-tier full)
  (export
   * + - / < <= = > >= abs acos and angle append apply asin atan
   boolean? caar cadr call-with-input-file call-with-output-file
   call-with-values car case cdr ceiling char->integer
   char-alphabetic? char-ci<=? char-ci<? char-ci=? char-ci>=? char-ci>?
   char-downcase char-lower-case? char-numeric? char-ready? char-upcase
   char-upper-case? char-whitespace? char<=? char<? char=? char>=? char>?
   char? close-input-port close-output-port complex? cond cons cos
   current-input-port current-output-port define define-syntax delay
   denominator display do dynamic-wind eof-object? eq? equal? eqv?
   even? exact? exp expt floor for-each force gcd imag-part inexact?
   input-port? integer->char integer? lambda lcm length let let*
   let-syntax letrec letrec-syntax list list->string list->vector
   list-ref list-tail list? log magnitude make-polar make-rectangular
   make-string make-vector map max member memq memv min modulo
   negative? newline not null? number->string number? numerator odd?
   open-input-file open-output-file or output-port? pair? peek-char
   positive? procedure? quasiquote quote quotient rational?
   rationalize read read-char real-part real? remainder reverse round
   set! set-car! set-cdr! sin sqrt string string->list string->number
   string->symbol string-append string-ci<=? string-ci<? string-ci=?
   string-ci>=? string-ci>? string-copy string-fill! string-length
   string-ref string-set! string<=? string<? string=? string>=? string>?
   string? substring symbol->string symbol? tan truncate values vector
   vector->list vector-fill! vector-length vector-ref vector-set!
   vector? write write-char zero?)
  (import (scheme base)
          (scheme char)
          (scheme cxr)
          (scheme file)
          (scheme inexact)
          (scheme complex)
          (scheme lazy)
          (scheme read)
          (scheme write)))
