;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2026
;;      "Mu Lei" known as "NalaGinrut" <mulei@gnu.org>
;;  Laco is free software: you can redistribute it and/or modify
;;  it under the terms of the GNU General Public License published
;;  by the Free Software Foundation, either version 3 of the License,
;;  or (at your option) any later version.
;;
;;  Laco is distributed in the hope that it will be useful, but WITHOUT
;;  ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
;;  or FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public
;;  License for more details.
;;
;;  You should have received a copy of the GNU General Public License
;;  along with this program. If not, see <http://www.gnu.org/licenses/>.

;; R7RS-small (scheme lazy) for laco / animula-ng.
;; Implements R7RS 4.2.5 / 7.3 iterative memoizing promises (SRFI-45 semantics)
;; in pure Scheme with zero extra VM primitives; valid in `full' and `kernel'.

(define-library (scheme lazy)
  (laco-tier full kernel)
  (laco-category control)
  (export delay delay-force force make-promise promise?)
  (import (scheme base))
  (begin
    ;; A promise holds a single mutable box pair `(done? . value-or-thunk)'.
    ;; Sharing the box pair across iterative `delay-force' chains keeps space
    ;; bounded O(1) for lazy streams and handles re-entrant forcing safely.
    (define-record-type <promise>
      (%make-promise box)
      promise?
      (box promise-box set-promise-box!))

    (define (make-promise obj)
      (if (promise? obj)
          obj
          (%make-promise (cons #t obj))))

    (define-syntax delay-force
      (syntax-rules ()
        ((delay-force expr)
         (%make-promise (cons #f (lambda () expr))))))

    (define-syntax delay
      (syntax-rules ()
        ((delay expr)
         (delay-force (make-promise expr)))))

    (define (force p)
      (if (not (promise? p))
          p
          (let ((content (promise-box p)))
            (if (car content)
                (cdr content)
                (let* ((p2 ((cdr content)))
                       (content2 (promise-box p)))
                  (if (car content2)
                      (cdr content2)
                      (let ((target (if (promise? p2)
                                        (promise-box p2)
                                        (cons #t p2))))
                        (set-car! content2 (car target))
                        (set-cdr! content2 (cdr target))
                        (when (promise? p2)
                          (set-promise-box! p2 content2))
                        (force p))))))))))
