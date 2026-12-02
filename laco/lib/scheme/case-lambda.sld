;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2026
;;      "Mu Lei" known as "NalaGinrut" <mulei@gnu.org>
;;  Laco is free software: you can redistribute it and/or modify
;;  it under the terms of the GNU General Public License published
;;  by the Free Software Foundation, either version 3 of the License,
;;  or (at your option) any later version.

;; (scheme case-lambda): dispatch on the number of arguments at run time.
(define-library (scheme case-lambda)
  (laco-tier full)
  (laco-category control)
  (export case-lambda)
  (import (scheme base))
  (begin
    (define-syntax case-lambda
      (syntax-rules ()
        ((_ clause ...)
         (lambda args (%case-lambda-dispatch args clause ...)))))
    (define-syntax %case-lambda-dispatch
      (syntax-rules ()
        ((_ args)
         (error "case-lambda: no clause for this number of arguments" args))
        ((_ args ((p ...) body ...) rest ...)
         (if (= (length args) (length '(p ...)))
             (apply (lambda (p ...) body ...) args)
             (%case-lambda-dispatch args rest ...)))
        ((_ args ((p ... . r) body ...) rest ...)
         (if (>= (length args) (length '(p ...)))
             (apply (lambda (p ... . r) body ...) args)
             (%case-lambda-dispatch args rest ...)))
        ((_ args (r body ...) rest ...)
         (apply (lambda r body ...) args))))))
