;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2026
;;      "Mu Lei" known as "NalaGinrut" <mulei@gnu.org>
;;  Laco is free software: you can redistribute it and/or modify
;;  it under the terms of the GNU General Public License published
;;  by the Free Software Foundation, either version 3 of the License,
;;  or (at your option) any later version.

;; SRFI 2: AND-LET* (guarded LET* special form).
;; Pure syntax-rules macro; zero extra runtime globals, valid in both full
;; and kernel tiers.
(define-library (srfi 2)
  (laco-tier full kernel)
  (laco-category control)
  (export and-let*)
  (import (only (laco core) define-syntax syntax-rules let if begin))
  (begin
    (define-syntax and-let*
      (syntax-rules ()
        ((_ ()) #t)
        ((_ () body1 body2 ...) (begin body1 body2 ...))
        ((_ ((var expr))) expr)
        ((_ ((expr))) expr)
        ((_ (var)) var)
        ((_ ((var expr) claw ...) body ...)
         (let ((var expr))
           (if var (and-let* (claw ...) body ...) #f)))
        ((_ ((expr) claw ...) body ...)
         (if expr (and-let* (claw ...) body ...) #f))
        ((_ (var claw ...) body ...)
         (if var (and-let* (claw ...) body ...) #f))))))
