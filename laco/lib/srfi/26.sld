;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2026
;;      "Mu Lei" known as "NalaGinrut" <mulei@gnu.org>
;;  Laco is free software: you can redistribute it and/or modify
;;  it under the terms of the GNU General Public License published
;;  by the Free Software Foundation, either version 3 of the License,
;;  or (at your option) any later version.

;; SRFI 26: Notation for Specializing Parameters without Currying (cut / cute).
;; Pure syntax-rules macros; valid in both full and kernel tiers (note: `<...>'
;; expands to `apply', which is available in full tier only).
(define-library (srfi 26)
  (laco-tier full kernel)
  (laco-category control)
  (export cut cute)
  (import (only (laco core) define-syntax syntax-rules lambda let car cdr))
  (cond-expand
   (animula-kernel)
   (else
    (import (only (scheme base) apply))))
  (begin
    (define-syntax %cut-rest
      (syntax-rules ()
        ((_ () r (arg ...))
         (apply arg ... r))
        ((_ (s s2 ...) r args)
         (let ((s (car r)) (r2 (cdr r)))
           (%cut-rest (s2 ...) r2 args)))))
    (define-syntax %cut
      (syntax-rules (<> <...>)
        ((_ (slot ...) (arg ...))
         (lambda (slot ...) (arg ...)))
        ((_ (slot ...) (arg ...) <> rest ...)
         (%cut (slot ... x) (arg ... x) rest ...))
        ((_ (slot ...) (arg ...) <...>)
         (lambda rest-args (%cut-rest (slot ...) rest-args (arg ...))))
        ((_ (slot ...) (arg ...) expr rest ...)
         (%cut (slot ...) (arg ... expr) rest ...))))
    (define-syntax cut
      (syntax-rules ()
        ((_ slot-or-expr ...)
         (%cut () () slot-or-expr ...))))
    (define-syntax %cute
      (syntax-rules (<> <...>)
        ((_ () (slot ...) (arg ...))
         (lambda (slot ...) (arg ...)))
        ((_ ((v e) ...) (slot ...) (arg ...))
         (let ((v e) ...)
           (lambda (slot ...) (arg ...))))
        ((_ (bind ...) (slot ...) (arg ...) <> rest ...)
         (%cute (bind ...) (slot ... x) (arg ... x) rest ...))
        ((_ () (slot ...) (arg ...) <...>)
         (lambda rest-args (%cut-rest (slot ...) rest-args (arg ...))))
        ((_ ((v e) ...) (slot ...) (arg ...) <...>)
         (let ((v e) ...)
           (lambda rest-args (%cut-rest (slot ...) rest-args (arg ...)))))
        ((_ (bind ...) (slot ...) (arg ...) (f a ...) rest ...)
         (%cute (bind ... (t (f a ...))) (slot ...) (arg ... t) rest ...))
        ((_ (bind ...) (slot ...) (arg ...) atom rest ...)
         (%cute (bind ...) (slot ...) (arg ... atom) rest ...))))
    (define-syntax cute
      (syntax-rules ()
        ((_ slot-or-expr ...)
         (%cute () () () slot-or-expr ...))))))
