;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2026
;;      "Mu Lei" known as "NalaGinrut" <mulei@gnu.org>
;;  Laco is free software: you can redistribute it and/or modify
;;  it under the terms of the GNU General Public License published
;;  by the Free Software Foundation, either version 3 of the License,
;;  or (at your option) any later version.

;; (scheme write).  The VM prints only in display style: `write' does not
;; quote strings or characters yet.
(define-library (scheme write)
  (laco-tier full)
  (laco-category io)
  (export display write write-shared write-simple write-string write-char)
  (import (rename (laco core) (display %display)))
  (laco-inline (display direct display 1) (write direct display 1)
               (write-string direct display 1) (write-char direct display 1))
  (begin
    (define (display x . port) (%display x))
    (define (write x . port) (%display x))
    (define (write-shared x . port) (%display x))
    (define (write-simple x . port) (%display x))
    (define (write-string s . port) (%display s))
    (define (write-char c . port) (%display c))))
