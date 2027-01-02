;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2026-2027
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

;; (scheme file) -- R7RS-small file I/O built over native AN_T_PORT primitives.

(define-library (scheme file)
  (laco-tier full)
  (export
   file-exists?
   delete-file
   open-input-file
   open-binary-input-file
   open-output-file
   open-binary-output-file
   close-port
   close-input-port
   close-output-port
   port?
   input-port?
   output-port?
   textual-port?
   binary-port?
   input-port-open?
   output-port-open?
   eof-object
   eof-object?
   read-u8
   peek-u8
   read-bytevector
   read-char
   peek-char
   read-line
   read-string
   write-u8
   write-bytevector
   write-char
   write-string
   call-with-input-file
   call-with-output-file
   call-with-port)
  (import (scheme base)
          (only (laco core)
                %open-file-port
                %port-read-char
                %port-read-u8
                %port-peek-u8
                %bytevector-copy
                file-exists?
                delete-file))
  (begin
    (define (%open-mode path mode bin?)
      (let ((p (%open-file-port path mode bin?)))
        (if p
            p
            (error "cannot open file" path))))

    (define (open-input-file path)
      (%open-mode path 0 #f))

    (define (open-binary-input-file path)
      (%open-mode path 0 #t))

    (define (open-output-file path)
      (%open-mode path 1 #f))

    (define (open-binary-output-file path)
      (%open-mode path 1 #t))

    (define (%skip-lf! p)
      (let ((nb (%port-peek-u8 p)))
        (if (eof-object? nb)
            #f
            (if (= nb 10)
                (begin (%port-read-u8 p) #t)
                #f))))

    (define (%read-bv-loop p out i k)
      (if (>= i k)
          out
          (let ((b (%port-read-u8 p)))
            (if (eof-object? b)
                (if (= i 0)
                    (eof-object)
                    (%bytevector-copy out 0 i))
                (begin
                  (bytevector-u8-set! out i b)
                  (%read-bv-loop p out (+ i 1) k))))))

    (define (read-bytevector k p)
      (if (and (input-port? p) (input-port-open? p))
          (%read-bv-loop p (make-bytevector k 0) 0 k)
          (eof-object)))

    (define (%read-line-loop p acc)
      (let ((b (%port-read-u8 p)))
        (cond
         ((eof-object? b)
          (if (null? acc)
              (eof-object)
              (list->string (reverse acc))))
         ((= b 10)
          (list->string (reverse acc)))
         ((= b 13)
          (%skip-lf! p)
          (list->string (reverse acc)))
         (else
          (%read-line-loop p (cons (integer->char b) acc))))))

    (define (read-line p)
      (if (and (input-port? p) (input-port-open? p))
          (%read-line-loop p (quote ()))
          (eof-object)))

    (define (%read-str-loop p rem acc)
      (if (<= rem 0)
          (list->string (reverse acc))
          (let ((ch (%port-read-char p)))
            (if (eof-object? ch)
                (if (null? acc)
                    (eof-object)
                    (list->string (reverse acc)))
                (%read-str-loop p (- rem 1) (cons ch acc))))))

    (define (read-string k p)
      (if (and (input-port? p) (input-port-open? p))
          (%read-str-loop p k (quote ()))
          (eof-object)))

    (define (call-with-input-file path proc)
      (call-with-port (open-input-file path) proc))

    (define (call-with-output-file path proc)
      (call-with-port (open-output-file path) proc))))
