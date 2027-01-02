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

;; (scheme read) -- pure-Scheme R7RS-small datum reader over AN_T_PORT.

(define-library (scheme read)
  (laco-tier full)
  (export read)
  (import (scheme base)
          (scheme char)
          (only (laco core) %make-read-error))
  (begin
    (define (%rerr msg)
      (raise (%make-read-error msg '())))
    (define (%delim? c)
      (or (eof-object? c)
          (char-whitespace? c)
          (memv c '(#\( #\) #\" #\;))))
    (define (%skip-line-comment p)
      (let ((c (read-char p)))
        (cond
         ((eof-object? c) #f)
         ((char=? c #\newline) #t)
         (else (%skip-line-comment p)))))
    (define (%skip-block-comment p depth)
      (let ((c (read-char p)))
        (cond
         ((eof-object? c) (%rerr "unterminated block comment"))
         ((and (char=? c #\|) (let ((n (peek-char p))) (and (char? n) (char=? n #\#))))
          (read-char p)
          (if (= depth 1) #t (%skip-block-comment p (- depth 1))))
         ((and (char=? c #\#) (let ((n (peek-char p))) (and (char? n) (char=? n #\|))))
          (read-char p)
          (%skip-block-comment p (+ depth 1)))
         (else (%skip-block-comment p depth)))))
    (define (%skip-ws p)
      (let ((c (peek-char p)))
        (cond
         ((eof-object? c) c)
         ((char-whitespace? c) (read-char p) (%skip-ws p))
         ((char=? c #\;) (read-char p) (%skip-line-comment p) (%skip-ws p))
         (else c))))
    (define (%read-token p acc)
      (let ((c (peek-char p)))
        (if (%delim? c)
            (list->string (reverse acc))
            (begin
              (read-char p)
              (%read-token p (cons c acc))))))
    (define (%read-string p acc)
      (let ((c (read-char p)))
        (cond
         ((eof-object? c) (%rerr "unterminated string"))
         ((char=? c #\") (list->string (reverse acc)))
         ((char=? c #\\)
          (let ((e (read-char p)))
            (cond
             ((eof-object? e) (%rerr "unterminated string escape"))
             ((char=? e #\n) (%read-string p (cons #\newline acc)))
             ((char=? e #\r) (%read-string p (cons #\return acc)))
             ((char=? e #\t) (%read-string p (cons #\tab acc)))
             ((char=? e #\\) (%read-string p (cons #\\ acc)))
             ((char=? e #\") (%read-string p (cons #\" acc)))
             (else (%read-string p (cons e acc))))))
         (else (%read-string p (cons c acc))))))
    (define (%read-char-lit p)
      (let ((c (read-char p)))
        (cond
         ((eof-object? c) (%rerr "unterminated character literal"))
         ((%delim? (peek-char p)) c)
         (else
          (let ((name (string-downcase (%read-token p (list c)))))
            (cond
             ((string=? name "space") #\space)
             ((string=? name "newline") #\newline)
             ((string=? name "tab") #\tab)
             ((string=? name "return") #\return)
             ((string=? name "null") (integer->char 0))
             ((string=? name "alarm") (integer->char 7))
             ((string=? name "backspace") (integer->char 8))
             ((string=? name "escape") (integer->char 27))
             ((string=? name "delete") (integer->char 127))
             ((and (>= (string-length name) 2)
                   (char=? (string-ref name 0) #\x))
              (let ((n (string->number (substring name 1 (string-length name)) 16)))
                (if n (integer->char n) (%rerr "bad hex char literal"))))
             (else (%rerr "unknown character name"))))))))
    (define (%read-list p)
      (let ((c (%skip-ws p)))
        (cond
         ((eof-object? c) (%rerr "unterminated list"))
         ((char=? c #\)) (read-char p) '())
         (else
          (let ((head (%read-datum p)))
            (let ((c2 (%skip-ws p)))
              (cond
               ((eof-object? c2) (%rerr "unterminated list"))
               ((char=? c2 #\.)
                (read-char p)
                (if (%delim? (peek-char p))
                    (let ((tail (%read-datum p)))
                      (let ((c3 (%skip-ws p)))
                        (if (and (char? c3) (char=? c3 #\)))
                            (begin (read-char p) (cons head tail))
                            (%rerr "expected closing paren after dot"))))
                    (let ((sym (string->symbol (%read-token p '(#\.)))))
                      (cons head (cons sym (%read-list p))))))
               (else (cons head (%read-list p))))))))))
    (define (%read-hash p)
      (let ((c (read-char p)))
        (cond
         ((eof-object? c) (%rerr "unexpected EOF after #"))
         ((or (char=? c #\t) (char=? c #\T))
          (if (%delim? (peek-char p)) #t (%rerr "bad #t literal")))
         ((or (char=? c #\f) (char=? c #\F))
          (if (%delim? (peek-char p)) #f (%rerr "bad #f literal")))
         ((char=? c #\\) (%read-char-lit p))
         ((char=? c #\() (list->vector (%read-list p)))
         ((char=? c #\|) (%skip-block-comment p 1) (%read-datum p))
         ((char=? c #\;) (%read-datum p) (%read-datum p))
         ((or (char=? c #\u) (char=? c #\U))
          (let ((c1 (read-char p)))
            (let ((c2 (read-char p)))
              (if (and (char? c1) (char=? c1 #\8) (char? c2) (char=? c2 #\())
                (let* ((xs (%read-list p))
                       (n (length xs))
                       (bv (make-bytevector n 0)))
                  (let lp ((i 0) (ys xs))
                    (if (null? ys)
                        bv
                        (let ((b (car ys)))
                          (if (and (exact-integer? b) (>= b 0) (<= b 255))
                              (begin (bytevector-u8-set! bv i b) (lp (+ i 1) (cdr ys)))
                              (%rerr "bytevector element out of range"))))))
                (%rerr "invalid #u syntax")))))
         ((or (char=? c #\b) (char=? c #\B)
              (char=? c #\o) (char=? c #\O)
              (char=? c #\d) (char=? c #\D)
              (char=? c #\x) (char=? c #\X))
          (let* ((tok (%read-token p (list c #\#)))
                 (n (string->number tok)))
            (if n n (%rerr "invalid radix number"))))
         (else (%rerr "unsupported # syntax")))))
    (define (%read-datum p)
      (let ((c (%skip-ws p)))
        (cond
         ((eof-object? c) c)
         ((char=? c #\() (read-char p) (%read-list p))
         ((char=? c #\)) (%rerr "unexpected closing paren"))
         ((char=? c #\") (read-char p) (%read-string p '()))
         ((char=? c #\') (read-char p) (list 'quote (%read-datum p)))
         ((char=? c #\`) (read-char p) (list 'quasiquote (%read-datum p)))
         ((char=? c #\,)
          (read-char p)
          (if (let ((n (peek-char p))) (and (char? n) (char=? n #\@)))
              (begin (read-char p) (list 'unquote-splicing (%read-datum p)))
              (list 'unquote (%read-datum p))))
         ((char=? c #\#) (read-char p) (%read-hash p))
         (else
          (let* ((tok (%read-token p '()))
                 (num (string->number tok)))
            (if num num (string->symbol tok)))))))
    (define (read . o)
      (let ((p (if (pair? o) (car o) (current-input-port))))
        (%read-datum p)))))
