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

;; (srfi 180) -- JSON (RFC 8259) streaming generator, fold, reader, and writer.
;;
;; Uses an O(1)-VM-stack iterative explicit-stack state machine for both
;; parsing and serialization so deep/malicious payloads never overflow
;; constrained MCU call stacks.

(define-library (srfi 180)
  (laco-tier full)
  (laco-category data)
  (export
   json-number-of-character-limit
   json-nesting-depth-limit
   json-null?
   json-error?
   json-error-reason
   json-fold
   json-generator
   json-read
   json-lines-read
   json-sequence-read
   json-accumulator
   json-write)
  (import (scheme base) (scheme cxr))
  (begin
    ;; ------------------------------------------------------------------
    ;; Parameters and error condition
    ;; ------------------------------------------------------------------

    (define json-number-of-character-limit (make-parameter 65536))
    (define json-nesting-depth-limit (make-parameter 32))

    (define (json-null? obj)
      (eq? obj (quote null)))

    (define-record-type <json-error>
      (%make-json-error reason)
      json-error?
      (reason json-error-reason))

    (define (%jerr reason)
      (raise (%make-json-error reason)))

    ;; ------------------------------------------------------------------
    ;; Character reader: #(src is-port? peeked count limit)
    ;; ------------------------------------------------------------------

    (define (%make-reader rest)
      (let ((src (if (null? rest) (current-input-port) (car rest))))
        (vector src (input-port? src) #f 0 (json-number-of-character-limit))))

    (define (%rpeek r)
      (let ((pk (vector-ref r 2)))
        (if pk
            (car pk)
            (let ((c (if (vector-ref r 1)
                         (read-char (vector-ref r 0))
                         ((vector-ref r 0)))))
              (vector-set! r 2 (cons c (quote ())))
              c))))

    (define (%rread r)
      (let ((c (%rpeek r)))
        (vector-set! r 2 #f)
        (if (eof-object? c)
            c
            (let ((cnt (+ (vector-ref r 3) 1))
                  (lim (vector-ref r 4)))
              (if (and (number? lim) (> cnt lim))
                  (%jerr "maximum number of characters exceeded")
                  (begin
                    (vector-set! r 3 cnt)
                    c))))))

    (define (%ws? c)
      (and (char? c)
           (let ((k (char->integer c)))
             (or (= k 32) (= k 9) (= k 10) (= k 13)))))

    (define (%skip-ws r)
      (let ((c (%rpeek r)))
        (if (%ws? c)
            (begin (%rread r) (%skip-ws r))
            c)))

    (define (%digit? c)
      (and (char? c)
           (let ((k (char->integer c)))
             (and (>= k 48) (<= k 57)))))

    (define (%hex-digit c)
      (if (not (char? c))
          #f
          (let ((k (char->integer c)))
            (cond
             ((and (>= k 48) (<= k 57)) (- k 48))
             ((and (>= k 65) (<= k 70)) (- k 55))
             ((and (>= k 97) (<= k 102)) (- k 87))
             (else #f)))))

    (define (%read-hex4 r)
      (let* ((d0 (%hex-digit (%rread r)))
             (d1 (%hex-digit (%rread r)))
             (d2 (%hex-digit (%rread r)))
             (d3 (%hex-digit (%rread r))))
        (if (and d0 d1 d2 d3)
            (+ (* d0 4096) (* d1 256) (* d2 16) d3)
            (%jerr "invalid unicode escape"))))

    (define (%read-u-escape r)
      (let ((cp (%read-hex4 r)))
        (cond
         ((and (>= cp #xD800) (<= cp #xDBFF))
          (let* ((b1 (%rread r))
                 (b2 (%rread r)))
            (if (and (char? b1) (char=? b1 #\\)
                     (char? b2) (char=? b2 #\u))
                (let ((low (%read-hex4 r)))
                  (if (and (>= low #xDC00) (<= low #xDFFF))
                      (integer->char (+ #x10000
                                        (* (- cp #xD800) 1024)
                                        (- low #xDC00)))
                      (%jerr "invalid low surrogate")))
                (%jerr "missing low surrogate"))))
         ((and (>= cp #xDC00) (<= cp #xDFFF))
          (%jerr "unexpected low surrogate"))
         (else
          (integer->char cp)))))

    (define (%read-escape r)
      (let ((e (%rread r)))
        (if (eof-object? e)
            (%jerr "unterminated string escape")
            (cond
             ((char=? e #\") #\")
             ((char=? e #\\) #\\)
             ((char=? e #\/) #\/)
             ((char=? e #\b) (integer->char 8))
             ((char=? e #\f) (integer->char 12))
             ((char=? e #\n) (integer->char 10))
             ((char=? e #\r) (integer->char 13))
             ((char=? e #\t) (integer->char 9))
             ((char=? e #\u) (%read-u-escape r))
             (else (%jerr "invalid escape character"))))))

    (define (%read-str-loop r acc)
      (let ((c (%rread r)))
        (cond
         ((eof-object? c) (%jerr "unterminated string"))
         ((char=? c #\") (list->string (reverse acc)))
         ((char=? c #\\) (%read-str-loop r (cons (%read-escape r) acc)))
         ((< (char->integer c) 32) (%jerr "unescaped control character"))
         (else (%read-str-loop r (cons c acc))))))

    (define (%read-string r)
      (%rread r)
      (%read-str-loop r (quote ())))

    (define (%read-lit-loop r expected i n val)
      (if (>= i n)
          val
          (let ((c (%rread r)))
            (if (and (char? c) (char=? c (string-ref expected i)))
                (%read-lit-loop r expected (+ i 1) n val)
                (%jerr "invalid literal")))))

    (define (%read-int-digits r acc seen)
      (let ((c (%rpeek r)))
        (if (%digit? c)
            (%read-int-digits r (+ (* acc 10) (- (char->integer (%rread r)) 48)) #t)
            (if seen acc (%jerr "expected digit in number")))))

    (define (%read-frac-digits r acc scale seen)
      (let ((c (%rpeek r)))
        (if (%digit? c)
            (%read-frac-digits r
                               (+ (* acc 10) (- (char->integer (%rread r)) 48))
                               (* scale 10)
                               #t)
            (if seen (cons acc scale) (%jerr "expected digit in fraction")))))

    (define (%pow10 n acc)
      (if (<= n 0) acc (%pow10 (- n 1) (* acc 10))))

    (define (%read-num-sign r)
      (let ((c (%rpeek r)))
        (if (and (char? c) (char=? c #\-))
            (begin (%rread r) #t)
            #f)))

    (define (%read-num-int r)
      (let ((c (%rpeek r)))
        (cond
         ((and (char? c) (char=? c #\0))
          (%rread r)
          (if (%digit? (%rpeek r))
              (%jerr "leading zero in number")
              0))
         ((%digit? c)
          (%read-int-digits r 0 #f))
         (else (%jerr "invalid number")))))

    (define (%read-num-frac r)
      (let ((c (%rpeek r)))
        (if (and (char? c) (char=? c #\.))
            (begin (%rread r) (%read-frac-digits r 0 1 #f))
            #f)))

    (define (%read-num-exp-sign r)
      (let ((c (%rpeek r)))
        (cond
         ((and (char? c) (char=? c #\-)) (%rread r) -1)
         ((and (char? c) (char=? c #\+)) (%rread r) 1)
         (else 1))))

    (define (%read-num-exp r)
      (let ((c (%rpeek r)))
        (if (and (char? c) (or (char=? c #\e) (char=? c #\E)))
            (begin
              (%rread r)
              (let ((sgn (%read-num-exp-sign r)))
                (* sgn (%read-int-digits r 0 #f))))
            #f)))

    (define (%apply-exp base expv)
      (if (not expv)
          base
          (if (>= expv 0)
              (* base (inexact (%pow10 expv 1)))
              (/ base (inexact (%pow10 (- 0 expv) 1))))))

    (define (%read-number r)
      (let ((neg? (%read-num-sign r)))
        (let ((ival (%read-num-int r)))
          (let ((frac (%read-num-frac r)))
            (let ((expv (%read-num-exp r)))
              (let ((mag (if (and (not frac) (not expv))
                             ival
                             (%apply-exp
                              (if frac
                                  (+ (inexact ival)
                                     (/ (inexact (car frac)) (inexact (cdr frac))))
                                  (inexact ival))
                              expv))))
                (if neg? (- 0 mag) mag)))))))

    ;; ------------------------------------------------------------------
    ;; Streaming generator state: #(reader max-depth stack depth mode)
    ;; ------------------------------------------------------------------

    (define (%gen-after! st)
      (let ((stk (vector-ref st 2)))
        (if (null? stk)
            (vector-set! st 4 (quote done))
            (vector-set! st 4
                         (if (eq? (car stk) (quote array))
                             (quote arr-next)
                             (quote obj-next))))))

    (define (%gen-pop! st ev)
      (%rread (vector-ref st 0))
      (vector-set! st 2 (cdr (vector-ref st 2)))
      (vector-set! st 3 (- (vector-ref st 3) 1))
      (%gen-after! st)
      ev)

    (define (%gen-val! st)
      (let ((r (vector-ref st 0)))
        (let ((c (%skip-ws r)))
          (cond
           ((eof-object? c) (%jerr "unexpected end of input"))
           ((char=? c #\{)
            (if (>= (vector-ref st 3) (vector-ref st 1))
                (%jerr "maximum nesting depth exceeded")
                (begin
                  (%rread r)
                  (vector-set! st 2 (cons (quote object) (vector-ref st 2)))
                  (vector-set! st 3 (+ (vector-ref st 3) 1))
                  (vector-set! st 4 (quote obj-first))
                  (quote object-start))))
           ((char=? c #\[)
            (if (>= (vector-ref st 3) (vector-ref st 1))
                (%jerr "maximum nesting depth exceeded")
                (begin
                  (%rread r)
                  (vector-set! st 2 (cons (quote array) (vector-ref st 2)))
                  (vector-set! st 3 (+ (vector-ref st 3) 1))
                  (vector-set! st 4 (quote arr-first))
                  (quote array-start))))
           ((char=? c #\")
            (let ((v (%read-string r))) (%gen-after! st) v))
           ((char=? c #\t)
            (let ((v (%read-lit-loop r "true" 0 4 #t))) (%gen-after! st) v))
           ((char=? c #\f)
            (let ((v (%read-lit-loop r "false" 0 5 #f))) (%gen-after! st) v))
           ((char=? c #\n)
            (let ((v (%read-lit-loop r "null" 0 4 (quote null)))) (%gen-after! st) v))
           ((or (char=? c #\-) (%digit? c))
            (let ((v (%read-number r))) (%gen-after! st) v))
           (else (%jerr "unexpected character"))))))

    (define (%gen-obj-key! st)
      (let ((r (vector-ref st 0)))
        (let ((c (%skip-ws r)))
          (if (and (char? c) (char=? c #\"))
              (let ((k (%read-string r)))
                (vector-set! st 4 (quote obj-colon))
                k)
              (%jerr "expected string key in object")))))

    (define (%gen-next st)
      (let ((mode (vector-ref st 4))
            (r (vector-ref st 0)))
        (cond
         ((eq? mode (quote done)) (eof-object))
         ((eq? mode (quote start))
          (if (eof-object? (%skip-ws r))
              (begin (vector-set! st 4 (quote done)) (eof-object))
              (%gen-val! st)))
         ((eq? mode (quote arr-first))
          (let ((c (%skip-ws r)))
            (cond
             ((eof-object? c) (%jerr "unterminated array"))
             ((char=? c #\]) (%gen-pop! st (quote array-end)))
             (else (%gen-val! st)))))
         ((eq? mode (quote arr-next))
          (let ((c (%skip-ws r)))
            (cond
             ((eof-object? c) (%jerr "unterminated array"))
             ((char=? c #\]) (%gen-pop! st (quote array-end)))
             ((char=? c #\,) (%rread r) (%gen-val! st))
             (else (%jerr "expected ',' or ']' in array")))))
         ((eq? mode (quote obj-first))
          (let ((c (%skip-ws r)))
            (cond
             ((eof-object? c) (%jerr "unterminated object"))
             ((char=? c #\}) (%gen-pop! st (quote object-end)))
             (else (%gen-obj-key! st)))))
         ((eq? mode (quote obj-colon))
          (let ((c (%skip-ws r)))
            (if (and (char? c) (char=? c #\:))
                (begin (%rread r) (%gen-val! st))
                (%jerr "expected ':' after object key"))))
         ((eq? mode (quote obj-next))
          (let ((c (%skip-ws r)))
            (cond
             ((eof-object? c) (%jerr "unterminated object"))
             ((char=? c #\}) (%gen-pop! st (quote object-end)))
             ((char=? c #\,) (%rread r) (%gen-obj-key! st))
             (else (%jerr "expected ',' or '}' in object")))))
         (else (%jerr "internal parser state")))))

    (define (json-generator . rest)
      (let ((st (vector (%make-reader rest)
                        (json-nesting-depth-limit)
                        (quote ())
                        0
                        (quote start))))
        (lambda () (%gen-next st))))

    ;; ------------------------------------------------------------------
    ;; SRFI-180 `json-fold` (iterative)
    ;; ------------------------------------------------------------------

    (define (%fold-loop gen proc astart aend ostart oend seeds)
      (let ((ev (gen)))
        (cond
         ((eof-object? ev) (car seeds))
         ((eq? ev (quote array-start))
          (%fold-loop gen proc astart aend ostart oend (cons (astart (car seeds)) seeds)))
         ((eq? ev (quote array-end))
          (let ((v (aend (car seeds))))
            (%fold-loop gen proc astart aend ostart oend
                        (cons (proc v (cadr seeds)) (cddr seeds)))))
         ((eq? ev (quote object-start))
          (%fold-loop gen proc astart aend ostart oend (cons (ostart (car seeds)) seeds)))
         ((eq? ev (quote object-end))
          (let ((v (oend (car seeds))))
            (%fold-loop gen proc astart aend ostart oend
                        (cons (proc v (cadr seeds)) (cddr seeds)))))
         (else
          (%fold-loop gen proc astart aend ostart oend
                      (cons (proc ev (car seeds)) (cdr seeds)))))))

    (define (json-fold proc array-start array-end object-start object-end seed . rest)
      (let ((gen (if (null? rest) (json-generator) (json-generator (car rest)))))
        (%fold-loop gen proc array-start array-end object-start object-end (list seed))))

    ;; ------------------------------------------------------------------
    ;; SRFI-180 `json-read` (iterative)
    ;; ------------------------------------------------------------------

    (define (%read-push gen v fs)
      (if (null? fs)
          v
          (let ((top (car fs))
                (rest (cdr fs)))
            (if (eq? (car top) (quote arr))
                (%read-loop gen (cons (cons (quote arr) (cons v (cdr top))) rest))
                (let ((k (cadr top))
                      (al (cddr top)))
                  (if k
                      (%read-loop gen
                                  (cons (cons (quote obj)
                                              (cons #f (cons (cons (string->symbol k) v) al)))
                                        rest))
                      (%read-loop gen
                                  (cons (cons (quote obj) (cons v al)) rest))))))))

    (define (%read-loop gen fs)
      (let ((ev (gen)))
        (cond
         ((eof-object? ev) (%jerr "unexpected end of input"))
         ((eq? ev (quote array-start))
          (%read-loop gen (cons (cons (quote arr) (quote ())) fs)))
         ((eq? ev (quote array-end))
          (%read-push gen (list->vector (reverse (cdar fs))) (cdr fs)))
         ((eq? ev (quote object-start))
          (%read-loop gen (cons (cons (quote obj) (cons #f (quote ()))) fs)))
         ((eq? ev (quote object-end))
          (%read-push gen (reverse (cddr (car fs))) (cdr fs)))
         (else
          (%read-push gen ev fs)))))

    (define (json-read . rest)
      (let ((gen (if (null? rest) (json-generator) (json-generator (car rest)))))
        (let ((ev (gen)))
          (cond
           ((eof-object? ev) ev)
           ((eq? ev (quote array-start))
            (%read-loop gen (list (cons (quote arr) (quote ())))))
           ((eq? ev (quote object-start))
            (%read-loop gen (list (cons (quote obj) (cons #f (quote ()))))))
           (else ev)))))

    ;; ------------------------------------------------------------------
    ;; SRFI-180 `json-lines-read` & `json-sequence-read`
    ;; ------------------------------------------------------------------

    (define (json-lines-read . rest)
      (let ((src (if (null? rest) (current-input-port) (car rest))))
        (lambda () (json-read src))))

    (define (%skip-rs port)
      (let ((c (peek-char port)))
        (cond
         ((eof-object? c) c)
         ((or (= (char->integer c) 30) (%ws? c))
          (read-char port)
          (%skip-rs port))
         (else c))))

    (define (json-sequence-read . rest)
      (let ((src (if (null? rest) (current-input-port) (car rest))))
        (lambda ()
          (if (input-port? src)
              (if (eof-object? (%skip-rs src))
                  (eof-object)
                  (json-read src))
              (json-read src)))))

    ;; ------------------------------------------------------------------
    ;; Output helpers, `json-accumulator`, and iterative `json-write`
    ;; ------------------------------------------------------------------

    (define (%emit dst x)
      (if (output-port? dst)
          (if (char? x) (write-char x dst) (write-string x dst))
          (dst (if (char? x) (string x) x))))

    (define (%emit-str-loop dst s i n)
      (if (>= i n)
          (%emit dst #\")
          (let ((c (string-ref s i)))
            (let ((k (char->integer c)))
              (cond
               ((= k 34) (%emit dst "\\\""))
               ((= k 92) (%emit dst "\\\\"))
               ((= k 8)  (%emit dst "\\b"))
               ((= k 12) (%emit dst "\\f"))
               ((= k 10) (%emit dst "\\n"))
               ((= k 13) (%emit dst "\\r"))
               ((= k 9)  (%emit dst "\\t"))
               ((< k 32)
                (%emit dst "\\u00")
                (%emit dst (string-ref "0123456789abcdef" (quotient k 16)))
                (%emit dst (string-ref "0123456789abcdef" (modulo k 16))))
               (else (%emit dst c))))
            (%emit-str-loop dst s (+ i 1) n))))

    (define (%emit-str dst s)
      (%emit dst #\")
      (%emit-str-loop dst s 0 (string-length s)))

    (define (%emit-pos-int dst n)
      (let loop ((v n) (acc (quote ())))
        (if (= v 0)
            (%emit dst (list->string acc))
            (loop (quotient v 10)
                  (cons (integer->char (+ 48 (modulo v 10))) acc)))))

    (define (%emit-int dst n)
      (cond
       ((= n 0) (%emit dst #\0))
       ((< n 0) (%emit dst #\-) (%emit-pos-int dst (- 0 n)))
       (else (%emit-pos-int dst n))))

    (define (%emit-frac-loop dst f d)
      (if (and (> d 0) (> f 0))
          (begin
            (%emit dst (integer->char (+ 48 (quotient f d))))
            (%emit-frac-loop dst (modulo f d) (quotient d 10)))))

    (define (%emit-real dst x)
      (let ((neg? (< x 0)))
        (if neg? (%emit dst #\-))
        (let ((scaled (exact (round (* (if neg? (- 0 x) x) 1000000)))))
          (let ((ip (quotient scaled 1000000))
                (fp (modulo scaled 1000000)))
            (%emit-int dst ip)
            (if (> fp 0)
                (begin
                  (%emit dst #\.)
                  (%emit-frac-loop dst fp 100000)))))))

    (define (%emit-num dst x)
      (cond
       ((or (nan? x) (infinite? x))
        (%jerr "non-finite number in JSON"))
       ((exact-integer? x)
        (%emit-int dst x))
       (else (%emit-real dst x))))

    (define (%acc-before! st)
      (let ((stk (vector-ref st 1))
            (dst (vector-ref st 0)))
        (if (not (null? stk))
            (let ((top (car stk)))
              (cond
               ((eq? (car top) (quote arr))
                (if (cdr top) (%emit dst #\,))
                (set-cdr! top #t))
               ((eq? (car top) (quote obj-val))
                (%emit dst #\:)
                (set-car! top (quote obj-key))
                (set-cdr! top #t))
               (else (%jerr "expected object key")))))))

    (define (%acc-push st ev)
      (let ((dst (vector-ref st 0))
            (stk (vector-ref st 1)))
        (cond
         ((eof-object? ev)
          (if (not (null? stk)) (%jerr "unclosed JSON container")))
         ((eq? ev (quote array-start))
          (%acc-before! st)
          (%emit dst #\[)
          (vector-set! st 1 (cons (cons (quote arr) #f) stk)))
         ((eq? ev (quote array-end))
          (if (or (null? stk) (not (eq? (caar stk) (quote arr))))
              (%jerr "mismatched array-end"))
          (%emit dst #\])
          (vector-set! st 1 (cdr stk)))
         ((eq? ev (quote object-start))
          (%acc-before! st)
          (%emit dst #\{)
          (vector-set! st 1 (cons (cons (quote obj-key) #f) stk)))
         ((eq? ev (quote object-end))
          (if (or (null? stk) (not (eq? (caar stk) (quote obj-key))))
              (%jerr "mismatched object-end"))
          (%emit dst #\})
          (vector-set! st 1 (cdr stk)))
         ((and (not (null? stk)) (eq? (caar stk) (quote obj-key)))
          (if (not (or (string? ev) (symbol? ev)))
              (%jerr "object key must be string or symbol"))
          (if (cdar stk) (%emit dst #\,))
          (%emit-str dst (if (symbol? ev) (symbol->string ev) ev))
          (set-car! (car stk) (quote obj-val)))
         ((eq? ev (quote null)) (%acc-before! st) (%emit dst "null"))
         ((eq? ev #t) (%acc-before! st) (%emit dst "true"))
         ((eq? ev #f) (%acc-before! st) (%emit dst "false"))
         ((number? ev) (%acc-before! st) (%emit-num dst ev))
         ((string? ev) (%acc-before! st) (%emit-str dst ev))
         (else (%jerr "unsupported JSON value")))))

    (define (json-accumulator port-or-acc)
      (let ((st (vector port-or-acc (quote ()))))
        (lambda (ev) (%acc-push st ev))))

    ;; Iterative `json-write` work items:
    ;;   (val . x) | (arr vec idx len) | (obj alist first?)
    (define (%write-loop dst work)
      (if (not (null? work))
          (let ((item (car work))
                (rest (cdr work)))
            (cond
             ((eq? (car item) (quote val))
              (let ((x (cdr item)))
                (cond
                 ((eq? x (quote null)) (%emit dst "null") (%write-loop dst rest))
                 ((eq? x #t) (%emit dst "true") (%write-loop dst rest))
                 ((eq? x #f) (%emit dst "false") (%write-loop dst rest))
                 ((number? x) (%emit-num dst x) (%write-loop dst rest))
                 ((string? x) (%emit-str dst x) (%write-loop dst rest))
                 ((vector? x)
                  (%emit dst #\[)
                  (%write-loop dst (cons (list (quote arr) x 0 (vector-length x)) rest)))
                 ((null? x) (%emit dst "{}") (%write-loop dst rest))
                 ((pair? x)
                  (%emit dst #\{)
                  (%write-loop dst (cons (list (quote obj) x #t) rest)))
                 (else (%jerr "unsupported JSON object")))))
             ((eq? (car item) (quote arr))
              (let ((v (cadr item))
                    (i (caddr item))
                    (n (cadddr item)))
                (if (>= i n)
                    (begin (%emit dst #\]) (%write-loop dst rest))
                    (begin
                      (if (> i 0) (%emit dst #\,))
                      (%write-loop dst (cons (cons (quote val) (vector-ref v i))
                                             (cons (list (quote arr) v (+ i 1) n) rest)))))))
             ((eq? (car item) (quote obj))
              (let ((xs (cadr item))
                    (first? (caddr item)))
                (if (null? xs)
                    (begin (%emit dst #\}) (%write-loop dst rest))
                    (let ((entry (car xs)))
                      (if (not (pair? entry))
                          (%jerr "invalid object entry")
                          (let ((k (car entry)))
                            (if (not (or (symbol? k) (string? k)))
                                (%jerr "object key must be symbol or string")
                                (begin
                                  (if (not first?) (%emit dst #\,))
                                  (%emit-str dst (if (symbol? k) (symbol->string k) k))
                                  (%emit dst #\:)
                                  (%write-loop dst (cons (cons (quote val) (cdr entry))
                                                         (cons (list (quote obj) (cdr xs) #f)
                                                               rest)))))))))))
             (else (%jerr "internal writer state"))))))

    (define (json-write obj . rest)
      (let ((dst (if (null? rest) (current-output-port) (car rest))))
        (%write-loop dst (list (cons (quote val) obj)))))))
