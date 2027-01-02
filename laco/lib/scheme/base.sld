;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2026-2027
;;      "Mu Lei" known as "NalaGinrut" <mulei@gnu.org>
;;  Laco is free software: you can redistribute it and/or modify
;;  it under the terms of the GNU General Public License published
;;  by the Free Software Foundation, either version 3 of the License,
;;  or (at your option) any later version.

;; (scheme base) for laco / animula-ng.
;;
;; Special forms and VM primitives come from (laco core) under their own
;; names; what R7RS needs beyond them is written here in Scheme.  Calls of
;; the variadic arithmetic and of a few others compile to the binary
;; primitives directly (laco-inline); the procedures are used when passed as
;; values.
;;
;; Not provided (no VM support yet): call/cc, dynamic-wind with escapes,
;; string ports, symbol->string / string->symbol, number->string /
;; string->number, exact rationals beyond 16/16 bits, bignums.
;; `write' (scheme write) prints like `display'.

(define-library (scheme base)
  (laco-tier full kernel)
  (laco-category core)
  (export
   ;; syntax
   quote quasiquote unquote unquote-splicing lambda define set! if cond case
   and or when unless let let* letrec letrec* begin do define-syntax
   let-syntax letrec-syntax syntax-rules else => _ ...
   define-record-type parameterize
   ;; equivalence, types
   eq? eqv? equal? not boolean? boolean=? procedure? symbol? char? string?
   vector? bytevector? pair? null? list?
   ;; numbers
   + - * / = < > <= >= number? integer? rational? real? complex? exact?
   inexact? exact-integer? exact zero? positive? negative? odd? even?
   max min abs quotient remainder modulo gcd lcm floor ceiling truncate round
   floor-quotient floor-remainder truncate-quotient truncate-remainder
   floor/ truncate/
   numerator denominator square exact-integer-sqrt expt nan? infinite? finite?
   number->string string->number
   symbol->string string->symbol
   ;; pairs and lists
   cons car cdr set-car! set-cdr! caar cadr cdar cddr list make-list length
   append reverse list-tail list-ref list-set! list-copy memq memv member
   assq assv assoc
   ;; characters, strings
   char->integer integer->char char=? char<? char>? char<=? char>=?
   make-string string string-length string-ref string-set! string=? string<?
   string>? substring string-append string-copy string-copy! string-fill!
   string->list list->string string-map string-for-each
   ;; vectors, bytevectors
   vector make-vector vector-ref vector-set! vector-length vector->list
   list->vector vector-fill! vector-copy vector-map vector-for-each
   make-bytevector bytevector-length bytevector-u8-ref bytevector-u8-set!
   bytevector-copy bytevector-copy! bytevector-append
   utf8->string string->utf8
   ;; control
   map for-each values dynamic-wind make-parameter
   ;; exceptions
   error raise error-object? error-object-message
   error-object-irritants read-error? file-error?
   ;; metadata
   features)

  (cond-expand
   (animula-kernel)
   (else
    (export inexact apply call-with-values let-values let*-values
            define-values guard with-exception-handler raise-continuable
            rationalize newline
            eof-object eof-object?
            port? input-port? output-port? textual-port? binary-port?
            input-port-open? output-port-open?
            current-input-port current-output-port current-error-port
            open-input-string open-output-string get-output-string
            open-input-bytevector open-output-bytevector get-output-bytevector
            close-port close-input-port close-output-port call-with-port
            read-char peek-char write-char write-string
            read-u8 peek-u8 write-u8 write-bytevector)))

  (import (rename (laco core)
                  (apply %apply) (map %map) (for-each %for-each)
                  (append %append) (make-vector %make-vector)
                  (%string-append %string-append2)
                  (read-char %legacy-read-char)))

  (laco-inline
   (+ fold + 0) (* fold * 1) (- minus - 0) (/ minus / 1)
   (= chain =) (< chain <) (> chain >) (<= chain <=) (>= chain >=)
   (append direct append 2) (string-append direct %string-append 2))

  (cond-expand
   (animula-kernel)
   (else
    (laco-inline (apply direct apply 2) (map direct map 2)
                 (for-each direct for-each 2))))

  (begin
    ;; ------------------------------------------------------------------
    ;; R7RS-small (section 7.3 & 5.5) derived expression & record macros
    (define-syntax when
      (syntax-rules ()
        ((when test result1 result2 ...)
         (if test (begin result1 result2 ...)))))
    (define-syntax unless
      (syntax-rules ()
        ((unless test result1 result2 ...)
         (if test #f (begin result1 result2 ...)))))
    (define-syntax and
      (syntax-rules ()
        ((and) #t)
        ((and test) test)
        ((and test1 test2 ...)
         (if test1 (and test2 ...) #f))))
    (define-syntax or
      (syntax-rules ()
        ((or) #f)
        ((or test) test)
        ((or test1 test2 ...)
         (let ((x test1))
           (if x x (or test2 ...))))))
    (define-syntax cond
      (syntax-rules (else =>)
        ((cond (else result1 result2 ...))
         (begin result1 result2 ...))
        ((cond (test => result))
         (let ((temp test))
           (if temp (result temp))))
        ((cond (test => result) clause1 clause2 ...)
         (let ((temp test))
           (if temp
               (result temp)
               (cond clause1 clause2 ...))))
        ((cond (test)) test)
        ((cond (test) clause1 clause2 ...)
         (let ((temp test))
           (if temp temp (cond clause1 clause2 ...))))
        ((cond (test result1 result2 ...))
         (if test (begin result1 result2 ...)))
        ((cond (test result1 result2 ...) clause1 clause2 ...)
         (if test
             (begin result1 result2 ...)
             (cond clause1 clause2 ...)))))
    (define-syntax %case-test
      (syntax-rules ()
        ((%case-test key) #f)
        ((%case-test key d) (eqv? key 'd))
        ((%case-test key d1 d2 ...)
         (if (eqv? key 'd1) #t (%case-test key d2 ...)))))
    (define-syntax %case-clauses
      (syntax-rules (else =>)
        ((%case-clauses key) #f)
        ((%case-clauses key (else => result))
         (result key))
        ((%case-clauses key (else result1 result2 ...))
         (begin result1 result2 ...))
        ((%case-clauses key ((atoms ...) => result) clause ...)
         (if (%case-test key atoms ...)
             (result key)
             (%case-clauses key clause ...)))
        ((%case-clauses key ((atoms ...) result1 result2 ...) clause ...)
         (if (%case-test key atoms ...)
             (begin result1 result2 ...)
             (%case-clauses key clause ...)))))
    (define-syntax case
      (syntax-rules ()
        ((case key clause ...)
         (let ((atom-key key))
           (%case-clauses atom-key clause ...)))))
    (define-syntax let*
      (syntax-rules ()
        ((let* () body1 body2 ...)
         (let () body1 body2 ...))
        ((let* ((name1 val1)) body1 body2 ...)
         (let ((name1 val1)) body1 body2 ...))
        ((let* ((name1 val1) (name2 val2) ...) body1 body2 ...)
         (let ((name1 val1))
           (let* ((name2 val2) ...)
             body1 body2 ...)))))
    (define-syntax do
      (syntax-rules ()
        ((do ((var init step ...) ...)
             (test expr ...)
             command ...)
         (let loop ((var init) ...)
           (if test
               (begin #f expr ...)
               (begin
                 command ...
                 (loop (do "step" var step ...) ...)))))
        ((do "step" x) x)
        ((do "step" x y) y)))
    (define-syntax %record-size
      (syntax-rules ()
        ((%record-size acc) acc)
        ((%record-size acc f rest ...)
         (%record-size (+ acc 1) rest ...))))
    (define-syntax %record-fields
      (syntax-rules ()
        ((%record-fields idx (field accessor))
         (define (accessor r) (vector-ref r idx)))
        ((%record-fields idx (field accessor modifier))
         (begin
           (define (accessor r) (vector-ref r idx))
           (define (modifier r v) (vector-set! r idx v))))
        ((%record-fields idx (field accessor) rest1 rest ...)
         (begin
           (define (accessor r) (vector-ref r idx))
           (%record-fields (+ idx 1) rest1 rest ...)))
        ((%record-fields idx (field accessor modifier) rest1 rest ...)
         (begin
           (define (accessor r) (vector-ref r idx))
           (define (modifier r v) (vector-set! r idx v))
           (%record-fields (+ idx 1) rest1 rest ...)))))
    (define-syntax define-record-type
      (syntax-rules ()
        ((define-record-type name (ctor) pred)
         (begin
           (define tag (list 'name))
           (define name tag)
           (define (pred obj)
             (and (vector? obj)
                  (= (vector-length obj) 1)
                  (eq? (vector-ref obj 0) tag)))
           (define (ctor) (vector tag))))
        ((define-record-type name
           (ctor cfield ...)
           pred
           (field accessor modifier ...) ...)
         (begin
           (define tag (list 'name))
           (define name tag)
           (define (pred obj)
             (and (vector? obj)
                  (= (vector-length obj) (%record-size 1 field ...))
                  (eq? (vector-ref obj 0) tag)))
           (define ctor
             (let ((field #f) ...)
               (lambda (cfield ...)
                 (vector tag field ...))))
           (%record-fields 1 (field accessor modifier ...) ...)))))

    ;; ------------------------------------------------------------------
    ;; numbers
    (define (%fold2 op acc xs)
      (if (null? xs) acc (%fold2 op (op acc (car xs)) (cdr xs))))
    (define (%chain op xs)
      (cond ((null? xs) #t)
            ((null? (cdr xs)) #t)
            ((op (car xs) (cadr xs)) (%chain op (cdr xs)))
            (else #f)))
    (define (+ . xs) (%fold2 (lambda (a b) (+ a b)) 0 xs))
    (define (* . xs) (%fold2 (lambda (a b) (* a b)) 1 xs))
    (define (- x . xs)
      (if (null? xs) (- 0 x) (%fold2 (lambda (a b) (- a b)) x xs)))
    (define (/ x . xs)
      (if (null? xs) (/ 1 x) (%fold2 (lambda (a b) (/ a b)) x xs)))
    (define (= . xs) (%chain (lambda (a b) (= a b)) xs))
    (define (< . xs) (%chain (lambda (a b) (< a b)) xs))
    (define (> . xs) (%chain (lambda (a b) (> a b)) xs))
    (define (<= . xs) (%chain (lambda (a b) (<= a b)) xs))
    (define (>= . xs) (%chain (lambda (a b) (>= a b)) xs))
    (define (max x . xs)
      (%fold2 (lambda (a b) (if (< a b) b a)) x xs))
    (define (min x . xs)
      (%fold2 (lambda (a b) (if (< b a) b a)) x xs))
    (define (abs x) (if (< x 0) (- 0 x) x))
    (define (quotient a b) (truncate-quotient a b))
    (define (%gcd2 a b) (if (= b 0) (abs a) (%gcd2 b (remainder a b))))
    (define (gcd . xs) (%fold2 %gcd2 0 xs))
    (define (lcm . xs)
      (%fold2 (lambda (a b)
                (if (or (= a 0) (= b 0))
                    0
                    (abs (quotient (* a b) (%gcd2 a b)))))
              1 xs))
    (define (boolean=? a b . more)
      (if (not (eq? a b))
          #f
          (let lp ((xs more))
            (cond ((null? xs) #t)
                  ((eq? a (car xs)) (lp (cdr xs)))
                  (else #f)))))

    ;; ------------------------------------------------------------------
    ;; lists
    (define (caar x) (car (car x)))
    (define (cadr x) (car (cdr x)))
    (define (cdar x) (cdr (car x)))
    (define (cddr x) (cdr (cdr x)))
    (define (length l)
      (let lp ((l l) (n 0))
        (if (pair? l) (lp (cdr l) (+ n 1)) n)))
    (define (make-list n . fill)
      (let ((x (if (pair? fill) (car fill) #f)))
        (let lp ((n n) (acc '()))
          (if (<= n 0) acc (lp (- n 1) (cons x acc))))))
    (define (append . ls)
      (let lp ((ls ls))
        (cond ((null? ls) '())
              ((null? (cdr ls)) (car ls))
              (else (%append (car ls) (lp (cdr ls)))))))
    (define (reverse l)
      (let lp ((l l) (acc '()))
        (if (pair? l) (lp (cdr l) (cons (car l) acc)) acc)))
    (define (list-tail l k)
      (if (<= k 0) l (list-tail (cdr l) (- k 1))))
    (define (list-copy l)
      (if (pair? l) (cons (car l) (list-copy (cdr l))) l))
    (define (memq x l)
      (cond ((null? l) #f) ((eq? x (car l)) l) (else (memq x (cdr l)))))
    (define (memv x l)
      (cond ((null? l) #f) ((eqv? x (car l)) l) (else (memv x (cdr l)))))
    (define (member x l . o)
      (let ((same? (if (pair? o) (car o) (lambda (a b) (equal? a b)))))
        (let lp ((l l))
          (cond ((null? l) #f) ((same? x (car l)) l) (else (lp (cdr l)))))))
    (define (assq x l)
      (cond ((null? l) #f) ((eq? x (car (car l))) (car l)) (else (assq x (cdr l)))))
    (define (assv x l)
      (cond ((null? l) #f) ((eqv? x (car (car l))) (car l)) (else (assv x (cdr l)))))
    (define (assoc x l . o)
      (let ((same? (if (pair? o) (car o) (lambda (a b) (equal? a b)))))
        (let lp ((l l))
          (cond ((null? l) #f)
                ((same? x (car (car l))) (car l))
                (else (lp (cdr l)))))))

    ;; ------------------------------------------------------------------
    ;; control
    (define (%spread args)               ; (a b (c d)) -> (a b c d)
      (if (null? (cdr args)) (car args) (cons (car args) (%spread (cdr args)))))
    (define (%any-null? ls)
      (cond ((null? ls) #f) ((null? (car ls)) #t) (else (%any-null? (cdr ls)))))
    (define (%map1 f l)
      (if (pair? l) (cons (f (car l)) (%map1 f (cdr l))) '()))
    (define (%for-each1 f l)
      (when (pair? l) (f (car l)) (%for-each1 f (cdr l))))
    (cond-expand
     (animula-kernel
      (define (map f l . ls)
        (if (null? ls)
            (%map1 f l)
            (let lp ((ls (cons l ls)))
              (if (%any-null? ls)
                  '()
                  (error "map: several lists need apply, not in the kernel tier")))))
      (define (for-each f l . ls) (%for-each1 f l)))
     (else
      (define (apply f . args) (%apply f (%spread args)))
      (define (map f l . ls)
        (if (null? ls)
            (%map f l)
            (let lp ((ls (cons l ls)))
              (if (%any-null? ls)
                  '()
                  (cons (%apply f (%map1 car ls)) (lp (%map1 cdr ls)))))))
      (define (for-each f l . ls)
        (if (null? ls)
            (%for-each f l)
            (let lp ((ls (cons l ls)))
              (unless (%any-null? ls)
                (%apply f (%map1 car ls))
                (lp (%map1 cdr ls))))))))
    (define (values . xs) (%values xs))
    (cond-expand
     (animula-kernel
      (define (dynamic-wind before thunk after)
        (before)
        (let ((r (thunk))) (after) r)))
     (else))
    (define (make-parameter init . conv)
      (let ((value (if (pair? conv) ((car conv) init) init)))
        (lambda args
          (if (null? args)
              value
              (set! value (car args))))))
    (define-syntax parameterize
      (syntax-rules ()
        ((_ () body ...) (let () body ...))
        ((_ ((p v) rest ...) body ...)
         (let ((param p) (new v))
           (let ((old (param)))
             (param new)
             (let ((r (parameterize (rest ...) body ...)))
               (param old)
               r))))))

    ;; ------------------------------------------------------------------
    ;; multiple values
    (define-syntax let-values
      (syntax-rules ()
        ((_ () body ...) (let () body ...))
        ((_ ((formals expr) rest ...) body ...)
         (call-with-values (lambda () expr)
           (lambda formals (let-values (rest ...) body ...))))))
    (define-syntax let*-values
      (syntax-rules ()
        ((_ bindings body ...) (let-values bindings body ...))))
    (define-syntax %dv-set!
      (syntax-rules ()
        ((_ () l) #t)
        ((_ (v . vs) l) (begin (set! v (car l)) (%dv-set! vs (cdr l))))))
    (define-syntax define-values
      (syntax-rules ()
        ((_ (v ...) expr)
         (begin
           (define v #f) ...
           (call-with-values (lambda () expr)
             (lambda args (%dv-set! (v ...) args)))))))

    ;; ------------------------------------------------------------------
    ;; exceptions
    (define (error message . irritants) (%error message irritants))
    (define-syntax guard
      (syntax-rules ()
        ((_ (var clause ...) body ...)
         (%guard (lambda () body ...)
                 (lambda (var) (%guard-clauses var clause ...))))))
    (define-syntax %guard-clauses
      (syntax-rules (else =>)
        ((_ var) (raise var))
        ((_ var (else e ...)) (begin e ...))
        ((_ var (test => f) clause ...)
         (let ((t test)) (if t (f t) (%guard-clauses var clause ...))))
        ((_ var (test) clause ...)
         (let ((t test)) (if t t (%guard-clauses var clause ...))))
        ((_ var (test e ...) clause ...)
         (if test (begin e ...) (%guard-clauses var clause ...)))))

    ;; ------------------------------------------------------------------
    ;; characters and strings
    (define (char=? a b) (= (char->integer a) (char->integer b)))
    (define (char<? a b) (< (char->integer a) (char->integer b)))
    (define (char>? a b) (> (char->integer a) (char->integer b)))
    (define (char<=? a b) (<= (char->integer a) (char->integer b)))
    (define (char>=? a b) (>= (char->integer a) (char->integer b)))
    (define (make-string k . fill)
      (%make-string k (if (pair? fill) (car fill) #\space)))
    (define (string . chars) (list->string chars))
    (define (string-append . ss)
      (let lp ((ss ss))
        (cond ((null? ss) "")
              ((null? (cdr ss)) (car ss))
              (else (%string-append2 (car ss) (lp (cdr ss)))))))
    (define (string-copy s . o)
      (let ((start (if (pair? o) (car o) 0))
            (end (if (and (pair? o) (pair? (cdr o))) (cadr o) (string-length s))))
        (%string-copy s start end)))
    (define (string-copy! to at from . o)
      (let ((start (if (pair? o) (car o) 0))
            (end (if (and (pair? o) (pair? (cdr o))) (cadr o) (string-length from))))
        (%string-copy! to at from start end)))
    (define (string-fill! s c . o)
      (let ((start (if (pair? o) (car o) 0))
            (end (if (and (pair? o) (pair? (cdr o))) (cadr o) (string-length s))))
        (%string-fill! s c start end)))
    (define (string->list s)
      (let lp ((i (- (string-length s) 1)) (acc '()))
        (if (< i 0) acc (lp (- i 1) (cons (string-ref s i) acc)))))
    (define (%string-compare a b)        ; -1, 0, 1
      (let ((la (string-length a)) (lb (string-length b)))
        (let lp ((i 0))
          (cond ((and (= i la) (= i lb)) 0)
                ((= i la) -1)
                ((= i lb) 1)
                ((char<? (string-ref a i) (string-ref b i)) -1)
                ((char>? (string-ref a i) (string-ref b i)) 1)
                (else (lp (+ i 1)))))))
    (define (string<? a b) (< (%string-compare a b) 0))
    (define (string>? a b) (> (%string-compare a b) 0))
    (define (string-map f s) (list->string (map f (string->list s))))
    (define (string-for-each f s) (for-each f (string->list s)))

    ;; ------------------------------------------------------------------
    ;; vectors and bytevectors
    (define (make-vector k . fill)
      (%make-vector k (if (pair? fill) (car fill) #f)))
    (define (vector->list v . o)
      (let ((start (if (pair? o) (car o) 0))
            (end (if (and (pair? o) (pair? (cdr o))) (cadr o) (vector-length v))))
        (let lp ((i (- end 1)) (acc '()))
          (if (< i start) acc (lp (- i 1) (cons (vector-ref v i) acc))))))
    (define (list->vector l)
      (let ((v (%make-vector (length l) #f)))
        (let lp ((l l) (i 0))
          (if (pair? l)
              (begin (vector-set! v i (car l)) (lp (cdr l) (+ i 1)))
              v))))
    (define (vector-fill! v x . o)
      (let ((start (if (pair? o) (car o) 0))
            (end (if (and (pair? o) (pair? (cdr o))) (cadr o) (vector-length v))))
        (do ((i start (+ i 1))) ((>= i end)) (vector-set! v i x))))
    (define (vector-copy v . o)
      (let ((start (if (pair? o) (car o) 0))
            (end (if (and (pair? o) (pair? (cdr o))) (cadr o) (vector-length v))))
        (let ((r (%make-vector (- end start) #f)))
          (do ((i start (+ i 1))) ((>= i end) r)
            (vector-set! r (- i start) (vector-ref v i))))))
    (define (vector-map f v) (list->vector (map f (vector->list v))))
    (define (vector-for-each f v) (for-each f (vector->list v)))
    (define (make-bytevector k . fill)
      (%make-bytevector k (if (pair? fill) (car fill) 0)))
    (define (bytevector-copy bv . o)
      (let ((start (if (pair? o) (car o) 0))
            (end (if (and (pair? o) (pair? (cdr o))) (cadr o) (bytevector-length bv))))
        (%bytevector-copy bv start end)))
    (define (bytevector-copy! to at from . o)
      (let ((start (if (pair? o) (car o) 0))
            (end (if (and (pair? o) (pair? (cdr o))) (cadr o) (bytevector-length from))))
        (%bytevector-copy! to at from start end)))
    (define (utf8->string bv . o)
      (let ((start (if (pair? o) (car o) 0))
            (end (if (and (pair? o) (pair? (cdr o))) (cadr o) (bytevector-length bv))))
        (let lp ((i (- end 1)) (acc '()))
          (if (< i start)
              (list->string acc)
              (lp (- i 1) (cons (integer->char (bytevector-u8-ref bv i)) acc))))))
    (define (string->utf8 s . o)
      (let* ((start (if (pair? o) (car o) 0))
             (end (if (and (pair? o) (pair? (cdr o))) (cadr o) (string-length s)))
             (bv (%make-bytevector (- end start) 0)))
        (do ((i start (+ i 1))) ((>= i end) bv)
          (bytevector-u8-set! bv (- i start) (char->integer (string-ref s i))))))

    ;; ------------------------------------------------------------------
    (cond-expand
     (animula-kernel)
     (else
      (define (close-input-port p) (close-port p))
      (define (close-output-port p) (close-port p))
      (define (call-with-port port proc)
        (if (not (port? port))
            (error "call-with-port: not a port" port)
            (let ((r (proc port)))
              (close-port port)
              r)))
      (define (read-char . o)
        (let ((p (if (pair? o) (car o) (current-input-port))))
          (if (and (input-port? p) (input-port-open? p))
              (%port-read-char p)
              (eof-object))))
      (define (peek-char . o)
        (let ((p (if (pair? o) (car o) (current-input-port))))
          (if (and (input-port? p) (input-port-open? p))
              (%port-peek-char p)
              (eof-object))))
      (define (read-u8 . o)
        (let ((p (if (pair? o) (car o) (current-input-port))))
          (if (and (input-port? p) (input-port-open? p))
              (%port-read-u8 p)
              (eof-object))))
      (define (peek-u8 . o)
        (let ((p (if (pair? o) (car o) (current-input-port))))
          (if (and (input-port? p) (input-port-open? p))
              (%port-peek-u8 p)
              (eof-object))))
      (define (write-char c . o)
        (let ((p (if (pair? o) (car o) (current-output-port))))
          (if (and (output-port? p) (output-port-open? p))
              (%port-write-char c p)
              #f)))
      (define (write-string s . o)
        (let ((p (if (pair? o) (car o) (current-output-port))))
          (if (and (output-port? p) (output-port-open? p))
              (%port-write-string s p)
              #f)))
      (define (write-u8 b . o)
        (let ((p (if (pair? o) (car o) (current-output-port))))
          (if (and (output-port? p) (output-port-open? p))
              (%port-write-u8 b p)
              #f)))
      (define (write-bytevector bv . o)
        (let ((p (if (pair? o) (car o) (current-output-port))))
          (if (and (output-port? p) (output-port-open? p))
              (%port-write-bytevector bv p)
              #f)))
      (define (newline . port)
        (if (pair? port)
            (%port-write-char #\newline (car port))
            (display "\n")))))
    (define (%digit->char d)
      (integer->char (if (< d 10) (+ 48 d) (+ 87 d))))
    (define (%char->digit c radix)
      (let ((k (char->integer c)))
        (cond
         ((and (>= k 48) (<= k 57))
          (let ((d (- k 48))) (if (< d radix) d #f)))
         ((and (>= k 97) (<= k 102))
          (let ((d (+ 10 (- k 97)))) (if (< d radix) d #f)))
         ((and (>= k 65) (<= k 70))
          (let ((d (+ 10 (- k 65)))) (if (< d radix) d #f)))
         (else #f))))
    (define (%int->str n radix)
      (if (= n 0)
          "0"
          (let ((neg? (< n 0)))
            (let loop ((v (if neg? (- n) n)) (acc '()))
              (if (= v 0)
                  (list->string (if neg? (cons #\- acc) acc))
                  (loop (quotient v radix)
                        (cons (%digit->char (remainder v radix)) acc)))))))
    (define (%real->str z)
      (cond
       ((nan? z) "+nan.0")
       ((infinite? z) (if (> z 0) "+inf.0" "-inf.0"))
       (else
        (let ((neg? (< z 0)))
          (let ((az (if neg? (- z) z)))
            (let ((ip (exact (truncate az))))
              (let ((frac (exact (round (* (- az ip) 1000000)))))
                (let ((fs (%int->str frac 10)))
                  (let ((pad (- 6 (string-length fs))))
                    (let ((zpad (make-string (if (> pad 0) pad 0) #\0)))
                      (string-append (if neg? "-" "")
                                     (%int->str ip 10)
                                     "."
                                     zpad
                                     fs)))))))))))
    (define (number->string z . o)
      (let ((radix (if (pair? o) (car o) 10)))
        (cond
         ((exact-integer? z) (%int->str z radix))
         ((and (exact? z) (rational? z))
          (string-append (%int->str (numerator z) radix)
                         "/"
                         (%int->str (denominator z) radix)))
         ((real? z) (%real->str z))
         (else (error "number->string: unsupported number" z)))))
    (define (%parse-uint s i end radix)
      (if (>= i end)
          #f
          (let loop ((k i) (acc 0))
            (if (>= k end)
                acc
                (let ((d (%char->digit (string-ref s k) radix)))
                  (if d
                      (loop (+ k 1) (+ (* acc radix) d))
                      #f))))))
    (define (%str-find-char s i end ch)
      (let loop ((k i))
        (cond
         ((>= k end) #f)
         ((char=? (string-ref s k) ch) k)
         (else (loop (+ k 1))))))
    (define (%parse-int-or-rat s i end radix)
      (let ((neg? (and (< i end) (char=? (string-ref s i) #\-)))
            (pos? (and (< i end) (char=? (string-ref s i) #\+))))
        (let ((start (if (or neg? pos?) (+ i 1) i)))
          (if (>= start end)
              #f
              (let ((slash (%str-find-char s start end #\/))
                    (dot (and (= radix 10) (%str-find-char s start end #\.))))
                (cond
                 (slash
                  (let ((num (%parse-uint s start slash radix))
                        (den (%parse-uint s (+ slash 1) end radix)))
                    (if (and num den (not (= den 0)))
                        (let ((r (/ num den))) (if neg? (- r) r))
                        #f)))
                 (dot
                  (let ((ip (if (= dot start) 0 (%parse-uint s start dot 10)))
                        (flen (- end (+ dot 1)))
                        (fp (if (= (+ dot 1) end)
                                0
                                (%parse-uint s (+ dot 1) end 10))))
                    (if (and ip fp (not (and (= dot start) (= (+ dot 1) end))))
                        (let ((val (inexact (+ ip (/ fp (expt 10 flen))))))
                          (if neg? (- val) val))
                        #f)))
                 (else
                  (let ((v (%parse-uint s start end radix)))
                    (if v (if neg? (- v) v) #f)))))))))
    (define (string->number s . o)
      (let ((end (string-length s))
            (base-radix (if (pair? o) (car o) 10)))
        (cond
         ((= end 0) #f)
         ((and (>= end 2) (char=? (string-ref s 0) #\#))
          (let ((p (char->integer (string-ref s 1))))
            (cond
             ((or (= p 98) (= p 66)) (%parse-int-or-rat s 2 end 2))
             ((or (= p 111) (= p 79)) (%parse-int-or-rat s 2 end 8))
             ((or (= p 100) (= p 68)) (%parse-int-or-rat s 2 end 10))
             ((or (= p 120) (= p 88)) (%parse-int-or-rat s 2 end 16))
             (else #f))))
         (else (%parse-int-or-rat s 0 end base-radix)))))
    (define (features)
      (cond-expand
       (animula-kernel '(r7rs laco animula ratios animula-kernel))
       (else '(r7rs laco animula ratios animula-full))))))
