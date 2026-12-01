;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2026
;;      "Mu Lei" known as "NalaGinrut" <mulei@gnu.org>
;;  Laco is free software: you can redistribute it and/or modify
;;  it under the terms of the GNU General Public License published
;;  by the Free Software Foundation, either version 3 of the License,
;;  or (at your option) any later version.

;;  Laco is distributed in the hope that it will be useful,
;;  but WITHOUT ANY WARRANTY; without even the implied warranty of
;;  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;  GNU General Public License for more details.

;;  You should have received a copy of the GNU General Public License
;;  along with this program. If not, see <http://www.gnu.org/licenses/>.

(define-module (laco assignment)
  #:use-module (ice-9 match)
  #:use-module ((srfi srfi-1) #:select (any append-map filter))
  #:export (assignment-convert))

;; Assignment conversion
;;
;; A closure keeps copies of the variables it captures (the frame it was
;; created in may be gone when it runs).  So a local variable that is
;; assigned with set! and also used inside a nested function -- a lambda,
;; the body of a named let or a do loop -- must be shared: it is kept in a
;; box, a pair whose car holds the value.
;;
;;   (let ((n 0)) (for-each (lambda (x) (set! n (+ n x))) l) n)
;;   ==>
;;   (let ((n (cons 0 '()))) (for-each (lambda (x) (set-car! n (+ n x))) l) (car n))
;;
;; Variables that are never assigned, or only used in the frame binding
;; them, are left alone, so ordinary code is unchanged.
;;
;; The input is the fully macro-expanded program of library mode (core and
;; derived forms the parser accepts).  Locals are first given unique names,
;; so that the boxing decision is a property of the name.

;; per local binding: assigned?, used from a nested function?, depth
(define (make-rec depth) (vector #f #f depth #t))
(define (rec-assigned! r) (vector-set! r 0 #t))
(define (rec-captured! r) (vector-set! r 1 #t))
(define (rec-depth r) (vector-ref r 2))
(define (rec-no-box! r) (vector-set! r 3 #f))
(define (rec-boxed? r)
  (and (vector-ref r 0) (vector-ref r 1) (vector-ref r 3)))

(define *recs* (make-parameter #f))     ; new name -> rec
(define *count* 0)

(define (fresh sym)
  (set! *count* (+ *count* 1))
  (string->symbol (string-append (symbol->string sym) "%a"
                                 (number->string *count*))))

;; bind symbols at depth: returns (values new-names new-env)
(define (bind syms env depth)
  (let lp ((s syms) (names '()) (env env))
    (if (null? s)
        (values (reverse names) env)
        (let ((n (fresh (car s))))
          (hash-set! (*recs*) n (make-rec depth))
          (lp (cdr s) (cons n names) (acons (car s) n env))))))

(define (formals->list f)
  (cond
   ((symbol? f) (list f))
   ((pair? f) (cons (car f) (formals->list (cdr f))))
   (else '())))

(define (rebuild-formals f names)
  (cond
   ((symbol? f) (car names))
   ((pair? f) (cons (car names) (rebuild-formals (cdr f) (cdr names))))
   (else f)))

(define (use! sym env depth assign?)
  (let ((n (assq-ref env sym)))
    (cond
     (n (let ((r (hash-ref (*recs*) n)))
          (when assign? (rec-assigned! r))
          (when (> depth (rec-depth r)) (rec-captured! r))
          n))
     (else sym))))

;; (do ((v init step) ...) (test res ...) body ...) as a named let
(define (do->named-let e)
  (match e
    (('do ((vars inits . steps) ...) (test . res) . body)
     (let ((lp (gensym "do-loop-")))
       `(let ,lp ,(map list vars inits)
          (if ,test
              ,(if (null? res) '(if #f #f) `(begin ,@res))
              (begin ,@body
                     (,lp ,@(map (lambda (v s) (if (null? s) v (car s)))
                                 vars steps)))))))))

;; ---------------------------------------------------------------------------
;; Pass 1: unique names for locals, and the facts about each of them
;; ---------------------------------------------------------------------------
(define (rn e env depth)
  (define (r x) (rn x env depth))
  (match e
    ((? symbol?) (use! e env depth #f))
    ((not (? pair?)) e)
    (('quote _) e)
    (('quasiquote x) (list 'quasiquote (rn-qq x env depth)))
    (('%%laco-template-value x) `(%%laco-template-value ,(r x)))
    (('set! (? symbol? v) x) `(set! ,(use! v env depth #t) ,(r x)))
    (((or 'lambda 'lambda*) formals . body)
     (let ((syms (formals->list formals)))
       (call-with-values (lambda () (bind syms env (+ depth 1)))
         (lambda (names env)
           `(,(car e) ,(rebuild-formals formals names)
             ,@(rn-body body env (+ depth 1)))))))
    (('let (? symbol? name) ((ks vs) ...) . body)
     (let ((inits (map r vs)))
       (call-with-values (lambda () (bind (list name) env depth))
         (lambda (lname env1)
           (rec-no-box! (hash-ref (*recs*) (car lname)))
           (call-with-values (lambda () (bind ks env1 (+ depth 1)))
             (lambda (names env2)
               `(let ,(car lname) ,(map list names inits)
                  ,@(rn-body body env2 (+ depth 1)))))))))
    (('let ((ks vs) ...) . body)
     (let ((inits (map r vs)))
       (call-with-values (lambda () (bind ks env depth))
         (lambda (names env)
           `(let ,(map list names inits) ,@(rn-body body env depth))))))
    (('let* () . body) `(let () ,@(rn-body body env depth)))
    (('let* ((k v) . more) . body)
     (r `(let ((,k ,v)) (let* ,more ,@body))))
    (((or 'letrec 'letrec*) ((ks vs) ...) . body)
     (call-with-values (lambda () (bind ks env depth))
       (lambda (names env)
         `(,(car e) ,(map (lambda (n v) (list n (rn v env depth))) names vs)
           ,@(rn-body body env depth)))))
    (('do . _) (r (do->named-let e)))
    (('cond clauses ...)
     `(cond ,@(map (lambda (c)
                     (match c
                       (('else . es) `(else ,@(map r es)))
                       ((t '=> f) `(,(r t) => ,(r f)))
                       ((es ...) (map r es))))
                   clauses)))
    (('case key clauses ...)
     `(case ,(r key)
        ,@(map (lambda (c)
                 (match c
                   ((d '=> f) `(,d => ,(r f)))
                   ((d . es) `(,d ,@(map r es)))))
               clauses)))
    (('begin . es) `(begin ,@(map r es)))
    (('define . _) (rn-define e env depth))
    (('define-syntax . _) e)
    ((f . args) (cons (r f) (map r args)))))

(define (rn-qq x env depth)
  (match x
    (('unquote y) (list 'unquote (rn y env depth)))
    (('unquote-splicing y) (list 'unquote-splicing (rn y env depth)))
    ((a . b) (cons (rn-qq a env depth) (rn-qq b env depth)))
    (else x)))

;; a define whose name is already bound in env (body or top level)
(define (rn-define e env depth)
  (match e
    (('define ((? pair? inner) . args) . body)
     ;; curried define: (define ((f a) b) ...)
     (rn-define `(define ,inner (lambda ,args ,@body)) env depth))
    (('define (name . formals) . body)
     (let ((n (use! name env depth #f)))
       (match (rn `(lambda ,formals ,@body) env depth)
         ((_ formals . body) `(define (,n . ,formals) ,@body)))))
    (('define name x) `(define ,(use! name env depth #f) ,(rn x env depth)))
    (('define name) `(define ,(use! name env depth #f)))))

(define (define-name d)
  (match d
    (('define (? pair? head) . _)
     (let lp ((h head)) (if (pair? h) (lp (car h)) h)))
    (('define name . _) name)))

;; internal defines (possibly in begin) at the head of a body
(define (body-defines body)
  (append-map (lambda (f)
                (match f
                  (('define . _) (list (define-name f)))
                  (('begin . es) (body-defines es))
                  (else '())))
              body))

(define (rn-body body env depth)
  (let ((names (body-defines body)))
    (call-with-values (lambda () (bind names env depth))
      (lambda (_ env)
        (map (lambda (f) (rn f env depth)) body)))))

;; ---------------------------------------------------------------------------
;; Pass 2: boxes
;; ---------------------------------------------------------------------------
(define (boxed? s)
  (and (symbol? s)
       (let ((r (hash-ref (*recs*) s)))
         (and r (rec-boxed? r)))))

(define (box-if v x) (if (boxed? v) `(cons ,x '()) x))

;; a body whose boxed parameters are boxed on entry
(define (box-params syms body)
  (let ((bs (filter boxed? syms)))
    (if (null? bs)
        body
        `((let ,(map (lambda (s) `(,s (cons ,s '()))) bs) ,@body)))))

(define (bx e)
  (match e
    ((? symbol?) (if (boxed? e) `(car ,e) e))
    ((not (? pair?)) e)
    (('quote _) e)
    (('quasiquote x) (list 'quasiquote (bx-qq x)))
    (('%%laco-template-value x) `(%%laco-template-value ,(bx x)))
    (('set! v x)
     (if (boxed? v) `(set-car! ,v ,(bx x)) `(set! ,v ,(bx x))))
    (((or 'lambda 'lambda*) formals . body)
     `(,(car e) ,formals
       ,@(box-params (formals->list formals) (map bx body))))
    (('let (? symbol? name) ((ks vs) ...) . body)
     `(let ,name ,(map (lambda (k v) (list k (bx v))) ks vs)
        ,@(box-params ks (map bx body))))
    (((or 'let 'letrec 'letrec*) ((ks vs) ...) . body)
     `(,(car e) ,(map (lambda (k v) (list k (box-if k (bx v)))) ks vs)
       ,@(map bx body)))
    (('cond clauses ...)
     `(cond ,@(map (lambda (c)
                     (match c
                       (('else . es) `(else ,@(map bx es)))
                       ((t '=> f) `(,(bx t) => ,(bx f)))
                       ((es ...) (map bx es))))
                   clauses)))
    (('case key clauses ...)
     `(case ,(bx key)
        ,@(map (lambda (c)
                 (match c
                   ((d '=> f) `(,d => ,(bx f)))
                   ((d . es) `(,d ,@(map bx es)))))
               clauses)))
    (('define (name . formals) . body)
     (if (boxed? name)
         `(define ,name (cons ,(bx `(lambda ,formals ,@body)) '()))
         `(define (,name . ,formals)
            ,@(box-params (formals->list formals) (map bx body)))))
    (('define name x) `(define ,name ,(box-if name (bx x))))
    (('define-syntax . _) e)
    ((f . args) (cons (bx f) (map bx args)))))

(define (bx-qq x)
  (match x
    (('unquote y) (list 'unquote (bx y)))
    (('unquote-splicing y) (list 'unquote-splicing (bx y)))
    ((a . b) (cons (bx-qq a) (bx-qq b)))
    (else x)))

;; top-level forms -> top-level forms
(define (assignment-convert forms)
  (parameterize ((*recs* (make-hash-table)))
    (let ((renamed (map (lambda (f) (rn f '() 0)) forms)))
      (if (any boxed? (hash-map->list (lambda (k v) k) (*recs*)))
          (map bx renamed)
          renamed))))
