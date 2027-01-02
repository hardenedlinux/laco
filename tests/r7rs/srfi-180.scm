;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2027
;;      "Mu Lei" known as "NalaGinrut" <mulei@gnu.org>
;;  Laco is free software: you can redistribute it and/or modify
;;  it under the terms of the GNU General Public License published
;;  by the Free Software Foundation, either version 3 of the License,
;;  or (at your option) any later version.

;; (srfi 180) JSON streaming, fold, read, and write tests.

(import (scheme base) (srfi 180) (chibi test))

(define (jread s)
  (json-read (open-input-string s)))

(define (jwrite obj)
  (let ((p (open-output-string)))
    (json-write obj p)
    (get-output-string p)))

(define (jerr? thunk)
  (guard (e ((json-error? e) (string? (json-error-reason e)))
            (else #f))
    (thunk)
    #f))

(define (run-tests)
  (test-begin "srfi-180")

  ;; Primitives & null
  (test #t (json-null? (quote null)))
  (test #f (json-null? #f))
  (test (quote null) (jread " null "))
  (test #t (jread "true"))
  (test #f (jread "false"))
  (test 0 (jread "0"))
  (test -42 (jread " -42 "))
  (test 3.25 (jread "3.25"))
  (test 150.0 (jread "1.5e2"))
  (test "-0.5" (jwrite -0.5))
  (test "hi\n\"ok\"\t\\" (jread "\"hi\\n\\\"ok\\\"\\t\\\\\""))
  (test "A" (jread "\"\\u0041\""))
  (test #t (eof-object? (jread "   ")))

  ;; Containers: arrays -> vectors, objects -> symbol-keyed alists
  (test (vector) (jread "[]"))
  (test (quote ()) (jread "{}"))
  (test (vector 1 #t "a" (quote null)) (jread "[1, true, \"a\", null]"))
  (let ((obj (jread "{\"temp\":25,\"ok\":true,\"arr\":[1,2]}")))
    (test 25 (cdr (assq (quote temp) obj)))
    (test #t (cdr (assq (quote ok) obj)))
    (test (vector 1 2) (cdr (assq (quote arr) obj))))

  ;; Round-trip write
  (test "null" (jwrite (quote null)))
  (test "true" (jwrite #t))
  (test "false" (jwrite #f))
  (test "[]" (jwrite (vector)))
  (test "{}" (jwrite (quote ())))
  (test "[1,true,\"x\",null]" (jwrite (vector 1 #t "x" (quote null))))
  (test "{\"a\":1,\"b\":[2,3]}"
        (jwrite (list (cons (quote a) 1) (cons (quote b) (vector 2 3)))))

  ;; Streaming generator events
  (let ((gen (json-generator (open-input-string "{\"k\":[1,2]}"))))
    (test (quote object-start) (gen))
    (test "k" (gen))
    (test (quote array-start) (gen))
    (test 1 (gen))
    (test 2 (gen))
    (test (quote array-end) (gen))
    (test (quote object-end) (gen))
    (test #t (eof-object? (gen))))

  ;; Streaming fold (sum all integers in nested JSON)
  (let ((total
         (json-fold
          (lambda (v seed) (if (number? v) (+ v seed) seed))
          (lambda (seed) 0)
          (lambda (seed) seed)
          (lambda (seed) 0)
          (lambda (seed) seed)
          0
          (open-input-string "{\"a\":[10,20],\"b\":{\"c\":12}}"))))
    (test 42 total))

  ;; Streaming accumulator
  (let* ((p (open-output-string))
         (acc (json-accumulator p)))
    (acc (quote object-start))
    (acc "n")
    (acc 7)
    (acc (quote object-end))
    (test "{\"n\":7}" (get-output-string p)))

  ;; JSON lines reader
  (let ((gen (json-lines-read (open-input-string "1\n[2,3]\n{\"x\":4}\n"))))
    (test 1 (gen))
    (test (vector 2 3) (gen))
    (test (list (cons (quote x) 4)) (gen))
    (test #t (eof-object? (gen))))

  ;; Error handling + bounded nesting depth + char limit
  (test #t (jerr? (lambda () (jread "{bad"))))
  (test #t (jerr? (lambda () (jread "01"))))
  (test #t (jerr? (lambda ()
                    (parameterize ((json-nesting-depth-limit 4))
                      (jread "[[[[[1]]]]]")))))
  (test #t (jerr? (lambda ()
                    (parameterize ((json-number-of-character-limit 5))
                      (jread "\"123456\"")))))

  (test-end))

(run-tests)
