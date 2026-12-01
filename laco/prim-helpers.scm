;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Generated from animula-ng spec/isa-spec.scm by
;;; tools/gen-prim-table.scm.  Do not edit by hand.

(define-module (laco prim-helpers)
  #:export (*helper-abi* *helper-base* *helper-primitives*
            *core-primitives*))

(define *helper-abi* 1)
(define *helper-base* 128)

;; (number name arity (arg-type ...) return-type)
(define *helper-primitives*
  '(
    (128 learn-ewma-make 1 (int) handle)
    (129 learn-ewma-update! 2 (handle int) unspec)
    (130 learn-ewma-zscore 2 (handle int) int)
    (131 learn-ewma-mean 1 (handle) int)
    (132 learn-cms-make 2 (int int) handle)
    (133 learn-cms-add! 3 (handle key int) unspec)
    (134 learn-cms-query 2 (handle key) int)
    (135 learn-cms-freq 2 (handle key) int)
    (136 learn-cms-decay! 1 (handle) unspec)
    (137 learn-hist-make 1 (int-list) handle)
    (138 learn-hist-add! 2 (handle int) unspec)
    (139 learn-hist-quantile 2 (handle int) int)
    (140 learn-hist-decay! 1 (handle) unspec)
    (141 learn-lin-make 5 (int int int int int) handle)
    (142 learn-lin-score 2 (handle i8-bytes) int)
    (143 learn-lin-update! 3 (handle i8-bytes int) unspec)
    (144 learn-state-hash 0 () bytes32)
    (145 learn-snapshot! 0 () unspec)
    (146 learn-restore! 0 () unspec)
    (147 learn-reference-hash 0 () bytes32)))

;; VM primitives numbered from 192 (R7RS support): (number name arity)
(define *core-primitives*
  '(
    (192 set-car! 2)
    (193 set-cdr! 2)
    (194 make-vector 2)
    (195 vector-ref 2)
    (196 vector-set! 3)
    (197 vector-length 1)
    (198 vector? 1)
    (199 %values 1)
    (200 call-with-values 2)
    (201 %guard 2)
    (202 exact 1)
    (203 inexact 1)
    (204 char->integer 1)
    (205 integer->char 1)))
