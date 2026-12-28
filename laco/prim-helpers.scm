;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Generated from animula-ng spec/isa-spec.scm by
;;; tools/gen-prim-table.scm.  Do not edit by hand.

(define-module (laco prim-helpers)
  #:export (*helper-abi* *helper-base* *helper-categories*
            *helper-primitives* *core-primitives*))

(define *helper-abi* 2)
(define *helper-base* 128)

;; ((category-name helper-name ...) ...)
(define *helper-categories*
  '(
    (learn %learn-ref learn-ewma-update! learn-ewma-zscore learn-ewma-mean learn-cms-add! learn-cms-query learn-cms-freq learn-cms-decay! learn-hist-add! learn-hist-quantile learn-hist-decay! learn-lin-score learn-lin-update! learn-state-hash learn-snapshot! learn-restore! learn-reference-hash)
    (model model-loaded? model-cost model-hash model-choose model-choose-ids)
    (event event-input event-input-text)))

;; (number name arity (arg-type ...) return-type)
(define *helper-primitives*
  '(
    (128 %learn-ref 1 (int) handle)
    (129 learn-ewma-update! 2 (handle int) unspec)
    (130 learn-ewma-zscore 2 (handle int) int)
    (131 learn-ewma-mean 1 (handle) int)
    (132 learn-cms-add! 3 (handle key int) unspec)
    (133 learn-cms-query 2 (handle key) int)
    (134 learn-cms-freq 2 (handle key) int)
    (135 learn-cms-decay! 1 (handle) unspec)
    (136 learn-hist-add! 2 (handle int) unspec)
    (137 learn-hist-quantile 2 (handle int) int)
    (138 learn-hist-decay! 1 (handle) unspec)
    (139 learn-lin-score 2 (handle i8-bytes) int)
    (140 learn-lin-update! 3 (handle i8-bytes int) unspec)
    (141 learn-state-hash 0 () bytes32)
    (142 learn-snapshot! 0 () unspec)
    (143 learn-restore! 0 () unspec)
    (144 learn-reference-hash 0 () bytes32)
    (145 model-loaded? 0 () bool)
    (146 model-cost 0 () int)
    (147 model-hash 0 () bytes32)
    (148 model-choose 1 (bytes) int)
    (149 model-choose-ids 2 (bytes obj) int)
    (150 event-input 0 () obj)
    (151 event-input-text 0 () bytes)))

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
    (205 integer->char 1)
    (206 actor-spawn 1)
    (207 actor-self 0)
    (208 actor-send! 2)
    (209 actor-recv! 1)
    (210 actor-yield! 0)
    (211 actor-watch-irq! 2)))
