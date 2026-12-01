;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2020-2021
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

(define-module (laco lpass closure-capture-fv)
  #:use-module (laco types)
  #:use-module (laco object)
  #:use-module (laco utils)
  #:use-module (laco lir)
  #:use-module (laco pass)
  #:use-module (ice-9 match))

;; 1. Tag the captured free-vars
;; 2. Convert the captured free-var to local-var

;; Theory
;; 1. Every captured (free n m) will be converted to (local o), `o' is the index
;;    of free-var in the ordered capture queue.
;; 2. Every captured (free n m) will be recorded in the capture queue. And they'll
;;    be put as pushed constant before closure-capture instructions. So that we can
;;    capture free-vars in the runtime.
;; 3. Every (local m) will be fixed to (local (+ m capture-frame-size))
;; 4. In runtime, there's no free-var in the closure body, when (free n m) appears,
;;    it's used to capture free-vars and store to the environment of the closure.
;;    The offset of local-vars are fixed to fetch from either env or the stack.

(define need-capture? (make-parameter #f))
(define current-frees (make-parameter #f))
(define current-closure (make-parameter #f))

(define *closures* (make-hash-table))
;; the closures enclosing the current point, innermost first
(define closure-stack (make-parameter '()))

;; The value of free variable `name' (bound in frame `label') as seen where
;; closure `inner' is created, i.e. in its parent closure (if any).  A closure
;; is created and may run after the frames above it have gone (a
;; continuation called after a tail call reused its definer's frame), so it
;; must not reach them through the static link: if the variable is not a
;; local of the parent, the parent captures it too (and so on outwards), and
;; the inner closure copies it from the parent's environment.
(define (capture-source name label lexpr parents)
  (match parents
    (() lexpr)
    ((parent . grand)
     (let ((pc (hash-ref *closures* parent)))
       (cond
        ((not pc) lexpr)
        ((string=? label parent) lexpr)     ; a local of the parent itself
        ((not (hash-ref (insr-closure-frees pc) name)) lexpr)
        (else
         (unless (assq name (get-ordered-frees parent))
           (ordered-frees-add!
            parent
            (list name
                  (capture-source name label lexpr grand)
                  ;; where the parent is created: a local of an enclosing
                  ;; closure comes after that closure's captured values
                  (if (and (pair? grand) (string=? label (car grand)))
                      (list 'upper-local label (insr-free-offset lexpr))
                      (insr-free-offset lexpr)))))
         ;; the parent's environment slot of `name'
         (make-insr-local '() name 'push
                          (list (fvar->lvar-fixed-offset
                                 name parent
                                 (lambda (item) (eq? (car item) name))))
                          #t)))))))

;; NOTE;
;; The offset of the closure captured variables start from (local 0),
;; so we need to increase offset of locals starts from the size of closure frame.
;; NOTE:
;; There's no free vars before fix-offset, since they're all converted to locals.
;; NOTE:
;; The local-var converted from free-var will not be fixed.
(define (fix-local-offset lexpr)
  (match lexpr
    (($ insr-closure _ name _ frees body _)
     (parameterize ((current-closure name)
                    (need-capture? #t)
                    (current-frees frees))
       (insr-closure-body-set! lexpr (map fix-local-offset body)))
     lexpr)
    (($ insr-assign _ v e)
     (insr-assign-var-set! lexpr (fix-local-offset v))
     (insr-assign-expr-set! lexpr (fix-local-offset e))
     lexpr)
    (($ insr-label _ _ _ exprs)
     (insr-label-body-set! lexpr (map fix-local-offset exprs))
     lexpr)
    (($ insr-proc _ _ _ _ _ exprs)
     (insr-proc-body-set! lexpr (map fix-local-offset exprs))
     lexpr)
    (($ insr-local _ name _ offset _)
     (cond
      ((and (need-capture?) (not (hash-ref (current-frees) name)))
       (let ((fixed-offset (if (list? offset)
                               (car offset)
                               ;; captured values come first in the frame:
                               ;; as many as the closure really captures
                               (+ offset (length (get-ordered-frees
                                                  (current-closure)))))))
         ;;(pk "frees" (hash-map->list cons (current-frees)))
         ;;(pk "fixed tag" (current-closure) name offset fixed-offset) (read)
         (insr-local-offset-set! lexpr fixed-offset)
         lexpr))
      (else
       (when (list? offset)
         (insr-local-offset-set! lexpr (car offset)))
       lexpr)))
    (($ pair-object _ _ value)
     ;; pairs and vectors hold expressions like lists do
     (pair-object-value-set! lexpr (map fix-local-offset value))
     lexpr)
    (($ vector-object _ _ value)
     (vector-object-value-set! lexpr (map fix-local-offset value))
     lexpr)
    (($ list-object _ _ value)
     (list-object-value-set! lexpr (map fix-local-offset value))
     lexpr)
    (else lexpr)))

(define (ccfv lexpr)
  (match lexpr
    (($ insr-closure _ label _ frees body _)
     (hash-set! *closures* label lexpr)
     (parameterize ((current-closure label)
                    (need-capture? #t)
                    (current-frees frees)
                    (closure-stack (cons label (closure-stack))))
       ;; (pk "closure" label)
       ;; (pk "frees" (map id-name (car (current-frees)))) (read)
       (insr-closure-body-set! lexpr (map ccfv body)))
     lexpr)
    (($ insr-assign _ v e)
     (insr-assign-var-set! lexpr (ccfv v))
     (insr-assign-expr-set! lexpr (ccfv e))
     lexpr)
    (($ insr-label _ _ _ exprs)
     (insr-label-body-set! lexpr (map ccfv exprs))
     lexpr)
    (($ insr-proc _ _ _ _ _ exprs)
     (insr-proc-body-set! lexpr (map ccfv exprs))
     lexpr)
    (($ insr-free _ label name mode offset keep?)
     (cond
      ((is-named-let? name)
       ;; NOTE: For recursive named-let, we have keep the recursive fname free-var.
       ;; It stays a free-var access through the static link: when it is a
       ;; local of a closure, that closure's captured values come first in
       ;; its frame.
       (let ((upper-closure (hash-ref *closures* label)))
         (when (and upper-closure
                    (not (hash-ref (insr-closure-frees upper-closure) name)))
           (insr-free-offset-set! lexpr (list 'upper-local label offset))))
       lexpr)
      ((and (need-capture?) (hash-ref (current-frees) name))
       => (lambda (pattern)
            (match pattern
              ((? integer? local-offset)
               (let* ((captured-closures (is-captured-fv? (cons label name)))
                      (upper-closure (hash-ref *closures* label))
                      (fixed-free-offset
                       (cond
                        ;; A local (parameter or let) of the upper closure:
                        ;; in its frame the captured values come first, as
                        ;; fix-local-offset assumes for the upper closure's
                        ;; own references.
                        ((and upper-closure
                              (not (hash-ref (insr-closure-frees upper-closure)
                                             name)))
                         ;; resolved in codegen, when the upper closure's
                         ;; captures are all known
                         (list 'upper-local label offset))
                        ((and upper-closure (member label captured-closures))
                         (+ offset
                            (hash-count (lambda (_ v) (eq? v 'used))
                                        (insr-closure-frees upper-closure))))
                        (else offset))))
                 ;; NOTE:
                 ;; Fill the fixed offset, now the used free-vars number is
                 ;; confirmed.
                 (ordered-frees-add!
                  (current-closure)
                  (list name
                        (capture-source name label lexpr
                                        (cdr (closure-stack)))
                        fixed-free-offset))

                 ;; Convert free-var to local-var, count the fixed-offset by
                 ;; appearing order of the free-var.
                 ;;
                 ;; FIXME:
                 ;; We use a list to wrap (offset) to distinct the regular local-var
                 ;; and the free-var converted local-var, this is somehow an ugly
                 ;; approach, it's better to find a better way in the future.
                 (make-insr-local '() name mode
                                  (list
                                   (fvar->lvar-fixed-offset
                                    name
                                    (current-closure)
                                    (lambda (item)
                                      (eq? (car item) name))))
                                  keep?)))
              (else (throw 'laco-error 'closure-capture-fv
                           "Invalid pattern `~a' in ~a!" pattern name)))))
      (else lexpr)))
    (($ pair-object _ _ value)
     ;; pairs and vectors hold expressions like lists do
     (pair-object-value-set! lexpr (map ccfv value))
     lexpr)
    (($ vector-object _ _ value)
     (vector-object-value-set! lexpr (map ccfv value))
     lexpr)
    (($ list-object _ _ value)
     (list-object-value-set! lexpr (map ccfv value))
     lexpr)
    (else lexpr)))

(define-pass closure-capture-free-vars lexpr (fix-local-offset (ccfv lexpr)))
