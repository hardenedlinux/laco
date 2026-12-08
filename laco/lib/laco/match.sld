;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2026
;;      "Mu Lei" known as "NalaGinrut" <mulei@gnu.org>
;;  Laco is free software: you can redistribute it and/or modify
;;  it under the terms of the GNU General Public License published
;;  by the Free Software Foundation, either version 3 of the License,
;;  or (at your option) any later version.
;;
;;  Laco is distributed in the hope that it will be useful, but WITHOUT
;;  ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
;;  or FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public
;;  License for more details.
;;
;;  You should have received a copy of the GNU General Public License
;;  along with this program. If not, see <http://www.gnu.org/licenses/>.

;; (laco match) -- compile-time S-expression pattern matching for animula-ng.
;;
;; Zero runtime globals and zero extra VM primitives; valid in both `full'
;; and `kernel' tiers.
;;
;; Compilation strategy (three cooperating layers):
;;   1. Single-pass CPS + deferred accessors (`laco/match-compile.scm'):
;;      Each pattern tests and binds in a single traversal without a
;;      separate test wrapper closure or redundant car/cdr/vector-ref
;;      instructions.  Wildcards (`_') emit zero accessors, single-use
;;      checks inline car/cdr/vector-ref without temporary stack slots,
;;      symbols/booleans use O(1) `eq?', and plain `(var ...)' only checks
;;      proper-list structure without copying.
;;   2. Shared-prefix decision tree (`laco/match-compile.scm'):
;;      Adjacent clauses sharing common pair/tag/vector prefixes or uniform
;;      pure sub-structures are factored into one decision tree (tested
;;      once rather than once per clause), while strictly preserving
;;      top-to-bottom Scheme order across predicates, `or', `not', `...',
;;      wildcards, and `(=> fail)' backtracking.
;;   3. Backend Pop-Slide Tail-Block Merging (`laco/sasm-opt.scm'):
;;      Duplicate failure/fallback tail blocks emitted at differing stack
;;      depths are collapsed into a single shared tail block per function
;;      reached through a 1-byte-per-level `pop' slide ladder, keeping the
;;      bytecode compact while strictly satisfying Animula's verifier.
;;
;; Exported forms:
;;   (match expr clause ...)
;;   (match-lambda clause ...)
;;   (match-let ((pat expr) ...) body ...)
;;   (match-let* ((pat expr) ...) body ...)
;;
;; Clauses:
;;   (pat (=> fail) body ...)   -- explicit backtracking continuation
;;   (pat body ...)             -- standard clause
;;   (else body ...)            -- final catch-all clause
;;
;; Patterns:
;;   _                          -- wildcard
;;   var                        -- pattern variable
;;   #t | #f | num | char | str -- self-evaluating constant datum
;;   ()                         -- empty list
;;   'datum                     -- quoted datum (`eq?' for symbols, `equal?' otherwise)
;;   `qqpat                     -- quasiquote S-expr pattern (,pat / ,@rest)
;;   (? pred pat ...)           -- predicate guard + optional sub-patterns
;;   (and pat ...)              -- conjunction
;;   (or pat ...)               -- disjunction (all branches bind same vars)
;;   (not pat)                  -- negation (binds nothing)
;;   (pat ...) | (pat ___)      -- zero-or-more list repetition at list tail
;;   (p1 . p2)                  -- pair / proper list / dotted improper list
;;   #(p1 ...)                  -- fixed-length vector pattern

(define-library (laco match)
  (laco-tier full kernel)
  (laco-category control)
  (export match match-lambda match-let match-let*)
  (import (only (laco core)
                define-syntax syntax-rules
                lambda let begin %match-compile))
  (begin
    (define-syntax match
      (syntax-rules ()
        ((_ expr clause ...)
         (%match-compile expr clause ...))))

    (define-syntax match-lambda
      (syntax-rules ()
        ((_ clause ...)
         (lambda (v)
           (%match-compile v clause ...)))))

    (define-syntax %match-let-bind
      (syntax-rules ()
        ((_ () ((t e) ...) ((p tv) ...) body)
         (let ((t e) ...)
           (%match-let-match ((p tv) ...) body)))
        ((_ ((p e) rest ...) (te ...) (pt ...) body)
         (%match-let-bind (rest ...) (te ... (t e)) (pt ... (p t)) body))))

    (define-syntax %match-let-match
      (syntax-rules ()
        ((_ () body) body)
        ((_ ((p t) rest ...) body)
         (%match-compile t
           (p (%match-let-match (rest ...) body))))))

    (define-syntax match-let
      (syntax-rules ()
        ((_ () body1 body2 ...)
         (begin body1 body2 ...))
        ((_ ((pat expr) ...) body1 body2 ...)
         (%match-let-bind ((pat expr) ...) () () (begin body1 body2 ...)))))

    (define-syntax match-let*
      (syntax-rules ()
        ((_ () body1 body2 ...)
         (begin body1 body2 ...))
        ((_ ((pat expr) rest ...) body1 body2 ...)
         (%match-compile expr
           (pat (match-let* (rest ...) body1 body2 ...))))))))
