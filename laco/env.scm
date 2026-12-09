;;  Copyright (C) 2020-2021
;;      "Mu Lei" known as "NalaGinrut" <NalaGinrut@gmail.com>
;;  This file is free software: you can redistribute it and/or modify
;;  it under the terms of the GNU General Public License as published by
;;  the Free Software Foundation, either version 3 of the License, or
;;  (at your option) any later version.

;;  This file is distributed in the hope that it will be useful,
;;  but WITHOUT ANY WARRANTY; without even the implied warranty of
;;  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;  GNU General Public License for more details.

;;  You should have received a copy of the GNU General Public License
;;  along with this program.  If not, see <http://www.gnu.org/licenses/>.

(define-module (laco env)
  #:use-module (laco utils)
  #:use-module (laco ast)
  #:use-module (laco types)
  #:use-module (laco primitives)
  #:use-module (laco records)
  #:export (env
            env?
            env-name env->name-string
            env-remove-fvar!
            env-remove-lvar!
            env-bindings env-bindings-set!
            env-prev env-prev-set!
            env-frees env-frees-set!

            toplevel?
            top-level-ref
            top-level-set!
            top-level-delete!
            top-level-for-each
            top-level->body-list

            extend-env!
            bindings-index
            current-branch-path
            pushed-local?
            local-removed!
            frees-index
            binding-exists?
            is-free-var?

            *top-level*
            new-env
            env-local-push!
            env->args

            closure-set!
            closure-ref

            register-as-recursive!
            is-recursive?

            lambda-has-vargs!
            lambda-has-vargs?
            lambda-rest!
            lambda-rest-ref

            no-free-var?))

;; NOTE:
;; 1. Only toplevel is used for storing actual value.
;; 2. We use closures to manage bindings, the env is defined for conversion.
;; 3. You can check existance in env, not referring the value from it.

(define-typed-record env
  (fields
   (name symbol?)
   (prev env? not)
   (bindings queue? not)
   (frees queue? not)))

(define-record-type toplevel (parent env) (fields definition))
(define (new-toplevel)
  (make-toplevel 'global #f #f #f (make-hash-table)))

(define* (new-env name #:optional (params '()) (frees '()))
  ;;(pk "new-env" name (map id-name params) (map id-name frees)) (read)
  (let ((bindings (list->queue params))
        (frees (list->queue frees)))
    (make-env name #f bindings frees)))

(define (env->name-string env)
  (symbol->string (env-name env)))

(define (env-remove-var! env var getter setter)
  (let ((vl (queue-slots (getter env))))
    (setter
     env
     (list->queue (filter (lambda (v) (not (id-eq? v var))) vl)))))

(define (env-remove-fvar! env fv)
  (env-remove-var! env fv env-frees env-frees-set!))

(define (env-remove-lvar! env lv)
  (env-remove-var! env lv env-bindings env-bindings-set!))

(define *top-level* (new-toplevel))

(define (sorted-top-level-entries)
  (sort (hash-map->list cons (toplevel-definition *top-level*))
        (lambda (a b)
          (string<? (symbol->string (car a)) (symbol->string (car b))))))

(define* (top-level->body-list #:optional (proc (lambda (v _) v)))
  (map (lambda (p) (proc (car p) (cdr p)))
       (sorted-top-level-entries)))

(define (top-level-ref k)
  (hash-ref (toplevel-definition *top-level*) k))

(define (top-level-set! k v)
  (hash-set! (toplevel-definition *top-level*) k v))

(define (top-level-delete! k)
  (hash-remove! (toplevel-definition *top-level*) k))

(define (top-level-for-each proc)
  (for-each (lambda (p) (proc (car p) (cdr p)))
            (sorted-top-level-entries)))

(define (extend-env! prev new)
  (env-prev-set! new prev))

(define (id-index env ref id)
  (and (env? env)
       (slot-index (ref env) (lambda (x) (id-eq? x id)))))

;; Locals pushed inside one arm of an `if' are never on the stack while the
;; other arm runs (each arm ends the activation, CPS).  An environment is one
;; flat list for the whole function, so a local's frame offset counts only
;; the bindings pushed on the same path of branch arms or on an enclosing
;; one.  current-branch-path is that path, innermost arm first; parameters
;; (not pushed with env-local-push!) are on every path.
(define current-branch-path (make-parameter '()))
(define *binding-path* (make-hash-table)) ; id name -> branch path

;; Locals whose binding was removed after closure conversion (a letfun
;; function lifted to a global): they occupy no frame slot.
(define *removed-locals* (make-hash-table))
(define (local-removed! id)
  (hash-set! *removed-locals* (id-name id) #t))
(define (removed-local? id)
  (and (id? id) (hash-ref *removed-locals* (id-name id))))

(define (pushed-local? id)
  ;; a local pushed in the body, not a parameter
  (and (id? id) (hash-ref *binding-path* (id-name id)) #t))

(define (binding-path id)
  (if (id? id) (hash-ref *binding-path* (id-name id) '()) '()))

(define (on-path? outer inner)
  ;; outer is inner itself or one of its enclosing paths
  (let lp ((p inner))
    (or (equal? p outer)
        (and (pair? p) (lp (cdr p))))))

(define (bindings-index env k)
  (and (env? env)
       (let ((kp (binding-path k)))
         (let lp ((bs (queue-slots (env-bindings env))) (i 0))
           (cond
            ((null? bs) #f)
            ((id-eq? (car bs) k) i)
            ((removed-local? (car bs)) (lp (cdr bs) i))
            ((on-path? (binding-path (car bs)) kp) (lp (cdr bs) (+ i 1)))
            (else (lp (cdr bs) i)))))))

(define (is-free-var? env k)
  ;;(pk "frees" (map (lambda (x) ((if (id? x) id-name primitive-name) x)) (car (env-frees env))) (id-name k))
  (id-index env env-frees k))

(define (frees-index env k)
  (let ((prev (env-prev env)))
    (cond
     ((and prev (not (toplevel? prev)))
      (cond
       ((bindings-index prev k)
        => (lambda (i) (values prev i)))
       (else (frees-index prev k))))
     (else #f))))

(define (binding-exists? env id)
  (let ((bindings (env-bindings env))
        (prev (env-prev env))
        (pred (lambda (x) (id-eq? x id))))
    (or (and bindings (slot-index bindings id))
        (and prev (binding-exists? prev id))
        (top-level-ref id))))

(define (env-ref env id)
  (binding-exists? env id))

(define (env-local-push! env id)
  (let ((bindings (env-bindings env)))
    (when (id? id)
      (hash-set! *binding-path* (id-name id) (current-branch-path)))
    (cond
     (bindings (queue-in! bindings id))
     (else
      (throw 'laco-error env-local-push! "Invalid local var `~a' in `~a'!"
             (id-name id) bindings)))))

(define (env->args env)
  ;;(hash-map->list (lambda (k _) k) (env-bindings env))
  (queue-slots (env-bindings env)))

(define *closure-lookup-table* (make-hash-table))
(define (closure-set! label bindings)
  (hash-set! *closure-lookup-table* label bindings))
(define (closure-ref label)
  ;; FIXME: Shouldn't create new env
  (hash-ref *closure-lookup-table* label (new-env label '())))

;; NOTE: We record all recursive functions in this table, rather than tag it in attr
;;       of each CPS node, since the CPS node may be eliminated
(define *recursive-table* (make-hash-table))
(define (register-as-recursive! sym)
  (hash-set! *recursive-table* sym #t))
(define (is-recursive? sym)
  (hash-ref *recursive-table* sym))

(define *lambda-table* (make-hash-table))
(define (lambda-has-vargs! sym val)
  (hash-set! *lambda-table* sym val))
(define (lambda-has-vargs? sym)
  (hash-ref *lambda-table* sym))

;; Functions with a rest parameter, by entry label (without a leading `#'):
;; label -> index of the rest parameter among the arguments (the continuation
;; is argument 0).  The VM folds the arguments from that index into a list
;; when the function is entered, so every call site, known or not, just
;; passes all arguments.
(define *lambda-rest* (make-hash-table))
(define (label-key label)
  (let ((s (if (symbol? label) (symbol->string label) label)))
    (if (and (> (string-length s) 0) (char=? (string-ref s 0) #\#))
        (substring s 1)
        s)))
(define (lambda-rest! label opt)
  (hash-set! *lambda-rest* (label-key label) opt))
(define (lambda-rest-ref label)
  (hash-ref *lambda-rest* (label-key label)))

(define (no-free-var? env)
  (queue-empty? (env-frees env)))
