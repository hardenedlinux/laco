;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2026-2027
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

;; SASM-level backend optimization: Pop-Slide Tail-Block Merging & dead
;; restore elimination.
;;
;; Motivation:
;;   LIR's `tail-return' compiles deeply nested decision chains (such as
;;   `(laco match)' or nested `if'/`cond') with a separate copy of the
;;   failure/tail block at every branch site, because intermediate `let'
;;   bindings cause each branch site to reach the failure path at a
;;   different stack depth `d', and the Animula VM verifier strictly
;;   requires every control-flow join point to have a single static stack
;;   depth.
;;
;; Algorithm (per top-level function):
;;   1. Run a conservative worklist abstract interpretation tracking static
;;      stack depth `d' and pending call-frame stack `pend', mirroring
;;      `animula-ng/core/verify.c'.  If any instruction or join state is
;;      unexpected, leave the function untouched.
;;   2. Identify jump-only (never fallen-through) pure tail blocks ending
;;      in a tail-call or `restore' (with empty `pend' and no `free' ops).
;;   3. Group identical tail blocks within the function.  For each group of
;;      size >= 2 whose highest referenced local index is `< d_min' (so
;;      popping the extra dead temporaries above `d_min' preserves every
;;      live local the tail block reads), emit one shared "pop-slide ladder"
;;      at the end of the function:
;;
;;        (branch-end tm-G-dmax) (prim-call 1 #t)   ; 1-byte pop: dmax -> dmax-1
;;        ...
;;        (branch-end tm-G-dmin)
;;        <single shared copy of tail block>
;;
;;      and redirect every `fjump'/`jump' that targeted a merged block at
;;      depth `d' to `tm-G-d'.  Every label in the ladder has an exact,
;;      unique static stack depth `d', satisfying the VM verifier while
;;      shrinking O(K * block_size) bytecode down to O(block_size + (dmax-dmin)).
;;   4. Drop strictly unreachable `(prim-call 14 #t)' (`restore') insns left
;;      immediately after tail calls (targeting animula-ng).

(define-module (laco sasm-opt)
  #:use-module (laco module)
  #:use-module (laco primitives)
  #:use-module (laco prim-helpers)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:export (optimize-sasm))

;; Primitive tier allowlist matching `an_prim_tier' in animula-ng
;; (`spec/isa-spec.scm' / `core/prim_table.h').
;; bit 0 = full tier, bit 1 = kernel tier.
(define *kernel-disallowed-prims*
  '(6   ; display
    7   ; apply
    15  ; reserved-1
    18  ; for-each
    19  ; map
    26  ; usleep
    27  ; device-configure!
    28  ; gpio-set!
    29  ; gpio-toggle!
    30  ; get-board-id
    34  ; read-char
    35  ; read-string
    36  ; read-line
    38  ; i2c-read-byte!
    39  ; i2c-write-byte!
    42  ; spi-transceive!
    43  ; i2c-read-list!
    44  ; i2c-write-list!
    45  ; with-exception-handler
    47  ; raise-continuable
    54  ; dynamic-wind
    70  ; i2c-read-bytevector!
    79  ; i2c-write-bytevector!
    85  ; rationalize
    103 ; sqrt
    106 ; gpio-get
    107 ; vm-reset!
    119 ; fill-rect!
    120 ; wait-frame
    121 ; key-down?
    200 ; call-with-values
    201 ; %guard
    203 ; inexact
    236 ; eof-object
    237 ; eof-object?
    238 ; port?
    239 ; input-port?
    240 ; output-port?
    241 ; textual-port?
    242 ; binary-port?
    243 ; input-port-open?
    244 ; output-port-open?
    245 ; current-input-port
    246 ; current-output-port
    247 ; current-error-port
    248 ; open-input-string
    249 ; open-output-string
    250 ; get-output-string
    251 ; open-input-bytevector
    252 ; open-output-bytevector
    253 ; get-output-bytevector
    254 ; %open-file-port
    255 ; close-port
    256 ; %port-read-char
    257 ; %port-peek-char
    258 ; %port-write-char
    259 ; %port-write-string
    260 ; %port-read-u8
    261 ; %port-peek-u8
    262 ; %port-write-u8
    263 ; %port-write-bytevector
    264 ; current-jiffy
    265 ; jiffies-per-second
    266 ; current-second
    267 ; sin
    268 ; cos
    269 ; tan
    270 ; asin
    271 ; acos
    272 ; %atan1
    273 ; %atan2
    274 ; exp
    275 ; %log1
    276 ; make-rectangular
    277 ; make-polar
    278 ; real-part
    279 ; imag-part
    280 ; magnitude
    281 ; angle
    287 ; %make-read-error
    290 ; random-bytes
    291 ; random-integer
    292 ; nvs-get
    293 ; nvs-set!
    294 ; nvs-delete!
    295 ; uptime-ms
    296 ; sched-me-to-os!
    ))

(define (prim-id->name pn)
  (if (and (>= pn 0) (< pn (length *prim-table*)))
      (or (list-ref *prim-table* pn) pn)
      pn))

(define (kernel-prim-allowed? pn)
  (and (>= pn 0)
       (< pn (length *prim-table*))
       (not (memv pn *kernel-disallowed-prims*))
       (let ((s (list-ref *prim-table* pn)))
         (and s (not (string-prefix? "reserved-" (symbol->string s)))))))

(define (validate-kernel-tier-insrs insrs)
  (for-each
   (lambda (insr)
     (match insr
       (('prim-call pn _)
        (unless (kernel-prim-allowed? pn)
          (throw 'laco-error 'tier
                 "primitive `~a' (id ~a) is not allowed in kernel tier"
                 (prim-id->name pn) pn)))
       (('push-prim-object pn)
        (unless (kernel-prim-allowed? pn)
          (throw 'laco-error 'tier
                 "primitive `~a' (id ~a) is not allowed in kernel tier"
                 (prim-id->name pn) pn)))
       (('push-real-object r)
        (throw 'laco-error 'tier
               "inexact number `~a' is not allowed in kernel tier" r))
       (('push-complex-object c)
        (when (or (inexact? (real-part c)) (inexact? (imag-part c)))
          (throw 'laco-error 'tier
                 "inexact complex number `~a' is not allowed in kernel tier" c)))
       (_ #f)))
   insrs))

;; Exact VM primitive arity table matching Animula ISA (`spec/isa-spec.scm').
;; Note: Guile's `procedure-minimum-arity' in (laco primitives) returns 0 for
;; variadic host operators like `+'/`='/`>=', whereas Animula VM primitives
;; have fixed stack arities.  Base primitives 0..121 come from the fixed ISA
;; table; helpers (128+) and R7RS core primitives (192+) are loaded directly
;; from the generated `(laco prim-helpers)' module.
(define *base-vm-prim-arities*
  #(0 1 2 2 2 2 1 2 1 2 2 2 2 2 0 0
    2 2 2 2 2 3 2 2 2 2 1 1 2 1 0 2
    1 1 0 1 0 1 3 4 1 1 4 3 3 2 1 1
    2 1 1 1 1 1 3 1 1 1 1 1 1 1 1 1
    1 1 1 1 1 1 3 1 2 1 2 3 3 5 2 3
    1 2 1 1 1 1 2 2 2 2 2 1 1 1 1 1
    1 1 1 1 1 1 1 1 1 2 1 0 2 1 1 2
    3 2 3 2 3 5 4 0 0 0))

(define *prim-arity-table*
  (let ((ht (make-hash-table)))
    (let lp ((i 0))
      (when (< i (vector-length *base-vm-prim-arities*))
        (hash-set! ht i (vector-ref *base-vm-prim-arities* i))
        (lp (+ i 1))))
    (for-each (lambda (h) (hash-set! ht (car h) (caddr h)))
              *helper-primitives*)
    (for-each (lambda (p) (hash-set! ht (car p) (caddr p)))
              *core-primitives*)
    ht))

(define (prim-arity-ref pn)
  (hash-ref *prim-arity-table* pn #f))

;; Extract entry-label -> arity from the `(global ...)' section.
(define (extract-proc-arities g-exprs)
  (let ((ht (make-hash-table)))
    (hash-set! ht '____principio 0)
    (for-each
     (lambda (e)
       (match e
         (('push-proc-object entry arity _)
          (when (integer? arity)
            (hash-set! ht entry arity)))
         (_ #f)))
     g-exprs)
    ht))

;; Split `(program ...)' into top-level `(label F) ... (label-end F)' segments
;; and trailing forms (such as `(halt)').
;; Returns a list of `(seg . insr-list)' or `(raw . form)'.
(define (split-program-segments p-exprs)
  (let lp ((xs p-exprs) (nest 0) (cur '()) (out '()))
    (cond
     ((null? xs)
      (reverse (if (null? cur) out (cons (cons 'raw (reverse cur)) out))))
     (else
      (let ((insr (car xs)))
        (match insr
          (('label _)
           (if (= nest 0)
               (lp (cdr xs) 1 (list insr) out)
               (lp (cdr xs) (+ nest 1) (cons insr cur) out)))
          (('label-end _)
           (cond
            ((= nest 1)
             (lp (cdr xs) 0 '()
                 (cons (cons 'seg (reverse (cons insr cur))) out)))
            ((> nest 1)
             (lp (cdr xs) (- nest 1) (cons insr cur) out))
            (else
             (lp (cdr xs) 0 '() (cons (cons 'raw insr) out)))))
          (_
           (if (> nest 0)
               (lp (cdr xs) nest (cons insr cur) out)
               (lp (cdr xs) 0 '() (cons (cons 'raw insr) out))))))))))

;; Rough encoded byte size of a SASM instruction for profitability checks.
(define (insr-byte-size insr)
  (match insr
    (('local i) (if (< i 32) 1 2))
    (('call-local _ _ keep?) (if keep? 1 2))
    (('prelude _ _ _) 2)
    (('global _) 2)
    (('global-call _) 2)
    (('global-assign _) 2)
    (('call-proc _ keep?) (if keep? 3 4))
    (('push-symbol-object _) 3)
    (('push-integer-object _) 6)
    (('push-boolean-true) 1)
    (('push-boolean-false) 1)
    (('push-char-object _) 2)
    (('push-prim-object _) 6)
    (('push-proc-object _ _ _) 6)
    (('prim-call pn keep?) (+ (if (> pn 15) 2 1) (if keep? 0 1)))
    (('fjump _) 3)
    (('jump _) 3)
    (_ 2)))

(define (block-byte-size insrs)
  (fold (lambda (i acc) (+ acc (insr-byte-size i))) 0 insrs))

;; Highest local index referenced by a tail block, or -1 if none.
(define (block-max-local insrs)
  (fold (lambda (i acc)
          (match i
            (('local idx) (max acc idx))
            (('call-local _ idx _) (max acc idx))
            (('local-assign idx) (max acc idx))
            (_ acc)))
        -1
        insrs))

;; True iff a SASM instruction is purely metadata (0 bytecode bytes).
(define (meta-insr? insr)
  (match insr
    ((or ('label _) ('label-end _) ('branch-end _) ('closure-end _)) #t)
    (_ #f)))

;; Collect all label names referenced in non-jump positions (proc entries,
;; closures, direct proc calls) so we never touch them.
(define (collect-non-jump-labels vec)
  (let ((ht (make-hash-table))
        (n (vector-length vec)))
    (let lp ((i 0))
      (when (< i n)
        (match (vector-ref vec i)
          (('push-proc-object entry _ _) (hash-set! ht entry #t))
          (('closure _ _ _ entry) (hash-set! ht entry #t))
          (('call-proc lbl _) (hash-set! ht lbl #t))
          (('free lbl _) (hash-set! ht lbl #t))
          (('call-free lbl _ _) (hash-set! ht lbl #t))
          (('free-assign lbl _) (hash-set! ht lbl #t))
          (_ #f))
        (lp (+ i 1))))
    ht))

;; Static stack-depth & reachability analysis on one top-level segment vector.
;; Returns `(values depth-vec pend-vec jump-in-vec fall-in-vec)' on success,
;; or `(values #f #f #f #f)' if anything looks non-standard (conservative abort).
(define (analyze-segment vec d0)
  (let* ((n (vector-length vec))
         (lbl->idx (make-hash-table))
         (depth (make-vector n #f))
         (pend (make-vector n #f))
         (jump-in (make-vector n #f))
         (fall-in (make-vector n #f))
         (work '())
         (abort? #f))
    ;; Map labels/branch-ends/closure-ends to their vector indices.
    (let lp ((i 0))
      (when (< i n)
        (match (vector-ref vec i)
          ((or ('label name) ('branch-end name) ('closure-end name))
           (hash-set! lbl->idx name i))
          (_ #f))
        (lp (+ i 1))))
    (define (visit! idx d p from-jump?)
      (cond
       ((or (< idx 0) (>= idx n) (< d 0))
        (set! abort? #t))
       (else
        (when from-jump? (vector-set! jump-in idx #t))
        (when (not from-jump?) (vector-set! fall-in idx #t))
        (let ((prev-d (vector-ref depth idx)))
          (cond
           ((not prev-d)
            (vector-set! depth idx d)
            (vector-set! pend idx p)
            (set! work (cons idx work)))
           ((or (not (= prev-d d))
                (not (equal? (vector-ref pend idx) p)))
            (set! abort? #t)))))))
    (visit! 0 d0 '() #t)
    (let loop ()
      (when (and (not abort?) (pair? work))
        (let* ((i (car work))
               (d (vector-ref depth i))
               (p (vector-ref pend i))
               (insr (vector-ref vec i)))
          (set! work (cdr work))
          (define (next! d2 p2)
            (when (< (+ i 1) n)
              (visit! (+ i 1) d2 p2 #f)))
          (match insr
            ;; Metadata: propagate state without marking fall-in from real code
            ;; if the current node itself was only reached via jump? No: if a
            ;; label sits inside a sequence of real instructions, `i' has
            ;; `fall-in' or `jump-in'. Propagating `(next! d p)' marks `i+1' as
            ;; fallen-into, except when `insr' is the opening `(label L)` of a
            ;; jump-only block, where `i` itself has `fall-in == #f`.
            ((or ('label _) ('label-end _) ('branch-end _) ('closure-end _))
             (next! d p))
            ((or ('local _) ('free _ _) ('global _)
                 ('push-integer-object _) ('push-real-object _)
                 ('push-rational-object _) ('push-complex-object _)
                 ('push-string-object _) ('push-keyword-object _)
                 ('push-char-object _) ('push-symbol-object _)
                 ('push-boolean-true) ('push-boolean-false)
                 ('push-proc-object _ _ _) ('push-prim-object _)
                 ('push-bytevector-object _))
             (next! (+ d 1) p))
            (('push-pair-object)
             (next! (- d 1) p))
            ((or ('push-list-object k) ('push-vector-object k))
             (next! (+ (- d k) 1) p))
            ((or ('local-assign _) ('free-assign _ _))
             (next! (- d 1) p))
            (('global-assign _)
             (next! d p))
            (('closure _ _ fsz _)
             (next! (+ (- d fsz) 1) p))
            (('prelude _ mode arity)
             (next! d (cons (list mode d arity) p)))
            ((or ('call-local _ _ keep?) ('call-free _ _ keep?) ('call-proc _ keep?))
             (if (null? p)
                 (set! abort? #t)
                 (let ((top (car p)) (rest (cdr p)))
                   (match top
                     (('normal saved-d _)
                      (next! (+ saved-d (if keep? 1 0)) rest))
                     ((or ('tail-call _ _) ('tail-rec _ _))
                      #f) ; terminator
                     (_ (set! abort? #t))))))
            (('global-call _)
             (if (null? p)
                 (set! abort? #t)
                 (let ((top (car p)) (rest (cdr p)))
                   (match top
                     (('normal saved-d _)
                      (next! (+ saved-d 1) rest))
                     ((or ('tail-call _ _) ('tail-rec _ _))
                      #f) ; terminator
                     (_ (set! abort? #t))))))
            (('prim-call pn keep?)
             (cond
              ((= pn 0) (next! d p))
              ((= pn 1) (next! (- d 1) p))
              ((= pn 14) #f) ; restore: terminator
              (else
               (let ((a (prim-arity-ref pn)))
                 (if a
                     (next! (+ (- d a) (if keep? 1 0)) p)
                     (set! abort? #t))))))
            (('fjump lbl)
             (let ((t (hash-ref lbl->idx lbl #f)))
               (if t
                   (begin
                     (visit! t (- d 1) p #t)
                     (next! (- d 1) p))
                   (set! abort? #t))))
            (('jump lbl)
             (let ((t (hash-ref lbl->idx lbl #f)))
               (if t
                   (visit! t d p #t)
                   (set! abort? #t))))
            (('halt) #f)
            (_ (set! abort? #t))))
        (loop)))
    (if abort?
        (values #f #f #f #f)
        (values depth pend jump-in fall-in))))

;; Check whether `insrs' (the non-metadata body of a candidate label block)
;; is a pure, self-contained tail block safe to relocate into a pop-slide.
(define (valid-tail-block? insrs)
  (and (>= (length insrs) 2)
       (let lp ((xs insrs) (pend '()) (seen-term? #f))
         (cond
          ((null? xs) seen-term?)
          (seen-term? #f) ; nothing should follow the terminator inside the block
          (else
           (match (car xs)
             ;; Reject nested labels, jumps, closures, or free-var accesses.
             ((or ('label _) ('label-end _) ('branch-end _) ('closure-end _)
                  ('fjump _) ('jump _) ('closure _ _ _ _)
                  ('free _ _) ('call-free _ _ _) ('free-assign _ _))
              #f)
             (('prelude _ mode arity)
              (lp (cdr xs) (cons mode pend) #f))
             ((or ('call-local _ _ _) ('call-proc _ _) ('global-call _))
              (if (null? pend)
                  #f
                  (let ((m (car pend)) (rest (cdr pend)))
                    (if (and (memq m '(tail-call tail-rec)) (null? rest))
                        (lp (cdr xs) '() #t)
                        (if (eq? m 'normal)
                            (lp (cdr xs) rest #f)
                            #f)))))
             (('prim-call 14 #t)
              (and (null? pend) (lp (cdr xs) '() #t)))
             (_ (lp (cdr xs) pend #f))))))))

(define *tm-counter* 0)
(define (fresh-tm-label d)
  (set! *tm-counter* (+ *tm-counter* 1))
  (string->symbol (format #f "tm-~a-d~a" *tm-counter* d)))

;; Mark indices belonging to inline closure bodies `(closure ...) (jump end)
;; ... (closure-end end)' so neither tail-block scanning nor dead-restore
;; cleanup ever touches code inside a nested closure.
(define (mark-closure-ranges vec)
  (let* ((n (vector-length vec))
         (in-cls (make-vector n #f)))
    (let lp ((i 0))
      (when (< i n)
        (match (vector-ref vec i)
          (('closure _ _ _ _)
           (if (and (< (+ i 1) n)
                    (match (vector-ref vec (+ i 1))
                      (('jump end-lbl) end-lbl)
                      (_ #f)))
               (let ((end-lbl (cadr (vector-ref vec (+ i 1)))))
                 (let mark ((j (+ i 2)))
                   (cond
                    ((>= j n) (lp n))
                    ((equal? (vector-ref vec j) `(closure-end ,end-lbl))
                     (lp (+ j 1)))
                    (else
                     (vector-set! in-cls j #t)
                     (mark (+ j 1))))))
               (lp (+ i 1))))
          (_ (lp (+ i 1))))))
    in-cls))

;; Optimize one top-level segment `(label F) ... (label-end F)'.
(define (optimize-segment seg arities)
  (let* ((head (car seg))
         (fname (cadr head))
         (d0 (hash-ref arities fname #f)))
    (if (not d0)
        seg
        (let* ((vec (list->vector seg))
               (n (vector-length vec))
               (non-jump (collect-non-jump-labels vec))
               (in-cls (mark-closure-ranges vec)))
          (call-with-values
              (lambda () (analyze-segment vec d0))
            (lambda (depth pend jump-in fall-in)
              (if (not depth)
                  seg
                  (let ((groups (make-hash-table)) ; canon-insrs -> list of (lbl start end d)
                        (group-order '()))
                    ;; Scan for jump-only pure tail blocks `(label L) ... (label-end L)`.
                    (let scan ((i 1))
                      (when (< i (- n 1))
                        (match (vector-ref vec i)
                          (('label lbl)
                           (when (and (not (vector-ref in-cls i))
                                      (vector-ref depth i)
                                      (null? (vector-ref pend i))
                                      (vector-ref jump-in i)
                                      (not (vector-ref fall-in i))
                                      (not (hash-ref non-jump lbl #f)))
                             ;; Find matching `(label-end lbl)` with no nested labels.
                             (let collect ((j (+ i 1)) (body '()))
                               (when (< j (- n 1))
                                 (match (vector-ref vec j)
                                   (('label-end end-lbl)
                                    (when (eq? end-lbl lbl)
                                      (let ((insrs (reverse body)))
                                        (when (valid-tail-block? insrs)
                                          (let ((prev (hash-ref groups insrs #f)))
                                            (when (not prev)
                                              (set! group-order (cons insrs group-order)))
                                            (hash-set! groups insrs
                                                       (cons (list lbl i j (vector-ref depth i))
                                                             (or prev '()))))))))
                                   ((or ('label _) ('branch-end _) ('closure-end _))
                                    #f) ; bail on nested labels
                                   (insr
                                    (collect (+ j 1) (cons insr body))))))))
                          (_ #f))
                        (scan (+ i 1))))
                    ;; Decide profitable groups and build redirect + removal maps.
                    (let ((redirect (make-hash-table))
                          (removed (make-vector n #f))
                          (ladders '()))
                      (for-each
                       (lambda (insrs)
                         (let ((items (hash-ref groups insrs)))
                           (when (>= (length items) 2)
                             (let* ((ds (map cadddr items))
                                    (d-min (apply min ds))
                                    (d-max (apply max ds))
                                    (max-loc (block-max-local insrs))
                                    (bsize (block-byte-size insrs))
                                    (k (length items))
                                    (saved (* (- k 1) bsize))
                                    (cost (- d-max d-min)))
                               (when (and (< max-loc d-min)
                                          (> saved cost))
                                 ;; Allocate pop-slide ladder labels d-max .. d-min.
                                 (let ((d->lbl (make-hash-table)))
                                   (let mk ((d d-max) (code '()))
                                     (let ((tlbl (fresh-tm-label d)))
                                       (hash-set! d->lbl d tlbl)
                                       (if (= d d-min)
                                           (set! ladders
                                                 (cons (append (reverse code)
                                                               (cons `(branch-end ,tlbl) insrs))
                                                       ladders))
                                           (mk (- d 1)
                                               (cons `(prim-call 1 #t)
                                                     (cons `(branch-end ,tlbl) code))))))
                                   (for-each
                                    (lambda (item)
                                      (let ((lbl (car item))
                                            (st (cadr item))
                                            (en (caddr item))
                                            (d (cadddr item)))
                                        (hash-set! redirect lbl (hash-ref d->lbl d))
                                        (let mark ((idx st))
                                          (when (<= idx en)
                                            (vector-set! removed idx #t)
                                            (mark (+ idx 1))))))
                                    items)))))))
                       (reverse group-order))
                      ;; Drop strictly unreachable `(prim-call 14 #t)' (`restore')
                      ;; outside inline closure bodies (animula-ng tail calls do
                      ;; not fall through to `restore').
                      (let mark-dead ((i 0))
                        (when (< i n)
                          (when (and (not (vector-ref in-cls i))
                                     (not (vector-ref depth i))
                                     (equal? (vector-ref vec i) '(prim-call 14 #t)))
                            (vector-set! removed i #t))
                          (mark-dead (+ i 1))))
                      ;; Reconstruct the segment with redirected jumps and appended ladders.
                      (let rebuild ((i 0) (out '()))
                        (cond
                         ((= i (- n 1))
                          ;; Insert ladders right before the closing `(label-end F)`.
                          (reverse
                           (cons (vector-ref vec (- n 1))
                                 (append (reverse (apply append (reverse ladders)))
                                         out))))
                         ((vector-ref removed i)
                          (rebuild (+ i 1) out))
                         (else
                          (let ((insr (match (vector-ref vec i)
                                        (('fjump lbl)
                                         `(fjump ,(or (hash-ref redirect lbl #f) lbl)))
                                        (('jump lbl)
                                         `(jump ,(or (hash-ref redirect lbl #f) lbl)))
                                        (x x))))
                            (rebuild (+ i 1) (cons insr out)))))))))))))))

(define (optimize-sasm sasm)
  (match sasm
    (('lef ('memory m-expr ...)
           ('global g-expr ...)
           ('program p-expr ...)
           ('clean c-expr ...))
     (set! *tm-counter* 0)
     (let* ((arities (extract-proc-arities g-expr))
            (segs (split-program-segments p-expr))
            (new-p (append-map
                    (lambda (s)
                      (match s
                        (('seg . insrs) (optimize-segment insrs arities))
                        (('raw . form) (list form))))
                    segs)))
       (when (eq? (target-tier) 'kernel)
         (validate-kernel-tier-insrs g-expr)
         (validate-kernel-tier-insrs new-p))
       `(lef (memory ,@m-expr)
             (global ,@g-expr)
             (program ,@new-p)
             (clean ,@c-expr))))
    (_ sasm)))
