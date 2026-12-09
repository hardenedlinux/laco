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

;; SRFI-133 Vector Library (kernel-safe subset + core operations) for laco.
;; Pure Scheme over fixed-size VM vector primitives; zero `apply', zero I/O,
;; zero floats; valid in both `full' and `kernel' tiers.

(define-library (srfi 133)
  (laco-tier full kernel)
  (laco-category data)
  (export
   ;; Constructors
   vector-unfold vector-unfold-right
   vector-copy vector-reverse-copy
   vector-append vector-concatenate vector-append-subvectors
   ;; Predicates
   vector-empty? vector=
   ;; Iteration / Folding
   vector-fold vector-fold-right
   vector-map vector-map! vector-for-each
   vector-count vector-cumulate
   ;; Searching
   vector-index vector-index-right
   vector-skip vector-skip-right
   vector-binary-search
   vector-any vector-every vector-partition
   ;; Mutators
   vector-swap! vector-fill! vector-reverse!
   vector-copy! vector-reverse-copy!
   vector-unfold! vector-unfold-right!
   ;; Conversion
   vector->list reverse-vector->list
   list->vector reverse-list->vector)
  (import (except (scheme base) vector-copy vector-fill! vector-map vector-for-each))
  (begin
    (define (vector-empty? v)
      (= (vector-length v) 0))

    ;; Helper: parse optional (start [end]) range for a vector.
    (define (vec-range v args)
      (let* ((len (vector-length v))
             (start (if (pair? args) (car args) 0))
             (end (if (and (pair? args) (pair? (cdr args))) (cadr args) len)))
        (cons start end)))

    (define (vector-unfold f len . seeds)
      (let ((res (make-vector len #f)))
        (cond
         ((null? seeds)
          (let lp ((i 0))
            (if (= i len)
                res
                (begin
                  (vector-set! res i (f i))
                  (lp (+ i 1))))))
         ((null? (cdr seeds))
          (let lp ((i 0) (s (car seeds)))
            (if (= i len)
                res
                (let ((p (f i s)))
                  ;; Single-seed fast path: f returns (values val next-seed)
                  ;; or plain val when called with 1 seed if not multi-value.
                  ;; For kernel-tier compatibility (no call-with-values),
                  ;; support single-seed plain unfold via (f i s) -> value.
                  (vector-set! res i p)
                  (lp (+ i 1) p)))))
         (else
          (error "vector-unfold: at most 1 seed supported in kernel-safe build")))))

    (define (vector-unfold-right f len . seeds)
      (let ((res (make-vector len #f)))
        (cond
         ((null? seeds)
          (let lp ((i (- len 1)))
            (if (< i 0)
                res
                (begin
                  (vector-set! res i (f i))
                  (lp (- i 1))))))
         ((null? (cdr seeds))
          (let lp ((i (- len 1)) (s (car seeds)))
            (if (< i 0)
                res
                (let ((p (f i s)))
                  (vector-set! res i p)
                  (lp (- i 1) p)))))
         (else
          (error "vector-unfold-right: at most 1 seed supported in kernel-safe build")))))

    (define (vector-copy v . args)
      (let* ((r (vec-range v args))
             (start (car r))
             (end (cdr r))
             (n (- end start))
             (res (make-vector n #f)))
        (let lp ((i 0))
          (if (= i n)
              res
              (begin
                (vector-set! res i (vector-ref v (+ start i)))
                (lp (+ i 1)))))))

    (define (vector-reverse-copy v . args)
      (let* ((r (vec-range v args))
             (start (car r))
             (end (cdr r))
             (n (- end start))
             (res (make-vector n #f)))
        (let lp ((i 0))
          (if (= i n)
              res
              (begin
                (vector-set! res i (vector-ref v (- end 1 i)))
                (lp (+ i 1)))))))

    (define (vector-concatenate vecs)
      (let* ((total (let lp ((vs vecs) (acc 0))
                      (if (null? vs) acc (lp (cdr vs) (+ acc (vector-length (car vs)))))))
             (res (make-vector total #f)))
        (let lp ((vs vecs) (pos 0))
          (if (null? vs)
              res
              (let* ((v (car vs))
                     (len (vector-length v)))
                (let copy ((i 0))
                  (if (= i len)
                      (lp (cdr vs) (+ pos len))
                      (begin
                        (vector-set! res (+ pos i) (vector-ref v i))
                        (copy (+ i 1))))))))))

    (define (vector-append . vecs)
      (vector-concatenate vecs))

    (define (vector-append-subvectors . args)
      (let* ((total (let lp ((xs args) (acc 0))
                      (if (null? xs)
                          acc
                          (let ((s (cadr xs)) (e (car (cddr xs))))
                            (lp (cdr (cddr xs)) (+ acc (- e s)))))))
             (res (make-vector total #f)))
        (let lp ((xs args) (pos 0))
          (if (null? xs)
              res
              (let ((v (car xs)) (s (cadr xs)) (e (car (cddr xs))))
                (let copy ((i s) (p pos))
                  (if (= i e)
                      (lp (cdr (cddr xs)) p)
                      (begin
                        (vector-set! res p (vector-ref v i))
                        (copy (+ i 1) (+ p 1))))))))))

    (define (vector= elt=? . vecs)
      (cond
       ((or (null? vecs) (null? (cdr vecs))) #t)
       (else
        (let lp ((vs vecs))
          (if (null? (cdr vs))
              #t
              (let* ((v1 (car vs))
                     (v2 (cadr vs))
                     (n1 (vector-length v1))
                     (n2 (vector-length v2)))
                (if (not (= n1 n2))
                    #f
                    (let elem ((i 0))
                      (if (= i n1)
                          (lp (cdr vs))
                          (if (elt=? (vector-ref v1 i) (vector-ref v2 i))
                              (elem (+ i 1))
                              #f))))))))))

    (define (min-vec-len vecs)
      (let lp ((vs (cdr vecs)) (m (vector-length (car vecs))))
        (if (null? vs)
            m
            (let ((l (vector-length (car vs))))
              (lp (cdr vs) (if (< l m) l m))))))

    (define (vector-fold kons knil v1 . rest)
      (if (null? rest)
          (let ((len (vector-length v1)))
            (let lp ((i 0) (acc knil))
              (if (= i len)
                  acc
                  (lp (+ i 1) (kons acc (vector-ref v1 i))))))
          (let ((v2 (car rest))
                (len (min-vec-len (cons v1 rest))))
            (if (null? (cdr rest))
                (let lp ((i 0) (acc knil))
                  (if (= i len)
                      acc
                      (lp (+ i 1) (kons acc (vector-ref v1 i) (vector-ref v2 i)))))
                (error "vector-fold: at most 2 vectors supported in kernel-safe build")))))

    (define (vector-fold-right kons knil v1 . rest)
      (if (null? rest)
          (let lp ((i (- (vector-length v1) 1)) (acc knil))
            (if (< i 0)
                acc
                (lp (- i 1) (kons acc (vector-ref v1 i)))))
          (let ((v2 (car rest))
                (len (min-vec-len (cons v1 rest))))
            (if (null? (cdr rest))
                (let lp ((i (- len 1)) (acc knil))
                  (if (< i 0)
                      acc
                      (lp (- i 1) (kons acc (vector-ref v1 i) (vector-ref v2 i)))))
                (error "vector-fold-right: at most 2 vectors supported in kernel-safe build")))))

    (define (vector-map f v1 . rest)
      (if (null? rest)
          (let* ((len (vector-length v1))
                 (res (make-vector len #f)))
            (let lp ((i 0))
              (if (= i len)
                  res
                  (begin
                    (vector-set! res i (f (vector-ref v1 i)))
                    (lp (+ i 1))))))
          (let* ((v2 (car rest))
                 (len (min-vec-len (cons v1 rest)))
                 (res (make-vector len #f)))
            (if (null? (cdr rest))
                (let lp ((i 0))
                  (if (= i len)
                      res
                      (begin
                        (vector-set! res i (f (vector-ref v1 i) (vector-ref v2 i)))
                        (lp (+ i 1)))))
                (error "vector-map: at most 2 vectors supported in kernel-safe build")))))

    (define (vector-map! f v1 . rest)
      (if (null? rest)
          (let ((len (vector-length v1)))
            (let lp ((i 0))
              (when (< i len)
                (vector-set! v1 i (f (vector-ref v1 i)))
                (lp (+ i 1)))))
          (let ((v2 (car rest))
                (len (min-vec-len (cons v1 rest))))
            (if (null? (cdr rest))
                (let lp ((i 0))
                  (when (< i len)
                    (vector-set! v1 i (f (vector-ref v1 i) (vector-ref v2 i)))
                    (lp (+ i 1))))
                (error "vector-map!: at most 2 vectors supported in kernel-safe build")))))

    (define (vector-for-each f v1 . rest)
      (if (null? rest)
          (let ((len (vector-length v1)))
            (let lp ((i 0))
              (when (< i len)
                (f (vector-ref v1 i))
                (lp (+ i 1)))))
          (let ((v2 (car rest))
                (len (min-vec-len (cons v1 rest))))
            (if (null? (cdr rest))
                (let lp ((i 0))
                  (when (< i len)
                    (f (vector-ref v1 i) (vector-ref v2 i))
                    (lp (+ i 1))))
                (error "vector-for-each: at most 2 vectors supported in kernel-safe build")))))

    (define (vector-count pred v1 . rest)
      (if (null? rest)
          (let ((len (vector-length v1)))
            (let lp ((i 0) (c 0))
              (if (= i len)
                  c
                  (lp (+ i 1) (if (pred (vector-ref v1 i)) (+ c 1) c)))))
          (let ((v2 (car rest))
                (len (min-vec-len (cons v1 rest))))
            (if (null? (cdr rest))
                (let lp ((i 0) (c 0))
                  (if (= i len)
                      c
                      (lp (+ i 1)
                          (if (pred (vector-ref v1 i) (vector-ref v2 i)) (+ c 1) c))))
                (error "vector-count: at most 2 vectors supported in kernel-safe build")))))

    (define (vector-cumulate f knil v)
      (let* ((len (vector-length v))
             (res (make-vector len #f)))
        (let lp ((i 0) (acc knil))
          (if (= i len)
              res
              (let ((next (f acc (vector-ref v i))))
                (vector-set! res i next)
                (lp (+ i 1) next))))))

    (define (vector-index pred v1 . rest)
      (if (null? rest)
          (let ((len (vector-length v1)))
            (let lp ((i 0))
              (cond
               ((= i len) #f)
               ((pred (vector-ref v1 i)) i)
               (else (lp (+ i 1))))))
          (let ((v2 (car rest))
                (len (min-vec-len (cons v1 rest))))
            (let lp ((i 0))
              (cond
               ((= i len) #f)
               ((pred (vector-ref v1 i) (vector-ref v2 i)) i)
               (else (lp (+ i 1))))))))

    (define (vector-index-right pred v1 . rest)
      (if (null? rest)
          (let lp ((i (- (vector-length v1) 1)))
            (cond
             ((< i 0) #f)
             ((pred (vector-ref v1 i)) i)
             (else (lp (- i 1)))))
          (let ((v2 (car rest))
                (len (min-vec-len (cons v1 rest))))
            (let lp ((i (- len 1)))
              (cond
               ((< i 0) #f)
               ((pred (vector-ref v1 i) (vector-ref v2 i)) i)
               (else (lp (- i 1))))))))

    (define (vector-skip pred v1 . rest)
      (if (null? rest)
          (vector-index (lambda (x) (not (pred x))) v1)
          (vector-index (lambda (x y) (not (pred x y))) v1 (car rest))))

    (define (vector-skip-right pred v1 . rest)
      (if (null? rest)
          (vector-index-right (lambda (x) (not (pred x))) v1)
          (vector-index-right (lambda (x y) (not (pred x y))) v1 (car rest))))

    (define (vector-binary-search v value cmp . args)
      (let* ((r (vec-range v args))
             (lo0 (car r))
             (hi0 (- (cdr r) 1)))
        (let lp ((lo lo0) (hi hi0))
          (if (> lo hi)
              #f
              (let* ((mid (quotient (+ lo hi) 2))
                     (c (cmp (vector-ref v mid) value)))
                (cond
                 ((= c 0) mid)
                 ((< c 0) (lp (+ mid 1) hi))
                 (else (lp lo (- mid 1)))))))))

    (define (vector-any pred v1 . rest)
      (if (null? rest)
          (let ((len (vector-length v1)))
            (let lp ((i 0))
              (if (= i len)
                  #f
                  (let ((r (pred (vector-ref v1 i))))
                    (if r r (lp (+ i 1)))))))
          (let ((v2 (car rest))
                (len (min-vec-len (cons v1 rest))))
            (let lp ((i 0))
              (if (= i len)
                  #f
                  (let ((r (pred (vector-ref v1 i) (vector-ref v2 i))))
                    (if r r (lp (+ i 1)))))))))

    (define (vector-every pred v1 . rest)
      (if (null? rest)
          (let ((len (vector-length v1)))
            (if (= len 0)
                #t
                (let lp ((i 0))
                  (let ((r (pred (vector-ref v1 i))))
                    (if (not r)
                        #f
                        (if (= (+ i 1) len) r (lp (+ i 1))))))))
          (let ((v2 (car rest))
                (len (min-vec-len (cons v1 rest))))
            (if (= len 0)
                #t
                (let lp ((i 0))
                  (let ((r (pred (vector-ref v1 i) (vector-ref v2 i))))
                    (if (not r)
                        #f
                        (if (= (+ i 1) len) r (lp (+ i 1))))))))))

    (define (vector-partition pred v)
      (let* ((len (vector-length v))
             (cnt (vector-count pred v))
             (res (make-vector len #f)))
        (let lp ((i 0) (ti 0) (fi cnt))
          (if (= i len)
              (values res cnt)
              (let ((el (vector-ref v i)))
                (if (pred el)
                    (begin
                      (vector-set! res ti el)
                      (lp (+ i 1) (+ ti 1) fi))
                    (begin
                      (vector-set! res fi el)
                      (lp (+ i 1) ti (+ fi 1)))))))))

    (define (vector-swap! v i j)
      (let ((tmp (vector-ref v i)))
        (vector-set! v i (vector-ref v j))
        (vector-set! v j tmp)))

    (define (vector-fill! v fill . args)
      (let* ((r (vec-range v args))
             (start (car r))
             (end (cdr r)))
        (let lp ((i start))
          (when (< i end)
            (vector-set! v i fill)
            (lp (+ i 1))))))

    (define (vector-reverse! v . args)
      (let* ((r (vec-range v args))
             (lo (car r))
             (hi (- (cdr r) 1)))
        (let lp ((i lo) (j hi))
          (when (< i j)
            (vector-swap! v i j)
            (lp (+ i 1) (- j 1))))))

    (define (vector-copy! to at from . args)
      (let* ((r (vec-range from args))
             (start (car r))
             (end (cdr r))
             (n (- end start)))
        (if (and (eq? to from) (> at start))
            ;; Overlapping rightward copy: go right-to-left.
            (let lp ((i (- n 1)))
              (when (>= i 0)
                (vector-set! to (+ at i) (vector-ref from (+ start i)))
                (lp (- i 1))))
            (let lp ((i 0))
              (when (< i n)
                (vector-set! to (+ at i) (vector-ref from (+ start i)))
                (lp (+ i 1)))))))

    (define (vector-reverse-copy! to at from . args)
      (let* ((r (vec-range from args))
             (start (car r))
             (end (cdr r))
             (n (- end start)))
        (if (eq? to from)
            ;; Avoid aliasing hazards via temporary copy.
            (let ((tmp (vector-reverse-copy from start end)))
              (vector-copy! to at tmp 0 n))
            (let lp ((i 0))
              (when (< i n)
                (vector-set! to (+ at i) (vector-ref from (- end 1 i)))
                (lp (+ i 1)))))))

    (define (vector-unfold! f v start end)
      (let lp ((i start))
        (when (< i end)
          (vector-set! v i (f i))
          (lp (+ i 1)))))

    (define (vector-unfold-right! f v start end)
      (let lp ((i (- end 1)))
        (when (>= i start)
          (vector-set! v i (f i))
          (lp (- i 1)))))

    (define (reverse-vector->list v . args)
      (let* ((r (vec-range v args))
             (start (car r))
             (end (cdr r)))
        (let lp ((i start) (acc '()))
          (if (= i end)
              acc
              (lp (+ i 1) (cons (vector-ref v i) acc))))))

    (define (reverse-list->vector lst)
      (let* ((len (length lst))
             (res (make-vector len #f)))
        (let lp ((xs lst) (i (- len 1)))
          (if (null? xs)
              res
              (begin
                (vector-set! res i (car xs))
                (lp (cdr xs) (- i 1)))))))))
