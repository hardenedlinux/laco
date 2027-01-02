;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2027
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

;; External debug-info emitter for `laco -g' / `--debug'.
;; Writes `<out>.lef.dbg' AFTER the .lef file is closed so that .lef images
;; remain byte-identical with or without `-g'.

(define-module (laco debug-info)
  #:use-module (ice-9 match)
  #:use-module (ice-9 pretty-print)
  #:export (debug-info?
            reset-debug-info!
            record-source-loc!
            record-proc-label!
            record-label-end!
            collect-expr-locs!
            write-debug-info!))

(define debug-info? (make-parameter #f))

;; proc-name (symbol) -> (file-string . 1-based-line)
(define *source-locs* (make-hash-table))

;; label (symbol) -> proc-name (string)
(define *proc-labels* (make-hash-table))

;; label (symbol) -> end-pc (integer)
(define *label-ends* (make-hash-table))

(define *default-source-file* "<unknown>")

(define (reset-debug-info!)
  (hash-clear! *source-locs*)
  (hash-clear! *proc-labels*)
  (hash-clear! *label-ends*)
  (set! *default-source-file* "<unknown>"))

(define (record-source-loc! name file line)
  (when (and (symbol? name) (not (hash-ref *source-locs* name)))
    (hash-set! *source-locs* name
               (cons (or file *default-source-file*)
                     (or line 1)))))

(define (->sym x)
  (cond
   ((symbol? x) x)
   ((string? x) (string->symbol x))
   (else #f)))

(define (strip-main-prefix name-str)
  (if (and (string? name-str)
           (>= (string-length name-str) 6)
           (string=? (substring name-str 0 6) "@main/"))
      (substring name-str 6)
      name-str))

(define (record-proc-label! label proc-name)
  (let ((ls (->sym label))
        (ps (cond
             ((symbol? proc-name) (symbol->string proc-name))
             ((string? proc-name) proc-name)
             (else #f))))
    (when (and ls ps)
      (hash-set! *proc-labels* ls (strip-main-prefix ps)))))

(define (record-label-end! label pc)
  (when (and (symbol? label) (exact-integer? pc))
    (hash-set! *label-ends* label pc)))

(define (form-loc form default-file)
  (let ((props (and (pair? form) (source-properties form))))
    (let ((file (or (and props (assq-ref props 'filename)) default-file))
          (line (and props (assq-ref props 'line))))
      (cons file (if (exact-integer? line) (+ line 1) 1)))))

(define (collect-expr-locs! exprs default-file)
  (set! *default-source-file* default-file)
  (for-each
   (lambda (form)
     (match form
       (('begin body ...)
        (collect-expr-locs! body default-file))
       (('define (name . _args) . _body)
        (let ((loc (form-loc form default-file)))
          (record-source-loc! name (car loc) (cdr loc))))
       (('define* (name . _args) . _body)
        (let ((loc (form-loc form default-file)))
          (record-source-loc! name (car loc) (cdr loc))))
       (('define (? symbol? name) _val)
        (let ((loc (form-loc form default-file)))
          (record-source-loc! name (car loc) (cdr loc))))
       (_ #f)))
   exprs))

(define (intern-file! file-list-box file-ht file)
  (let ((existing (hash-ref file-ht file)))
    (if existing
        existing
        (let ((idx (length (vector-ref file-list-box 0))))
          (hash-set! file-ht file idx)
          (vector-set! file-list-box 0
                       (append (vector-ref file-list-box 0) (list file)))
          idx))))

(define (write-debug-info! outfile label-ref-fn)
  (let* ((dbg-path (string-append outfile ".dbg"))
         (file-box (vector '()))
         (file-ht (make-hash-table))
         (entries '()))
    ;; Include user/library procedures emitted with push-proc-object.
    (hash-for-each
     (lambda (lbl name)
       (let ((start (label-ref-fn lbl))
             (end (hash-ref *label-ends* lbl)))
         (when (and (exact-integer? start) (exact-integer? end) (> end start))
           (let* ((sym (string->symbol name))
                  (loc (or (hash-ref *source-locs* sym)
                           (cons *default-source-file* 1)))
                  (fidx (intern-file! file-box file-ht (car loc))))
             (set! entries
                   (cons (list start end name fidx (cdr loc)) entries))))))
     *proc-labels*)
    ;; Include main entry point (____principio).
    (let ((mstart (label-ref-fn '____principio))
          (mend (hash-ref *label-ends* '____principio)))
      (when (and (exact-integer? mstart) (exact-integer? mend) (> mend mstart))
        (let ((fidx (intern-file! file-box file-ht *default-source-file*)))
          (set! entries
                (cons (list mstart mend "<main>" fidx 1) entries)))))
    (let ((sorted (sort entries (lambda (a b) (< (car a) (car b)))))
          (files (vector-ref file-box 0)))
      (call-with-output-file dbg-path
        (lambda (port)
          (pretty-print
           `(lef-dbg
             (version 1)
             (files ,@files)
             (fns ,@sorted))
           port))))))
