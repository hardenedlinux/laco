;; (scheme file) R7RS-small file I/O tests over Linux VOS.
;; Uses (chibi test) and non-tail call-with-output-file with set! inside the
;; callback as a regression test for func-inline's branching tail guard.
(import (scheme base) (scheme file) (chibi test))

(define txt-path "/tmp/laco-r7rs-file-txt.tmp")
(define bin-path "/tmp/laco-r7rs-file-bin.tmp")
(define *cb-ran* 0)

(define (run-tests)
  (test-begin "r7rs file")

  (if (file-exists? txt-path) (delete-file txt-path) #t)
  (test #f (file-exists? txt-path))

  (call-with-output-file txt-path
    (lambda (p)
      (set! *cb-ran* (+ *cb-ran* 1))
      (test #t (port? p))
      (test #t (output-port? p))
      (test #t (textual-port? p))
      (test #t (output-port-open? p))
      (write-string "alpha\nbeta\r\n" p)
      (write-char #\Z p)
      (write-string "end" p)))

  (test 1 *cb-ran*)
  (test #t (file-exists? txt-path))

  (let ((res (call-with-input-file txt-path
               (lambda (p)
                 (test #t (input-port? p))
                 (test #t (textual-port? p))
                 (test #t (input-port-open? p))
                 (let ((l1 (read-line p)))
                   (let ((l2 (read-line p)))
                     (let ((pc (peek-char p)))
                       (let ((rc (read-char p)))
                         (let ((rest (read-string 10 p)))
                           (let ((ef (read-line p)))
                             (list l1 l2 pc rc rest (eof-object? ef))))))))))))
    (test "alpha" (car res))
    (test "beta" (car (cdr res)))
    (test #\Z (car (cdr (cdr res))))
    (test #\Z (car (cdr (cdr (cdr res)))))
    (test "end" (car (cdr (cdr (cdr (cdr res))))))
    (test #t (car (cdr (cdr (cdr (cdr (cdr res))))))))

  (if (file-exists? bin-path) (delete-file bin-path) #t)
  (let ((op (open-binary-output-file bin-path)))
    (test #t (binary-port? op))
    (write-bytevector #u8(1 2 3 4) op)
    (write-u8 255 op)
    (close-output-port op)
    (test #f (output-port-open? op)))

  (let ((ip (open-binary-input-file bin-path)))
    (test #t (binary-port? ip))
    (let ((p0 (peek-u8 ip)))
      (let ((b0 (read-u8 ip)))
        (let ((bv (read-bytevector 10 ip)))
          (let ((ef (read-u8 ip)))
            (close-input-port ip)
            (test #f (input-port-open? ip))
            (test #t (eof-object? (peek-u8 ip)))
            (test #t (eof-object? (read-u8 ip)))
            (test #f (write-u8 65 ip))
            (test #f (write-string "x" ip))
            (test 1 p0)
            (test 1 b0)
            (test #u8(2 3 4 255) bv)
            (test #t (eof-object? ef)))))))

  (let ((ip2 (open-binary-input-file bin-path)))
    (test 1 (peek-u8 ip2))
    (close-input-port ip2)
    (test #f (input-port-open? ip2))
    (test #t (eof-object? (peek-u8 ip2)))
    (test #t (eof-object? (read-u8 ip2))))

  (delete-file txt-path)
  (delete-file bin-path)
  (test #f (file-exists? txt-path))
  (test #f (file-exists? bin-path))

  (test-end))

(run-tests)
