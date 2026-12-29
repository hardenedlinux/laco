;; SPDX-License-Identifier: GPL-3.0-or-later
;; (scheme file) -- R7RS-small file I/O built over VOS integer-fd primitives.
;;
;; Ports are tagged vectors:
;;   #(an-port dir bin? fd open? eof? buf pos)
;; Input ports buffer 128 bytes per %file-read call to stay fast on MCU FatFs.

(define-library (scheme file)
  (laco-tier full)
  (export
   file-exists?
   delete-file
   open-input-file
   open-binary-input-file
   open-output-file
   open-binary-output-file
   close-port
   close-input-port
   close-output-port
   port?
   input-port?
   output-port?
   textual-port?
   binary-port?
   input-port-open?
   output-port-open?
   eof-object
   eof-object?
   read-u8
   peek-u8
   read-bytevector
   read-char
   peek-char
   read-line
   read-string
   write-u8
   write-bytevector
   write-char
   write-string
   call-with-input-file
   call-with-output-file
   call-with-port)
  (import (scheme base)
          (only (laco core)
                %file-open
                %file-close
                %file-read
                %file-write
                %bytevector-copy
                file-exists?
                delete-file))
  (begin
    (define %eof-obj (vector (quote eof)))
    (define %port-tag (quote an-port))
    (define %read-chunk 128)

    (define (eof-object) %eof-obj)
    (define (eof-object? x) (eq? x %eof-obj))

    (define (%make-port dir bin? fd)
      (vector %port-tag dir bin? fd #t #f #u8() 0))

    (define (port? x)
      (and (vector? x)
           (= (vector-length x) 8)
           (eq? (vector-ref x 0) %port-tag)))

    (define (input-port? x)
      (and (port? x) (eq? (vector-ref x 1) (quote in))))

    (define (output-port? x)
      (and (port? x) (eq? (vector-ref x 1) (quote out))))

    (define (textual-port? x)
      (and (port? x) (not (vector-ref x 2))))

    (define (binary-port? x)
      (and (port? x) (vector-ref x 2)))

    (define (input-port-open? p)
      (and (input-port? p) (vector-ref p 4)))

    (define (output-port-open? p)
      (and (output-port? p) (vector-ref p 4)))

    (define (%open-mode path mode dir bin?)
      (let ((fd (%file-open path mode)))
        (if fd
            (%make-port dir bin? fd)
            (error "cannot open file" path))))

    (define (open-input-file path)
      (%open-mode path 0 (quote in) #f))

    (define (open-binary-input-file path)
      (%open-mode path 0 (quote in) #t))

    (define (open-output-file path)
      (%open-mode path 1 (quote out) #f))

    (define (open-binary-output-file path)
      (%open-mode path 1 (quote out) #t))

    (define (close-port p)
      (if (vector-ref p 4)
          (begin
            (vector-set! p 4 #f)
            (vector-set! p 5 #f)
            (vector-set! p 6 #u8())
            (vector-set! p 7 0)
            (%file-close (vector-ref p 3))
            #t)
          #t))

    (define (close-input-port p) (close-port p))
    (define (close-output-port p) (close-port p))

    (define (%refill! p)
      (if (or (not (input-port-open? p)) (vector-ref p 5))
          #f
          (let ((chunk (%file-read (vector-ref p 3) %read-chunk)))
            (if (or (not chunk) (= (bytevector-length chunk) 0))
                (begin
                  (vector-set! p 5 #t)
                  (vector-set! p 6 #u8())
                  (vector-set! p 7 0)
                  #f)
                (begin
                  (vector-set! p 6 chunk)
                  (vector-set! p 7 0)
                  #t)))))

    (define (peek-u8 p)
      (if (not (input-port-open? p))
          %eof-obj
          (let ((buf (vector-ref p 6))
                (pos (vector-ref p 7)))
            (if (< pos (bytevector-length buf))
                (bytevector-u8-ref buf pos)
                (if (%refill! p)
                    (bytevector-u8-ref (vector-ref p 6) 0)
                    %eof-obj)))))

    (define (read-u8 p)
      (let ((b (peek-u8 p)))
        (if (eof-object? b)
            b
            (begin
              (vector-set! p 7 (+ (vector-ref p 7) 1))
              b))))

    (define (%skip-lf! p)
      (let ((nb (peek-u8 p)))
        (if (eof-object? nb)
            #f
            (if (= nb 10)
                (begin (read-u8 p) #t)
                #f))))

    (define (%read-bv-loop p out i k)
      (if (>= i k)
          out
          (let ((b (read-u8 p)))
            (if (eof-object? b)
                (if (= i 0)
                    %eof-obj
                    (%bytevector-copy out 0 i))
                (begin
                  (bytevector-u8-set! out i b)
                  (%read-bv-loop p out (+ i 1) k))))))

    (define (read-bytevector k p)
      (%read-bv-loop p (make-bytevector k 0) 0 k))

    (define (peek-char p)
      (let ((b (peek-u8 p)))
        (if (eof-object? b) b (integer->char b))))

    (define (read-char p)
      (let ((b (read-u8 p)))
        (if (eof-object? b) b (integer->char b))))

    (define (%read-line-loop p acc)
      (let ((b (read-u8 p)))
        (cond
         ((eof-object? b)
          (if (null? acc)
              %eof-obj
              (list->string (reverse acc))))
         ((= b 10)
          (list->string (reverse acc)))
         ((= b 13)
          (%skip-lf! p)
          (list->string (reverse acc)))
         (else
          (%read-line-loop p (cons (integer->char b) acc))))))

    (define (read-line p)
      (%read-line-loop p (quote ())))

    (define (%bv-range->str-loop bv i end acc)
      (if (< i end)
          (%bv-range->str-loop bv (+ i 1) end
                              (cons (integer->char (bytevector-u8-ref bv i)) acc))
          (list->string (reverse acc))))

    (define (%read-str-chunks p rem parts)
      (if (<= rem 0)
          (if (null? parts)
              ""
              (apply string-append (reverse parts)))
          (let ((buf (vector-ref p 6))
                (pos (vector-ref p 7)))
            (let ((avail (- (bytevector-length buf) pos)))
              (if (> avail 0)
                  (let ((take (if (< avail rem) avail rem)))
                    (vector-set! p 7 (+ pos take))
                    (%read-str-chunks
                     p
                     (- rem take)
                     (cons (%bv-range->str-loop buf pos (+ pos take) (quote ()))
                           parts)))
                  (if (%refill! p)
                      (%read-str-chunks p rem parts)
                      (if (null? parts)
                          %eof-obj
                          (apply string-append (reverse parts)))))))))

    (define (read-string k p)
      (if (not (input-port-open? p))
          %eof-obj
          (%read-str-chunks p k (quote ()))))

    (define (write-u8 b p)
      (if (not (output-port-open? p))
          #f
          (let ((bv (make-bytevector 1 b)))
            (%file-write (vector-ref p 3) bv))))

    (define (%slice-bv bv off end total)
      (if (= off 0)
          (if (= end total) bv (%bytevector-copy bv off end))
          (%bytevector-copy bv off end)))

    (define (%slice-str s off end total)
      (if (= off 0)
          (if (= end total) s (substring s off end))
          (substring s off end)))

    (define (%write-bv-loop fd bv off total)
      (if (>= off total)
          total
          (let ((rem (- total off)))
            (let ((step (if (< rem 512) rem 512)))
              (let ((chunk (%slice-bv bv off (+ off step) total)))
                (let ((n (%file-write fd chunk)))
                  (if (if n (> n 0) #f)
                      (%write-bv-loop fd bv (+ off n) total)
                      #f)))))))

    (define (write-bytevector bv p)
      (if (not (output-port-open? p))
          #f
          (%write-bv-loop (vector-ref p 3) bv 0 (bytevector-length bv))))

    (define (write-char c p)
      (write-u8 (char->integer c) p))

    (define (%write-str-loop fd s off total)
      (if (>= off total)
          total
          (let ((rem (- total off)))
            (let ((step (if (< rem 512) rem 512)))
              (let ((chunk (%slice-str s off (+ off step) total)))
                (let ((n (%file-write fd chunk)))
                  (if (if n (> n 0) #f)
                      (%write-str-loop fd s (+ off n) total)
                      #f)))))))

    (define (write-string s p)
      (if (not (output-port-open? p))
          #f
          (%write-str-loop (vector-ref p 3) s 0 (string-length s))))

    (define (call-with-port p proc)
      (let ((res (proc p)))
        (close-port p)
        res))

    (define (call-with-input-file path proc)
      (call-with-port (open-input-file path) proc))

    (define (call-with-output-file path proc)
      (call-with-port (open-output-file path) proc))))
