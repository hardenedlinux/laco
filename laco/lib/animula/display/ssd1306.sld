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

;; (animula display ssd1306) -- Pure-Scheme 128x64 monochrome SSD1306 I2C
;; OLED driver with a 1024-byte framebuffer and zero-allocation page flush.

(define-library (animula display ssd1306)
  (laco-tier full)
  (export
   ssd1306-width
   ssd1306-height
   ssd1306-default-addr
   ssd1306-open
   ssd1306-cmd!
   ssd1306-clear!
   ssd1306-fill!
   ssd1306-pixel!
   ssd1306-hline!
   ssd1306-vline!
   ssd1306-rect!
   ssd1306-flush!
   ssd1306-invert!
   ssd1306-contrast!)
  (import (scheme base)
          (only (animula i2c)
                i2c-write-bytevector!))
  (begin
    (define ssd1306-width 128)
    (define ssd1306-height 64)
    (define ssd1306-default-addr #x3C)

    (define %bit-masks #(1 2 4 8 16 32 64 128))

    ;; Display handle: #(bus addr fb page-buf cmd-buf)
    ;; page-buf (129 B) and cmd-buf (4 B) are pre-allocated for zero-GC flush.
    (define (disp-bus d) (vector-ref d 0))
    (define (disp-addr d) (vector-ref d 1))
    (define (disp-fb d) (vector-ref d 2))
    (define (disp-page-buf d) (vector-ref d 3))
    (define (disp-cmd-buf d) (vector-ref d 4))

    (define (ssd1306-cmd! d cmd)
      (let ((cb (make-bytevector 2 0)))
        (bytevector-u8-set! cb 0 #x00)
        (bytevector-u8-set! cb 1 cmd)
        (i2c-write-bytevector! (disp-bus d) (disp-addr d) cb)))

    (define (ssd1306-open bus addr)
      (let* ((fb (make-bytevector 1024 0))
             (page-buf (make-bytevector 129 0))
             (cmd-buf (make-bytevector 4 0))
             (d (vector bus addr fb page-buf cmd-buf))
             (init-seq #u8(#x00
                           #xAE         ; display off
                           #xD5 #x80    ; clock divide
                           #xA8 #x3F    ; multiplex 64
                           #xD3 #x00    ; display offset 0
                           #x40         ; start line 0
                           #x8D #x14    ; charge pump on
                           #x20 #x02    ; page addressing mode
                           #xA1         ; segment remap
                           #xC8         ; COM scan dec
                           #xDA #x12    ; COM pins
                           #x81 #xCF    ; contrast
                           #xD9 #xF1    ; precharge
                           #xDB #x40    ; VCOMH deselect
                           #xA4         ; resume RAM content
                           #xA6         ; normal display
                           #xAF)))      ; display on
        (bytevector-u8-set! page-buf 0 #x40)
        (bytevector-u8-set! cmd-buf 0 #x00)
        (if (i2c-write-bytevector! bus addr init-seq)
            (begin
              (ssd1306-flush! d)
              d)
            #f)))

    (define (ssd1306-fill! d val)
      (let ((fb (disp-fb d)))
        (let loop ((i 0))
          (when (< i 1024)
            (bytevector-u8-set! fb i val)
            (loop (+ i 1))))))

    (define (ssd1306-clear! d)
      (ssd1306-fill! d 0))

    (define (ssd1306-pixel! d x y on?)
      (when (and (>= x 0) (< x 128) (>= y 0) (< y 64))
        (let* ((fb (disp-fb d))
               (page (quotient y 8))
               (bit (remainder y 8))
               (idx (+ (* page 128) x))
               (mask (vector-ref %bit-masks bit))
               (cur (bytevector-u8-ref fb idx))
               (has? (= (remainder (quotient cur mask) 2) 1)))
          (if on?
              (unless has?
                (bytevector-u8-set! fb idx (+ cur mask)))
              (when has?
                (bytevector-u8-set! fb idx (- cur mask)))))))

    (define (ssd1306-hline! d x y len on?)
      (let loop ((i 0))
        (when (< i len)
          (ssd1306-pixel! d (+ x i) y on?)
          (loop (+ i 1)))))

    (define (ssd1306-vline! d x y len on?)
      (let loop ((i 0))
        (when (< i len)
          (ssd1306-pixel! d x (+ y i) on?)
          (loop (+ i 1)))))

    (define (ssd1306-rect! d x y w h on?)
      (let loop-y ((dy 0))
        (when (< dy h)
          (ssd1306-hline! d x (+ y dy) w on?)
          (loop-y (+ dy 1)))))

    (define (ssd1306-flush! d)
      (let ((bus (disp-bus d))
            (addr (disp-addr d))
            (fb (disp-fb d))
            (pbuf (disp-page-buf d))
            (cbuf (disp-cmd-buf d)))
        (let loop-page ((p 0))
          (if (= p 8)
              #t
              (begin
                (bytevector-u8-set! cbuf 1 (+ #xB0 p))
                (bytevector-u8-set! cbuf 2 #x00)
                (bytevector-u8-set! cbuf 3 #x10)
                (i2c-write-bytevector! bus addr cbuf)
                (let ((base (* p 128)))
                  (let loop-col ((c 0))
                    (when (< c 128)
                      (bytevector-u8-set! pbuf (+ c 1)
                                          (bytevector-u8-ref fb (+ base c)))
                      (loop-col (+ c 1)))))
                (i2c-write-bytevector! bus addr pbuf)
                (loop-page (+ p 1)))))))

    (define (ssd1306-invert! d on?)
      (ssd1306-cmd! d (if on? #xA7 #xA6)))

    (define (ssd1306-contrast! d val)
      (let ((cb (make-bytevector 3 0)))
        (bytevector-u8-set! cb 0 #x00)
        (bytevector-u8-set! cb 1 #x81)
        (bytevector-u8-set! cb 2 val)
        (i2c-write-bytevector! (disp-bus d) (disp-addr d) cb)))))
