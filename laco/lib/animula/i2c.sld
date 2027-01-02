;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2026-2027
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

;; (animula i2c) -- high-level I2C helpers over integer-indexed VM primitives.
;;
;; Low-level primitives take integer bus IDs (2 = i2c2, 3 = i2c3 on Alonzo)
;; and return #f on NACK/I/O error so probing and bus scans stay safe.

(define-library (animula i2c)
  (laco-tier full)
  (export
   ;; Common I2C bus indices.
   i2c1
   i2c2
   i2c3
   ;; High-level device helpers.
   i2c-probe?
   i2c-scan
   i2c-device
   i2c-dev-bus
   i2c-dev-addr
   i2c-reg-u8
   i2c-reg-write!
   i2c-reg-u16-be
   i2c-reg-u16-le
   i2c-reg-update!
   i2c-read-bytes
   i2c-write-bytes
   ;; Raw VM primitives.
   i2c-read-byte!
   i2c-write-byte!
   i2c-read-list!
   i2c-write-list!
   i2c-read-bytevector!
   i2c-write-bytevector!)
  (import (scheme base)
          (only (laco core)
                i2c-read-byte!
                i2c-write-byte!
                i2c-read-list!
                i2c-write-list!
                i2c-read-bytevector!
                i2c-write-bytevector!))
  (begin
    (define i2c1 1)
    (define i2c2 2)
    (define i2c3 3)

    (define (i2c-probe? bus addr)
      (i2c-write-bytevector! bus addr #u8()))

    (define (i2c-scan bus)
      (let loop ((addr #x77) (found '()))
        (if (< addr #x08)
            found
            (loop (- addr 1)
                  (if (i2c-probe? bus addr)
                      (cons addr found)
                      found)))))

    (define (i2c-device bus addr)
      (cons bus addr))

    (define (i2c-dev-bus dev)
      (car dev))

    (define (i2c-dev-addr dev)
      (cdr dev))

    (define (i2c-reg-u8 dev reg)
      (i2c-read-byte! (car dev) (cdr dev) reg))

    (define (i2c-reg-write! dev reg val)
      (i2c-write-byte! (car dev) (cdr dev) reg val))

    (define (i2c-read-bytes dev reg len)
      (let ((bus (car dev))
            (addr (cdr dev))
            (w (make-bytevector 1 0)))
        (bytevector-u8-set! w 0 reg)
        (if (i2c-write-bytevector! bus addr w)
            (i2c-read-bytevector! bus addr len)
            #f)))

    (define (i2c-write-bytes dev bv)
      (i2c-write-bytevector! (car dev) (cdr dev) bv))

    (define (i2c-reg-u16-be dev reg)
      (let ((bv (i2c-read-bytes dev reg 2)))
        (if bv
            (+ (* (bytevector-u8-ref bv 0) 256)
               (bytevector-u8-ref bv 1))
            #f)))

    (define (i2c-reg-u16-le dev reg)
      (let ((bv (i2c-read-bytes dev reg 2)))
        (if bv
            (+ (* (bytevector-u8-ref bv 1) 256)
               (bytevector-u8-ref bv 0))
            #f)))

    ;; Pure-Scheme 8-bit masked write: (old & ~mask) | (bits & mask).
    (define (%u8-mask-merge old mask bits)
      (let loop ((bit 1) (m mask) (o old) (b bits) (acc 0))
        (if (> bit 128)
            acc
            (let ((mb (modulo m 2))
                  (ob (modulo o 2))
                  (bb (modulo b 2)))
              (loop (* bit 2)
                    (quotient m 2)
                    (quotient o 2)
                    (quotient b 2)
                    (if (= mb 1)
                        (+ acc (* bb bit))
                        (+ acc (* ob bit))))))))

    (define (i2c-reg-update! dev reg mask bits)
      (let ((old (i2c-reg-u8 dev reg)))
        (if old
            (i2c-reg-write! dev reg (%u8-mask-merge old mask bits))
            #f)))))
