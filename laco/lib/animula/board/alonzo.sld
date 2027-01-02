;; SPDX-License-Identifier: GPL-3.0-or-later
;; (animula board alonzo) -- Reference certified board module for
;; Animula Alonzo (STM32F411).  Provides verified pin/bus capability
;; indices and a boot-time board-id sentinel check.
;;
;; NOTE: white LED (PA15) and SPI1 (TF card) are intentionally excluded
;; from the firmware capability table to preserve DFU White Mode and SD I/O.

(define-library (animula board alonzo)
  (laco-tier full)
  (export
   alonzo-board-ok?
   alonzo-assert-board!
   led-red
   led-green
   led-blue
   btn-user
   pin-pb8
   pin-pb9
   pin-pb5
   pin-pb6
   pin-pb7
   i2c-bus-2
   i2c-bus-3
   spi-bus-2)
  (import (scheme base)
          (only (laco core)
                get-board-id))
  (begin
    (define led-red 0)
    (define led-green 1)
    (define led-blue 2)
    (define btn-user 3)
    (define pin-pb8 4)
    (define pin-pb9 5)
    (define pin-pb5 6)
    (define pin-pb6 7)
    (define pin-pb7 8)

    (define i2c-bus-2 2)
    (define i2c-bus-3 3)
    (define spi-bus-2 2)

    (define (%str-match-at? hay needle pos)
      (let ((nlen (string-length needle)))
        (let loop ((i 0))
          (cond
           ((>= i nlen) #t)
           ((char=? (string-ref hay (+ pos i)) (string-ref needle i))
            (loop (+ i 1)))
           (else #f)))))

    (define (%str-contains? hay needle)
      (let ((hlen (string-length hay))
            (nlen (string-length needle)))
        (if (> nlen hlen)
            #f
            (let ((limit (- hlen nlen)))
              (let loop ((pos 0))
                (cond
                 ((> pos limit) #f)
                 ((%str-match-at? hay needle pos) #t)
                 (else (loop (+ pos 1)))))))))

    ;; Return #t when running on an Alonzo board image.
    (define (alonzo-board-ok?)
      (let ((id (get-board-id)))
        (if (string? id)
            (%str-contains? id "alonzo")
            #f)))

    ;; Boot-time sentinel: abort with an error if loaded on the wrong board.
    (define (alonzo-assert-board!)
      (if (alonzo-board-ok?)
          #t
          (error "board mismatch: expected alonzo" (get-board-id))))))
