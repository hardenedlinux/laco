;; SPDX-License-Identifier: GPL-3.0-or-later
;; (animula gpio) -- integer-indexed GPIO helpers for Animula boards.
;;
;; Low-level VM primitives take small integer pin IDs (zero symbol overhead).
;; `gpio-configure!` packs `(pin << 8) | flags` into a single exact integer
;; for `device-configure!`.

(define-library (animula gpio)
  (laco-tier full)
  (export
   ;; Alonzo board pin indices (white LED PA15 is intentionally excluded).
   led-red
   led-green
   led-blue
   btn-user
   pin-pb8
   pin-pb9
   pin-pb5
   pin-pb6
   pin-pb7
   ;; Configuration bitmask flags for gpio-configure! / device-configure!.
   gpio-flag-input
   gpio-flag-output
   gpio-flag-pull-up
   gpio-flag-pull-down
   gpio-flag-active-low
   gpio-flag-init-high
   ;; High-level helpers + raw primitives.
   gpio-configure!
   gpio-out!
   gpio-in!
   gpio-high!
   gpio-low!
   gpio-high?
   gpio-pulse!
   device-configure!
   gpio-set!
   gpio-toggle!
   gpio-get)
  (import (scheme base)
          (only (laco core)
                device-configure!
                gpio-set!
                gpio-toggle!
                gpio-get
                usleep))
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

    (define gpio-flag-input 0)
    (define gpio-flag-output 1)
    (define gpio-flag-pull-up 2)
    (define gpio-flag-pull-down 4)
    (define gpio-flag-active-low 8)
    (define gpio-flag-init-high 16)

    (define (gpio-configure! pin flags)
      (device-configure! (+ (* pin 256) flags)))

    (define (gpio-out! pin)
      (gpio-configure! pin gpio-flag-output))

    (define (gpio-in! pin pull-up?)
      (gpio-configure! pin (if pull-up? gpio-flag-pull-up gpio-flag-input)))

    (define (gpio-high! pin)
      (gpio-set! pin #t))

    (define (gpio-low! pin)
      (gpio-set! pin #f))

    (define (gpio-high? pin)
      (gpio-get pin))

    (define (gpio-pulse! pin us)
      (and (gpio-set! pin #t)
           (begin
             (usleep us)
             (gpio-set! pin #f))))))
