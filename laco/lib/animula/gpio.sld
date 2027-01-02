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

;; (animula gpio) -- integer-indexed GPIO helpers for Animula boards.
;;
;; Low-level VM primitives take small integer pin IDs (zero symbol overhead).
;; `gpio-configure!` packs `(pin << 8) | flags` into a single exact integer
;; for `device-configure!`.

(define-library (animula gpio)
  (laco-tier full)
  (export
   ;; Configuration bitmask flags for gpio-configure! / device-configure!.
   gpio-flag-input
   gpio-flag-output
   gpio-flag-pull-up
   gpio-flag-pull-down
   gpio-flag-active-low
   gpio-flag-init-high
   ;; High-level helpers + raw primitives.
   gpio-configure!
   gpio-mode-set!
   gpio-mode-out!
   gpio-mode-in!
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
    (define gpio-flag-input 0)
    (define gpio-flag-output 1)
    (define gpio-flag-pull-up 2)
    (define gpio-flag-pull-down 4)
    (define gpio-flag-active-low 8)
    (define gpio-flag-init-high 16)

    (define (gpio-configure! pin flags)
      (device-configure! (+ (* pin 256) flags)))

    (define (gpio-mode-set! mode pin)
      (cond
       ((eq? mode 'out)
        (gpio-configure! pin gpio-flag-output))
       ((eq? mode 'out-high)
        (gpio-configure! pin (+ gpio-flag-output gpio-flag-init-high)))
       ((eq? mode 'in)
        (gpio-configure! pin gpio-flag-input))
       ((eq? mode 'in-pull-up)
        (gpio-configure! pin gpio-flag-pull-up))
       ((eq? mode 'in-pull-down)
        (gpio-configure! pin gpio-flag-pull-down))
       (else
        (error "invalid gpio mode" mode))))

    (define (gpio-mode-out! pin)
      (gpio-configure! pin gpio-flag-output))

    (define (gpio-mode-in! pin pull-up?)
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
