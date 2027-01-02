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

;; (animula actor) -- lightweight Actor + Mailbox helpers over one-shot
;; delimited stacklets in animula-ng.
;;
;; Hardware GPIO edge IRQs are routed through the Event Hub queue directly
;; into the watching actor's mailbox as packed integers:
;;   event = (pin << 8) | edge

(define-library (animula actor)
  (laco-tier full)
  (export
   spawn
   self
   send!
   recv!
   irq-watch!
   irq-unwatch!
   irq-on!
   irq-off!
   irq-rising
   irq-falling
   irq-both
   irq-event-pin
   irq-event-edge
   ;; Raw VM primitives.
   actor-spawn
   actor-self
   actor-send!
   actor-recv!
   actor-yield!
   actor-watch-irq!)
  (import (scheme base)
          (only (laco core)
                actor-spawn
                actor-self
                actor-send!
                actor-recv!
                actor-yield!
                actor-watch-irq!))
  (begin
    (define irq-rising 1)
    (define irq-falling 2)
    (define irq-both 3)

    (define (spawn thunk)
      (actor-spawn thunk))

    (define (self)
      (actor-self))

    (define (send! pid msg)
      (actor-send! pid msg))

    (define (recv! . rest)
      (if (null? rest)
          (actor-recv! -1)
          (actor-recv! (car rest))))

    (define (irq-watch! pin flags)
      (actor-watch-irq! pin flags))

    (define (irq-unwatch! pin)
      (actor-watch-irq! pin 0))

    (define (irq-event-pin ev)
      (quotient ev 256))

    (define (irq-event-edge ev)
      (modulo ev 256))

    ;; Register a two-half hardware IRQ handler:
    ;;   Top-half (Zephyr ISR): pushes (pid, pin, edge) into bounded k_msgq
    ;;     with zero VM entry and zero heap allocation.
    ;;   Bottom-half (Scheme Actor): wakes immediately on hardware IRQ and
    ;;     calls (handler pin edge). Return #t to stay armed, #f to detach.
    (define (irq-on! pin flags handler)
      (spawn
       (lambda ()
         (irq-watch! pin flags)
         (let loop ((_ 0))
           (let ((ev (recv!)))
             (cond
              ((or (not ev) (eq? ev 'stop))
               (irq-unwatch! pin))
              ((handler (irq-event-pin ev) (irq-event-edge ev))
               (loop 0))
              (else
               (irq-unwatch! pin))))))))

    ;; Detach and stop a handler Actor created by irq-on!.
    (define (irq-off! pid)
      (send! pid 'stop))))
