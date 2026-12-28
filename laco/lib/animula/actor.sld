;; SPDX-License-Identifier: GPL-3.0-or-later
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
   yield!
   watch-irq!
   unwatch-irq!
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

    (define (yield!)
      (actor-yield!))

    (define (watch-irq! pin flags)
      (actor-watch-irq! pin flags))

    (define (unwatch-irq! pin)
      (actor-watch-irq! pin 0))

    (define (irq-event-pin ev)
      (quotient ev 256))

    (define (irq-event-edge ev)
      (modulo ev 256))))
