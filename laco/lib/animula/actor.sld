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
   on-irq!
   off-irq!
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
      (modulo ev 256))

    ;; Register a two-half hardware IRQ handler:
    ;;   Top-half (Zephyr ISR): pushes (pid, pin, edge) into bounded k_msgq
    ;;     with zero VM entry and zero heap allocation.
    ;;   Bottom-half (Scheme Actor): wakes immediately on hardware IRQ and
    ;;     calls (handler pin edge). Return #t to stay armed, #f to detach.
    (define (on-irq! pin flags handler)
      (spawn
       (lambda ()
         (watch-irq! pin flags)
         (let loop ()
           (let ((ev (recv!)))
             (cond
              ((or (not ev) (eq? ev 'stop))
               (unwatch-irq! pin))
              ((handler (irq-event-pin ev) (irq-event-edge ev))
               (loop))
              (else
               (unwatch-irq! pin))))))))

    ;; Detach and stop a handler Actor created by on-irq!.
    (define (off-irq! pid)
      (send! pid 'stop))))
