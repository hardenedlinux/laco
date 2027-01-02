;; (animula pubsub) unified local + BLE-loopback + Actor routing tests.
(import (scheme base)
        (animula actor)
        (srfi 180)
        (animula pubsub)
        (chibi test))

(define (jstr obj)
  (let ((p (open-output-string)))
    (json-write obj p)
    (get-output-string p)))

(define (jref s key default)
  (let ((e (assq key (json-read (open-input-string s)))))
    (if e (cdr e) default)))

(define (run-tests)
  (test-begin "animula pubsub")

  ;; 1. Local bus with callback and bound Actor
  (let ((got (vector ""))
        (actor-got (vector ""))
        (bus (bus-open-local)))
    (test (quote local) (bus-transport bus))
    (test (quote open) (bus-state bus))
    (test #f (bus-tls? bus))
    (bus-subscribe bus "room/temp"
                   (lambda (topic payload)
                     (vector-set! got 0 payload)))
    (let ((pid (actor-spawn
                (lambda ()
                  (let ((msg (actor-recv! 1000)))
                    (if (pair? msg)
                        (vector-set! actor-got 0 (cdr msg))
                        #f))))))
      (test #t (bus-bind-actor! bus "room/temp" pid))
      (test #t (bus-publish bus "room/temp" (jstr (list (cons (quote t) 23)))))
      (actor-yield!)
      (test "{\"t\":23}" (vector-ref got 0))
      (test 23 (jref (vector-ref actor-got 0) (quote t) -1))
      (test #t (bus-close bus))
      (test (quote closed) (bus-state bus))
      ;; Use-after-close guards and idempotent close
      (test #f (bus-publish bus "room/temp" "after"))
      (test #f (bus-subscribe bus "room/temp" (lambda (t p) #t)))
      (test #f (bus-poll bus 10))
      (test #t (bus-close bus))))

  ;; 2. BLE/link loopback bus (FT_PUBSUB frames over os_link_send/os_link_recv)
  (let ((ble-got (vector ""))
        (ble (bus-open-ble)))
    (test (quote ble) (bus-transport ble))
    (test (quote open) (bus-state ble))
    (test #f (bus-tls? ble))
    (test #t (bus-subscribe ble "node/led"
                            (lambda (topic payload)
                              (vector-set! ble-got 0 payload))))
    ;; First queued frame is SUB (op=2); bus-poll returns #f and skips it.
    (test #f (bus-poll ble 50))
    ;; Oversized BLE frames (> 240 B) fail cleanly with #f (no AN_E_RANGE).
    (let ((big (make-string 245 #\x)))
      (test #f (bus-publish ble "node/led" big))
      (test #f (bus-subscribe ble big (lambda (t p) #t))))
    (test #t (bus-publish ble "node/led" "{\"on\":true}"))
    (let ((ev (bus-poll ble 50)))
      (test "node/led" (car ev))
      (test #t (jref (cdr ev) (quote on) #f))
      (test "{\"on\":true}" (vector-ref ble-got 0)))
    (test #t (bus-close ble))
    (test (quote closed) (bus-state ble))
    (test #f (bus-publish ble "node/led" "after"))
    (test #t (bus-close ble)))

  (test-end))

(run-tests)
