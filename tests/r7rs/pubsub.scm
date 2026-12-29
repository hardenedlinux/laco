;; (animula pubsub) unified local + BLE-loopback + Actor routing tests.
(import (scheme base)
        (animula actor)
        (animula json)
        (animula pubsub)
        (chibi test))

(define (run-tests)
  (test-begin "animula pubsub")

  ;; 1. Local bus with callback and bound Actor
  (let ((got (vector ""))
        (actor-got (vector ""))
        (bus (bus-open-local)))
    (bus-subscribe bus "room/temp"
                   (lambda (topic payload)
                     (vector-set! got 0 payload)))
    (let ((pid (actor-spawn
                (lambda ()
                  (let ((msg (actor-recv! 1000)))
                    (if (pair? msg)
                        (vector-set! actor-got 0 (cdr msg))
                        #f))))))
      (bus-bind-actor! bus "room/temp" pid)
      (test #t (bus-publish bus "room/temp" (json-stringify (list (cons "t" 23)))))
      (actor-yield!)
      (test "{\"t\":23}" (vector-ref got 0))
      (test 23 (json-ref (json-parse (vector-ref actor-got 0)) "t" -1))
      (test #t (bus-close bus))))

  ;; 2. BLE/link loopback bus (FT_PUBSUB frames over os_link_send/os_link_recv)
  (let ((ble-got (vector ""))
        (ble (bus-open-ble)))
    (test #t (bus-subscribe ble "node/led"
                            (lambda (topic payload)
                              (vector-set! ble-got 0 payload))))
    ;; First queued frame is SUB (op=2); bus-poll returns #f and skips it.
    (test #f (bus-poll ble 50))
    (test #t (bus-publish ble "node/led" "{\"on\":true}"))
    (let ((ev (bus-poll ble 50)))
      (test "node/led" (car ev))
      (test #t (json-ref (json-parse (cdr ev)) "on" #f))
      (test "{\"on\":true}" (vector-ref ble-got 0)))
    (test #t (bus-close ble)))

  (test-end))

(run-tests)
