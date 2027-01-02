;; (animula sdd) Software-Defined Device heartbeat, shadow, gated policy
;; hot-swap, and rollback tests.
(import (scheme base)
        (srfi 180)
        (animula pubsub)
        (animula sdd)
        (chibi test))

(define (jref s key default)
  (let ((e (assq key (json-read (open-input-string s)))))
    (if e (cdr e) default)))

(define (run-tests)
  (test-begin "animula sdd")

  (let ((hb (vector ""))
        (sh (vector ""))
        (ack (vector ""))
        (bus (bus-open-local)))
    (bus-subscribe bus "sdd/node-1/heartbeat"
                   (lambda (t p) (vector-set! hb 0 p)))
    (bus-subscribe bus "sdd/node-1/shadow/reported"
                   (lambda (t p) (vector-set! sh 0 p)))
    (bus-subscribe bus "sdd/node-1/ota/ack"
                   (lambda (t p) (vector-set! ack 0 p)))

    (let ((dev (sdd-make-device "node-1" "0.6.1" bus 1)))
      (test 1 (sdd-active-version dev))
      (test #t (sdd-publish-heartbeat! dev 42))
      (test 42 (jref (vector-ref hb 0) (quote uptime) -1))
      (test "0.6.1" (jref (vector-ref hb 0) (quote fw) ""))

      (test #t (sdd-update-shadow! dev "mode" "eco"))
      (test "eco" (sdd-shadow-ref dev "mode" ""))
      (test "eco" (jref (vector-ref sh 0) (quote mode) ""))
      ;; External shadow mutation of policy_ver must be rejected.
      (test #f (sdd-update-shadow! dev "policy_ver" 99))
      (test 1 (sdd-shadow-ref dev "policy_ver" -1))

      ;; Reject unsigned policy
      (test #f (sdd-apply-policy! dev 2 "abc" #f #t))
      (test 1 (sdd-active-version dev))
      (test "unsigned" (jref (vector-ref ack 0) (quote reason) ""))

      ;; Reject unverified bytecode
      (test #f (sdd-apply-policy! dev 2 "abc" #t #f))
      (test 1 (sdd-active-version dev))
      (test "verify-failed" (jref (vector-ref ack 0) (quote reason) ""))

      ;; Reject downgrade
      (test #f (sdd-apply-policy! dev 1 "abc" #t #t))
      (test "downgrade" (jref (vector-ref ack 0) (quote reason) ""))

      ;; Apply valid signed + verified policy v2
      (test #t (sdd-apply-policy! dev 2 "deadbeef" #t #t))
      (test 2 (sdd-active-version dev))
      (test 2 (sdd-shadow-ref dev "policy_ver" -1))
      (test "applied" (jref (vector-ref ack 0) (quote status) ""))

      ;; Roll back to v1
      (test 1 (sdd-rollback! dev "fault"))
      (test 1 (sdd-active-version dev))
      (test 1 (sdd-shadow-ref dev "policy_ver" -1))
      (test "rolled-back" (jref (vector-ref ack 0) (quote status) "")))

    (bus-close bus))

  ;; Plaintext BLE bus must reject remote policy apply (requires TLS or local).
  (let ((ack2 (vector ""))
        (ble (bus-open-ble)))
    (bus-subscribe ble "sdd/node-2/ota/ack"
                   (lambda (t p) (vector-set! ack2 0 p)))
    (let ((dev2 (sdd-make-device "node-2" "0.6.1" ble 1)))
      (test #f (sdd-apply-policy! dev2 2 "cafebabe" #t #t))
      (test 1 (sdd-active-version dev2)))
    (bus-close ble))

  (test-end))

(run-tests)
