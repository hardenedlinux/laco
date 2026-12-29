;; (animula sdd) Software-Defined Device heartbeat, shadow, gated policy
;; hot-swap, and rollback tests.
(import (scheme base)
        (animula json)
        (animula pubsub)
        (animula sdd)
        (chibi test))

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
      (test 42 (json-ref (json-parse (vector-ref hb 0)) "uptime" -1))
      (test "0.6.1" (json-ref (json-parse (vector-ref hb 0)) "fw" ""))

      (test #t (sdd-update-shadow! dev "mode" "eco"))
      (test "eco" (sdd-shadow-ref dev "mode" ""))
      (test "eco" (json-ref (json-parse (vector-ref sh 0)) "mode" ""))

      ;; Reject unsigned policy
      (test #f (sdd-apply-policy! dev 2 "abc" #f #t))
      (test 1 (sdd-active-version dev))
      (test "unsigned" (json-ref (json-parse (vector-ref ack 0)) "reason" ""))

      ;; Reject unverified bytecode
      (test #f (sdd-apply-policy! dev 2 "abc" #t #f))
      (test 1 (sdd-active-version dev))
      (test "verify-failed" (json-ref (json-parse (vector-ref ack 0)) "reason" ""))

      ;; Reject downgrade
      (test #f (sdd-apply-policy! dev 1 "abc" #t #t))
      (test "downgrade" (json-ref (json-parse (vector-ref ack 0)) "reason" ""))

      ;; Apply valid signed + verified policy v2
      (test #t (sdd-apply-policy! dev 2 "deadbeef" #t #t))
      (test 2 (sdd-active-version dev))
      (test 2 (sdd-shadow-ref dev "policy_ver" -1))
      (test "applied" (json-ref (json-parse (vector-ref ack 0)) "status" ""))

      ;; Roll back to v1
      (test 1 (sdd-rollback! dev "fault"))
      (test 1 (sdd-active-version dev))
      (test 1 (sdd-shadow-ref dev "policy_ver" -1))
      (test "rolled-back" (json-ref (json-parse (vector-ref ack 0)) "status" "")))

    (bus-close bus))

  (test-end))

(run-tests)
