;; SPDX-License-Identifier: GPL-3.0-or-later
;; (animula pubsub) -- unified topic pub/sub abstraction over:
;;   'local  in-process routing (callbacks + Actor mailboxes)
;;   'mqtt   TCP MQTT 3.1.1 broker via (animula mqtt)
;;   'ble    Alonzo multiplexed FT_PUBSUB (0x20) frames via link-send!/link-recv
;;
;; Bus representation: #(an-bus kind handle subs actors)
;;   subs   = ((topic . handler-proc) ...)
;;   actors = ((topic . actor-pid) ...)

(define-library (animula pubsub)
  (laco-tier full)
  (export
   bus-open-local
   bus-open-mqtt
   bus-open-mqtts
   bus-open-ble
   bus-publish
   bus-subscribe
   bus-bind-actor!
   bus-poll
   bus-close)
  (import (scheme base)
          (only (laco core)
                %bytevector-copy
                link-send!
                link-recv)
          (animula actor)
          (animula net)
          (animula mqtt))
  (begin
    (define %bus-tag (quote an-bus))
    (define %op-pub 1)
    (define %op-sub 2)

    (define (%make-bus kind handle)
      (vector %bus-tag kind handle (quote ()) (quote ())))

    (define (bus-open-local)
      (%make-bus (quote local) #f))

    (define (bus-open-mqtt host port client-id)
      (let ((sd (mqtt-connect host port client-id)))
        (if sd
            (%make-bus (quote mqtt) sd)
            #f)))

    (define (bus-open-mqtts host port client-id ca-pem)
      (let ((sd (mqtt-connect-tls host port client-id ca-pem)))
        (if sd
            (%make-bus (quote mqtt) sd)
            #f)))

    (define (bus-open-ble)
      (%make-bus (quote ble) #t))

    (define (%call-sub entry topic payload)
      (if (equal? (car entry) topic)
          ((cdr entry) topic payload)
          #t))

    (define (%dispatch-subs subs topic payload)
      (if (null? subs)
          #t
          (begin
            (%call-sub (car subs) topic payload)
            (%dispatch-subs (cdr subs) topic payload))))

    (define (%send-actor entry topic payload)
      (if (equal? (car entry) topic)
          (actor-send! (cdr entry) (cons topic payload))
          #t))

    (define (%dispatch-actors actors topic payload)
      (if (null? actors)
          #t
          (begin
            (%send-actor (car actors) topic payload)
            (%dispatch-actors (cdr actors) topic payload))))

    (define (%dispatch-all bus topic payload)
      (%dispatch-subs (vector-ref bus 3) topic payload)
      (%dispatch-actors (vector-ref bus 4) topic payload)
      (cons topic payload))

    (define (%encode-ble-frame op topic payload)
      (let ((tb (string->bytes topic))
            (pb (if (bytevector? payload) payload (string->bytes payload))))
        (let ((tlen (bytevector-length tb))
              (plen (bytevector-length pb)))
          (let ((hdr (make-bytevector 2 0)))
            (bytevector-u8-set! hdr 0 op)
            (bytevector-u8-set! hdr 1 tlen)
            (if (= plen 0)
                (bytes-append hdr tb)
                (bytes-append hdr (bytes-append tb pb)))))))

    (define (%decode-ble-pub bv)
      (let ((n (bytevector-length bv)))
        (if (< n 2)
            #f
            (if (not (= (bytevector-u8-ref bv 0) %op-pub))
                #f
                (let ((tlen (bytevector-u8-ref bv 1)))
                  (if (> (+ 2 tlen) n)
                      #f
                      (cons (bytes->string (%bytevector-copy bv 2 (+ 2 tlen)))
                            (bytes->string (%bytevector-copy bv (+ 2 tlen) n)))))))))

    (define (bus-subscribe bus topic handler)
      (vector-set! bus 3 (cons (cons topic handler) (vector-ref bus 3)))
      (let ((kind (vector-ref bus 1))
            (h (vector-ref bus 2)))
        (cond
         ((eq? kind (quote mqtt))
          (mqtt-subscribe h topic))
         ((eq? kind (quote ble))
          (if (link-send! (%encode-ble-frame %op-sub topic #u8())) #t #f))
         (else #t))))

    (define (bus-bind-actor! bus topic pid)
      (vector-set! bus 4 (cons (cons topic pid) (vector-ref bus 4)))
      (let ((kind (vector-ref bus 1))
            (h (vector-ref bus 2)))
        (cond
         ((eq? kind (quote mqtt))
          (mqtt-subscribe h topic))
         ((eq? kind (quote ble))
          (if (link-send! (%encode-ble-frame %op-sub topic #u8())) #t #f))
         (else #t))))

    (define (bus-publish bus topic payload)
      (let ((kind (vector-ref bus 1))
            (h (vector-ref bus 2)))
        (cond
         ((eq? kind (quote local))
          (%dispatch-all bus topic payload)
          #t)
         ((eq? kind (quote mqtt))
          (mqtt-publish h topic payload))
         ((eq? kind (quote ble))
          (if (link-send! (%encode-ble-frame %op-pub topic payload)) #t #f))
         (else #f))))

    (define (bus-poll bus timeout-ms)
      (let ((kind (vector-ref bus 1))
            (h (vector-ref bus 2)))
        (cond
         ((eq? kind (quote mqtt))
          (let ((ev (mqtt-poll h timeout-ms)))
            (if (pair? ev)
                (%dispatch-all bus (car ev) (cdr ev))
                ev)))
         ((eq? kind (quote ble))
          (let ((bv (link-recv timeout-ms)))
            (if (or (not bv) (= (bytevector-length bv) 0))
                #f
                (let ((ev (%decode-ble-pub bv)))
                  (if (pair? ev)
                      (%dispatch-all bus (car ev) (cdr ev))
                      #f)))))
         (else #f))))

    (define (bus-close bus)
      (let ((kind (vector-ref bus 1))
            (h (vector-ref bus 2)))
        (vector-set! bus 3 (quote ()))
        (vector-set! bus 4 (quote ()))
        (if (eq? kind (quote mqtt))
            (mqtt-disconnect h)
            #t)))))
