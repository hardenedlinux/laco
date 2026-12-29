;; SPDX-License-Identifier: GPL-3.0-or-later
;; (animula mqtt) -- compact pure-Scheme MQTT 3.1.1 QoS 0 client over
;; (animula net) TCP sockets.

(define-library (animula mqtt)
  (laco-tier full)
  (export
   mqtt-connect
   mqtt-connect-tls
   mqtt-publish
   mqtt-subscribe
   mqtt-poll
   mqtt-ping
   mqtt-disconnect)
  (import (scheme base)
          (only (laco core) %bytevector-copy)
          (animula net))
  (begin
    (define (%u16-bv n)
      (let ((bv (make-bytevector 2 0)))
        (bytevector-u8-set! bv 0 (modulo (quotient n 256) 256))
        (bytevector-u8-set! bv 1 (modulo n 256))
        bv))

    (define (%encode-str s)
      (let ((sb (string->bytes s)))
        (bytes-append (%u16-bv (bytevector-length sb)) sb)))

    (define (%enc-rem-len-loop n acc)
      (let ((d (modulo n 128))
            (rest (quotient n 128)))
        (if (> rest 0)
            (%enc-rem-len-loop rest (cons (+ d 128) acc))
            (let ((lst (reverse (cons d acc))))
              (%list->bv lst (make-bytevector (length lst) 0) 0)))))

    (define (%list->bv lst bv i)
      (if (null? lst)
          bv
          (begin
            (bytevector-u8-set! bv i (car lst))
            (%list->bv (cdr lst) bv (+ i 1)))))

    (define (%packet hdr-byte payload)
      (let ((h (make-bytevector 1 hdr-byte))
            (rl (%enc-rem-len-loop (bytevector-length payload) (quote ()))))
        (bytes-append h (bytes-append rl payload))))

    (define (%read-exact sd need timeout-ms acc)
      (let ((got (bytevector-length acc)))
        (if (>= got need)
            acc
            (let ((chunk (sock-recv sd (- need got) timeout-ms)))
              (if (or (not chunk) (= (bytevector-length chunk) 0))
                  #f
                  (%read-exact sd need timeout-ms (bytes-append acc chunk)))))))

    (define (%read-rem-len sd timeout-ms mult val)
      (let ((b (%read-exact sd 1 timeout-ms #u8())))
        (if (not b)
            #f
            (let ((d (bytevector-u8-ref b 0)))
              (let ((nv (+ val (* (modulo d 128) mult))))
                (if (< d 128)
                    nv
                    (if (> mult 2097152)
                        #f
                        (%read-rem-len sd timeout-ms (* mult 128) nv))))))))

    (define (%bv-slice bv start end)
      (%bytevector-copy bv start end))

    ;; Connect to MQTT 3.1.1 broker (clean session, keepalive=60s).
    ;; Returns socket descriptor on success, #f on failure.
    (define (%mqtt-handshake sd client-id)
      (let ((vh (%encode-str "MQTT")))
        (let ((flags (make-bytevector 4 0)))
          (bytevector-u8-set! flags 0 4)
          (bytevector-u8-set! flags 1 2)
          (bytevector-u8-set! flags 2 0)
          (bytevector-u8-set! flags 3 60)
          (let ((pkt (%packet 16 (bytes-append vh (bytes-append flags (%encode-str client-id))))))
            (if (not (sock-send-all sd pkt))
                (begin (sock-close sd) #f)
                (let ((ack (%read-exact sd 4 3000 #u8())))
                  (if (and ack
                           (= (bytevector-u8-ref ack 0) 32)
                           (= (bytevector-u8-ref ack 1) 2)
                           (= (bytevector-u8-ref ack 3) 0))
                      sd
                      (begin (sock-close sd) #f))))))))

    (define (mqtt-connect host port client-id)
      (let ((sd (sock-connect host port)))
        (if (not sd)
            #f
            (%mqtt-handshake sd client-id))))

    (define (mqtt-connect-tls host port client-id ca-pem)
      (let ((sd (sock-connect-tls host port ca-pem)))
        (if (not sd)
            #f
            (%mqtt-handshake sd client-id))))

    (define (mqtt-publish sd topic payload)
      (let ((pl (if (bytevector? payload) payload (string->bytes payload))))
        (let ((pkt (%packet 48 (bytes-append (%encode-str topic) pl))))
          (if (sock-send-all sd pkt) #t #f))))

    (define (mqtt-subscribe sd topic)
      (let ((pid (%u16-bv 1))
            (qos (make-bytevector 1 0)))
        (let ((pkt (%packet 130 (bytes-append pid (bytes-append (%encode-str topic) qos)))))
          (if (not (sock-send-all sd pkt))
              #f
              (let ((ack (%read-exact sd 5 3000 #u8())))
                (if (and ack (= (bytevector-u8-ref ack 0) 144))
                    #t
                    #f))))))

    (define (mqtt-ping sd)
      (let ((pkt (make-bytevector 2 0)))
        (bytevector-u8-set! pkt 0 192)
        (if (sock-send-all sd pkt) #t #f)))

    (define (mqtt-disconnect sd)
      (let ((pkt (make-bytevector 2 0)))
        (bytevector-u8-set! pkt 0 224)
        (sock-send-all sd pkt)
        (sock-close sd)))

    ;; Poll next incoming packet. Returns:
    ;;   (cons topic-str payload-str) for PUBLISH
    ;;   'pingresp for PINGRESP
    ;;   #f on timeout or error
    (define (mqtt-poll sd timeout-ms)
      (let ((h (%read-exact sd 1 timeout-ms #u8())))
        (if (not h)
            #f
            (let ((ptype (quotient (bytevector-u8-ref h 0) 16))
                  (rlen (%read-rem-len sd timeout-ms 1 0)))
              (if (not rlen)
                  #f
                  (let ((body (if (= rlen 0) #u8() (%read-exact sd rlen timeout-ms #u8()))))
                    (if (not body)
                        #f
                        (cond
                         ((= ptype 3) ;; PUBLISH (QoS 0)
                          (if (< rlen 2)
                              #f
                              (let ((tlen (+ (* (bytevector-u8-ref body 0) 256)
                                             (bytevector-u8-ref body 1))))
                                (if (> (+ 2 tlen) rlen)
                                    #f
                                    (cons (bytes->string (%bv-slice body 2 (+ 2 tlen)))
                                          (bytes->string (%bv-slice body (+ 2 tlen) rlen)))))))
                         ((= ptype 13) ;; PINGRESP
                          (quote pingresp))
                         (else
                          (quote other))))))))))))

