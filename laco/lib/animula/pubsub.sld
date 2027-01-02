;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2026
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

;; (animula pubsub) -- unified topic pub/sub abstraction over:
;;   'local  in-process routing (callbacks + Actor mailboxes)
;;   'mqtt   TCP MQTT 3.1.1 broker via (animula mqtt)
;;   'mqtts  TLS 1.2+ MQTT 3.1.1 broker via (animula mqtt)
;;   'ble    Alonzo multiplexed FT_PUBSUB (0x20) frames via link-send!/link-recv
;;
;; Bus representation: #(an-bus kind handle subs actors state next-pid)
;;   kind     = 'local | 'mqtt | 'mqtts | 'ble
;;   handle   = #f (local/closed) | sd (mqtt/mqtts) | #t (ble)
;;   subs     = ((topic . handler-proc) ...)  (max 16)
;;   actors   = ((topic . actor-pid) ...)     (max 8)
;;   state    = 'open | 'degraded | 'closed
;;   next-pid = 1..65535 (wraps 65535 -> 1)

(define-library (animula pubsub)
  (laco-tier full)
  (export
   bus-open-local
   bus-open-mqtt
   bus-open-mqtts
   bus-open-ble
   bus-transport
   bus-state
   bus-tls?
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
    (define %max-subs 16)
    (define %max-actors 8)
    (define %max-ble-frame 240)

    (define (%make-bus kind handle)
      (vector %bus-tag kind handle (quote ()) (quote ()) (quote open) 1))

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
            (%make-bus (quote mqtts) sd)
            #f)))

    (define (bus-open-ble)
      (%make-bus (quote ble) #t))

    (define (bus-transport bus)
      (vector-ref bus 1))

    (define (bus-state bus)
      (vector-ref bus 5))

    (define (bus-tls? bus)
      (and (not (eq? (vector-ref bus 5) (quote closed)))
           (eq? (vector-ref bus 1) (quote mqtts))))

    (define (%bus-open? bus)
      (eq? (vector-ref bus 5) (quote open)))

    (define (%bus-mqtt-kind? kind)
      (or (eq? kind (quote mqtt))
          (eq? kind (quote mqtts))))

    (define (%bus-next-pid! bus)
      (let ((pid (vector-ref bus 6)))
        (vector-set! bus 6 (if (>= pid 65535) 1 (+ pid 1)))
        pid))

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

    ;; Returns #f if topic or total frame exceeds ALONZO_FRAME_MAX_PAYLOAD (240 B).
    (define (%encode-ble-frame op topic payload)
      (let ((tb (string->bytes topic))
            (pb (if (bytevector? payload) payload (string->bytes payload))))
        (let ((tlen (bytevector-length tb))
              (plen (bytevector-length pb)))
          (if (or (> tlen 238) (> (+ 2 (+ tlen plen)) %max-ble-frame))
              #f
              (let ((hdr (make-bytevector 2 0)))
                (bytevector-u8-set! hdr 0 op)
                (bytevector-u8-set! hdr 1 tlen)
                (if (= plen 0)
                    (bytes-append hdr tb)
                    (bytes-append hdr (bytes-append tb pb))))))))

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

    (define (%remote-subscribe! bus topic)
      (let ((kind (vector-ref bus 1))
            (h (vector-ref bus 2)))
        (cond
         ((%bus-mqtt-kind? kind)
          (let ((pid (%bus-next-pid! bus)))
            (let ((res (mqtt-subscribe-ex
                        h topic pid
                        (lambda (t p) (%dispatch-all bus t p)))))
              (if (eq? res (quote eof))
                  (begin
                    (vector-set! bus 5 (quote degraded))
                    #f)
                  (eq? res #t)))))
         ((eq? kind (quote ble))
          (let ((frame (%encode-ble-frame %op-sub topic #u8())))
            (if (not frame)
                #f
                (if (link-send! frame) #t #f))))
         (else #t))))

    ;; Atomic subscribe: commit handler only if remote subscribe succeeds.
    (define (bus-subscribe bus topic handler)
      (if (not (%bus-open? bus))
          #f
          (if (>= (length (vector-ref bus 3)) %max-subs)
              #f
              (if (%remote-subscribe! bus topic)
                  (begin
                    (vector-set! bus 3 (cons (cons topic handler) (vector-ref bus 3)))
                    #t)
                  #f))))

    ;; Atomic actor bind: commit binding only if remote subscribe succeeds.
    (define (bus-bind-actor! bus topic pid)
      (if (not (%bus-open? bus))
          #f
          (if (>= (length (vector-ref bus 4)) %max-actors)
              #f
              (if (%remote-subscribe! bus topic)
                  (begin
                    (vector-set! bus 4 (cons (cons topic pid) (vector-ref bus 4)))
                    #t)
                  #f))))

    (define (bus-publish bus topic payload)
      (if (not (%bus-open? bus))
          #f
          (let ((kind (vector-ref bus 1))
                (h (vector-ref bus 2)))
            (cond
             ((eq? kind (quote local))
              (%dispatch-all bus topic payload)
              #t)
             ((%bus-mqtt-kind? kind)
              (mqtt-publish h topic payload))
             ((eq? kind (quote ble))
              (let ((frame (%encode-ble-frame %op-pub topic payload)))
                (if (not frame)
                    #f
                    (if (link-send! frame) #t #f))))
             (else #f)))))

    (define (bus-poll bus timeout-ms)
      (if (not (%bus-open? bus))
          #f
          (let ((kind (vector-ref bus 1))
                (h (vector-ref bus 2)))
            (cond
             ((%bus-mqtt-kind? kind)
              (let ((ev (mqtt-poll h timeout-ms)))
                (cond
                 ((eq? ev (quote eof))
                  (vector-set! bus 5 (quote degraded))
                  (quote eof))
                 ((pair? ev)
                  (%dispatch-all bus (car ev) (cdr ev)))
                 (else ev))))
             ((eq? kind (quote ble))
              (let ((bv (link-recv timeout-ms)))
                (if (or (not bv) (= (bytevector-length bv) 0))
                    #f
                    (let ((ev (%decode-ble-pub bv)))
                      (if (pair? ev)
                          (%dispatch-all bus (car ev) (cdr ev))
                          #f)))))
             (else #f)))))

    ;; Idempotent close: tears down handle once and marks bus closed.
    (define (bus-close bus)
      (if (eq? (vector-ref bus 5) (quote closed))
          #t
          (let ((kind (vector-ref bus 1))
                (h (vector-ref bus 2)))
            (vector-set! bus 1 (quote local))
            (vector-set! bus 2 #f)
            (vector-set! bus 3 (quote ()))
            (vector-set! bus 4 (quote ()))
            (vector-set! bus 5 (quote closed))
            (if (and (%bus-mqtt-kind? kind) h)
                (mqtt-disconnect h)
                #t))))))
