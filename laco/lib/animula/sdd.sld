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

;; (animula sdd) -- Software-Defined Device (SDD) runtime helpers:
;;   - JSON heartbeat reporting on sdd/<id>/heartbeat
;;   - Device Shadow reporting on sdd/<id>/shadow/reported
;;   - Gated policy hot-swap (requires TLS/local bus + signature + bytecode verify + monotonic version)
;;   - Automatic/explicit rollback to prev-ver
;;
;; Device vector: #(an-sdd id fw-ver bus active-ver prev-ver policy-hash shadow)

(define-library (animula sdd)
  (laco-tier full)
  (export
   sdd-make-device
   sdd-active-version
   sdd-publish-heartbeat!
   sdd-update-shadow!
   sdd-shadow-ref
   sdd-apply-policy!
   sdd-rollback!)
  (import (scheme base)
          (srfi 180)
          (animula pubsub))
  (begin
    (define (%json->string obj)
      (let ((p (open-output-string)))
        (json-write obj p)
        (get-output-string p)))

    (define (%assoc-key xs key default)
      (let ((e (assoc key xs)))
        (if e (cdr e) default)))
    (define %sdd-tag (quote an-sdd))
    (define %max-policy-ver 65535)

    (define (sdd-make-device id fw-ver bus initial-ver)
      (if (or (not (integer? initial-ver))
              (< initial-ver 1)
              (> initial-ver %max-policy-ver))
          (error "sdd: initial-ver must be in 1..65535" initial-ver)
          (vector %sdd-tag id fw-ver bus initial-ver initial-ver ""
                  (list (cons "policy_ver" initial-ver)))))

    (define (sdd-active-version dev)
      (vector-ref dev 4))

    (define (%topic dev suffix)
      (string-append "sdd/" (vector-ref dev 1) "/" suffix))

    (define (%alist-replace xs key val)
      (if (null? xs)
          (list (cons key val))
          (let ((entry (car xs)))
            (if (equal? (car entry) key)
                (cons (cons key val) (cdr xs))
                (cons entry (%alist-replace (cdr xs) key val))))))

    (define (%set-shadow! dev key val)
      (let ((updated (%alist-replace (vector-ref dev 7) key val)))
        (vector-set! dev 7 updated)
        (bus-publish (vector-ref dev 3)
                     (%topic dev "shadow/reported")
                     (%json->string updated))))

    ;; Protect "policy_ver" from direct external mutation so shadow always
    ;; mirrors sdd-active-version.
    (define (sdd-update-shadow! dev key val)
      (if (equal? key "policy_ver")
          #f
          (%set-shadow! dev key val)))

    (define (sdd-shadow-ref dev key default)
      (%assoc-key (vector-ref dev 7) key default))

    (define (sdd-publish-heartbeat! dev uptime-sec)
      (let ((payload (%json->string
                      (list (cons (quote id) (vector-ref dev 1))
                            (cons (quote fw) (vector-ref dev 2))
                            (cons (quote policy_ver) (vector-ref dev 4))
                            (cons (quote uptime) uptime-sec)))))
        (bus-publish (vector-ref dev 3)
                     (%topic dev "heartbeat")
                     payload)))

    (define (%publish-ack dev status ver reason)
      (let ((payload (%json->string
                      (list (cons (quote status) status)
                            (cons (quote version) ver)
                            (cons (quote reason) reason)))))
        (bus-publish (vector-ref dev 3)
                     (%topic dev "ota/ack")
                     payload)))

    (define (%secure-bus? bus)
      (and (eq? (bus-state bus) (quote open))
           (or (bus-tls? bus)
               (eq? (bus-transport bus) (quote local)))))

    (define (sdd-apply-policy! dev new-ver policy-hash sig-ok? verify-ok?)
      (let ((cur (vector-ref dev 4))
            (bus (vector-ref dev 3)))
        (cond
         ((not (%secure-bus? bus))
          (if (eq? (bus-state bus) (quote open))
              (%publish-ack dev "rejected" new-ver "no-tls")
              #f)
          #f)
         ((or (not (integer? new-ver))
              (< new-ver 1)
              (> new-ver %max-policy-ver))
          (%publish-ack dev "rejected" new-ver "invalid-version")
          #f)
         ((not sig-ok?)
          (%publish-ack dev "rejected" new-ver "unsigned")
          #f)
         ((not verify-ok?)
          (%publish-ack dev "rejected" new-ver "verify-failed")
          #f)
         ((<= new-ver cur)
          (%publish-ack dev "rejected" new-ver "downgrade")
          #f)
         (else
          (vector-set! dev 5 cur)
          (vector-set! dev 4 new-ver)
          (vector-set! dev 6 policy-hash)
          (%set-shadow! dev "policy_ver" new-ver)
          (%publish-ack dev "applied" new-ver "ok")
          #t))))

    (define (sdd-rollback! dev reason)
      (let ((prev (vector-ref dev 5)))
        (vector-set! dev 4 prev)
        (%set-shadow! dev "policy_ver" prev)
        (%publish-ack dev "rolled-back" prev reason)
        prev))))
