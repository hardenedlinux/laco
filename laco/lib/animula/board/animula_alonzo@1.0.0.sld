;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2027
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

;; (animula board animula_alonzo@1.0.0) -- Reference certified board module
;; for Animula Alonzo (STM32F411).  Provides verified pin/bus capability
;; indices and an automatic boot-time BSP board-id sentinel check.
;;
;; NOTE: white LED (PA15) and SPI1 (TF card) are intentionally excluded
;; from the firmware capability table to preserve DFU White Mode and SD I/O.

(define-library (animula board animula_alonzo@1.0.0)
  (laco-tier full)
  (export
   board-expected-id
   led-red
   led-green
   led-blue
   btn-user
   pin-pb8
   pin-pb9
   pin-pb5
   pin-pb6
   pin-pb7
   i2c-bus-2
   i2c-bus-3
   spi-bus-2)
  (import (scheme base)
          (only (laco core)
                get-board-id))
  (begin
    (define board-expected-id "animula_alonzo@1.0.0")

    (define led-red 0)
    (define led-green 1)
    (define led-blue 2)
    (define btn-user 3)
    (define pin-pb8 4)
    (define pin-pb9 5)
    (define pin-pb5 6)
    (define pin-pb6 7)
    (define pin-pb7 8)

    (define i2c-bus-2 2)
    (define i2c-bus-3 3)
    (define spi-bus-2 2)

    ;; Automatic boot-time sentinel: verify standard BSP board id on import.
    (let ((id (get-board-id)))
      (if (and (string? id) (string=? id board-expected-id))
          #t
          (error "board mismatch: expected animula_alonzo@1.0.0" id)))))
