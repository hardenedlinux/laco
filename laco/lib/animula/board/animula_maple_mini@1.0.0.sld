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

;; (animula board animula_maple_mini@1.0.0) -- Board module for Baite BTE14-07A
;; / LeafLabs Maple Mini (STM32F103CBT6, 128 KB Flash / 20 KB SRAM).
;; Provides verified pin/bus indices and an automatic boot-time BSP sentinel.

(define-library (animula board animula_maple_mini@1.0.0)
  (laco-tier full)
  (export
   board-expected-id
   led-blue
   btn-user
   i2c-bus-1
   i2c-bus-2)
  (import (scheme base)
          (only (laco core)
                get-board-id))
  (begin
    (define board-expected-id "animula_maple_mini@1.0.0")

    ;; Matches vos_zephyr.c zephyr_gpio_tab: 0 = led0 (PB1 / d1=33), 3 = sw0 (PB8 / but=32).
    (define led-blue 0)
    (define btn-user 3)

    ;; I2C1: PB6 (SCL, pin 16) / PB7 (SDA, pin 15); I2C2: PB10 (pin 1) / PB11 (pin 0).
    (define i2c-bus-1 1)
    (define i2c-bus-2 2)

    ;; Automatic boot-time sentinel: verify standard BSP board id on import.
    (let ((id (get-board-id)))
      (if (and (string? id) (string=? id board-expected-id))
          #t
          (error "board mismatch: expected animula_maple_mini@1.0.0" id)))))
