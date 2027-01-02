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

;; (animula board stm32f4_disco@1.0.0) -- Board module for STMicroelectronics
;; STM32F4-DISCOVERY (STM32F407VGT6, 168 MHz, 1 MiB Flash / 192 KiB RAM).
;; Provides verified pin/bus indices and an automatic boot-time BSP sentinel.

(define-library (animula board stm32f4_disco@1.0.0)
  (laco-tier full)
  (export
   board-expected-id
   led-green
   led-orange
   led-red
   btn-user
   i2c-bus-1)
  (import (scheme base)
          (only (laco core)
                get-board-id))
  (begin
    (define board-expected-id "stm32f4_disco@1.0.0")

    ;; Matches vos_zephyr.c zephyr_gpio_tab:
    ;;   0 = led0 (LD4 green, PD12)
    ;;   1 = led1 (LD3 orange, PD13)
    ;;   2 = led2 (LD5 red, PD14)
    ;;   3 = sw0  (blue user button, PA0)
    (define led-green 0)
    (define led-orange 1)
    (define led-red 2)
    (define btn-user 3)

    ;; I2C1: PB6 (SCL) / PB9 (SDA) on P2 header (400 kHz).
    (define i2c-bus-1 1)

    ;; Automatic boot-time sentinel: verify standard BSP board id on import.
    (let ((id (get-board-id)))
      (if (and (string? id) (string=? id board-expected-id))
          #t
          (error "board mismatch: expected stm32f4_disco@1.0.0" id)))))
