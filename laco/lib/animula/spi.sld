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

;; (animula spi) -- high-level SPI helpers over integer-indexed VM primitives.
;;
;; Low-level primitive takes integer bus ID (2 = spi2 on Alonzo; spi1 is
;; reserved for the microSD/TF card) and optional software CS pin index or #f.

(define-library (animula spi)
  (laco-tier full)
  (export
   spi2
   spi-device
   spi-dev-bus
   spi-dev-cs
   spi-xfer!
   spi-transceive!)
  (import (scheme base)
          (only (laco core)
                spi-transceive!))
  (begin
    (define spi2 2)

    (define (spi-device bus cs-pin)
      (cons bus cs-pin))

    (define (spi-dev-bus dev)
      (car dev))

    (define (spi-dev-cs dev)
      (cdr dev))

    (define (spi-xfer! dev tx-bv rx-len)
      (spi-transceive! (car dev) (cdr dev) tx-bv rx-len))))
