;; SPDX-License-Identifier: GPL-3.0-or-later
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
