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

;; (animula sys) -- System uptime, sleep, board id, and reset helpers.

(define-library (animula sys)
  (laco-tier full)
  (export
   uptime-ms
   sleep-us
   sleep-ms
   board-id
   reset!
   sched-me-to-os!)
  (import (scheme base)
          (only (laco core)
                uptime-ms
                usleep
                get-board-id
                vm-reset!
                sched-me-to-os!))
  (begin
    (define (sleep-us us)
      (usleep us))

    (define (sleep-ms ms)
      (usleep (* ms 1000)))

    (define (board-id)
      (get-board-id))

    (define (reset!)
      (vm-reset!))))
