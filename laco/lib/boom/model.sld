;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2026
;;      "Mu Lei" known as "NalaGinrut" <mulei@gnu.org>
;;  Laco is free software: you can redistribute it and/or modify
;;  it under the terms of the GNU General Public License published
;;  by the Free Software Foundation, either version 3 of the License,
;;  or (at your option) any later version.
;;
;;  Laco is distributed in the hope that it will be useful, but WITHOUT
;;  ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
;;  or FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public
;;  License for more details.
;;
;;  You should have received a copy of the GNU General Public License
;;  along with this program. If not, see <http://www.gnu.org/licenses/>.

;; (boom model) -- read-only inference helpers for animula-boom.
;; Maps 1:1 to the `model' helper category in animula-ng's ISA spec.
;;
;; Model packages are loaded, verified, and RCU-swapped independently of
;; policy .lef files (via --model in animula-vm or /dev/animula-boom-model
;; in the kernel module). Every exported helper resolves directly to the
;; corresponding VM primitive.

(define-library (boom model)
  (laco-tier full kernel)
  (laco-category boom)
  (export
   model-loaded?
   model-cost
   model-hash
   model-choose
   model-choose-ids)
  (import (only (laco core)
                model-loaded?
                model-cost
                model-hash
                model-choose
                model-choose-ids)))
