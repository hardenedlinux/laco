;;  -*-  indent-tabs-mode:nil; coding: utf-8 -*-
;;  Copyright (C) 2026
;;      "Mu Lei" known as "NalaGinrut" <mulei@gnu.org>
;;  Laco is free software: you can redistribute it and/or modify
;;  it under the terms of the GNU General Public License published
;;  by the Free Software Foundation, either version 3 of the License,
;;  or (at your option) any later version.
;;
;;  Laco is distributed in the hope that it will be useful,
;;  but WITHOUT ANY WARRANTY; without even the implied warranty of
;;  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
;;  GNU General Public License for more details.
;;
;;  You should have received a copy of the GNU General Public License
;;  along with this program. If not, see <http://www.gnu.org/licenses/>.

;; (boom learn) -- online-learning helpers for animula-boom.
;; Maps 1:1 to the `learn' helper category in animula-ng's ISA spec.
;;
;; Declare objects statically at top level with `define-learn':
;;   (define-learn rate (ewma 4))
;;   (define-learn seen (cms 8 4))
;;   (define-learn lat  (hist (10 20 50 100 200)))
;;   (define-learn head (lin 4 655 64 -1000 1000))
;;
;; Every exported helper resolves directly to the corresponding VM
;; primitive, so importing this library adds no dead code.

(define-library (boom learn)
  (laco-tier full kernel)
  (laco-category boom)
  (export
   define-learn
   learn-ewma-update!
   learn-ewma-zscore
   learn-ewma-mean
   learn-cms-add!
   learn-cms-query
   learn-cms-freq
   learn-cms-decay!
   learn-hist-add!
   learn-hist-quantile
   learn-hist-decay!
   learn-lin-score
   learn-lin-update!
   learn-state-hash
   learn-snapshot!
   learn-restore!
   learn-reference-hash)
  (import (only (laco core)
                define-learn
                learn-ewma-update!
                learn-ewma-zscore
                learn-ewma-mean
                learn-cms-add!
                learn-cms-query
                learn-cms-freq
                learn-cms-decay!
                learn-hist-add!
                learn-hist-quantile
                learn-hist-decay!
                learn-lin-score
                learn-lin-update!
                learn-state-hash
                learn-snapshot!
                learn-restore!
                learn-reference-hash)))
