;;; examples.el --- Examples/tests for CFrac  -*- lexical-binding: t -*-

;; SPDX-FileCopyrightText: © flandrew <https://flandrew.srht.site/listful>

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published
;; by the Free Software Foundation, either version 3 of the License,
;; or (at your option) any later version.
;;
;; This file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this file. If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;;
;; Examples-slash-regression-tests for CFrac functions.

;;;; Running the tests
;;
;;;;; From here
;;
;; 1. (eval-buffer)               ;<--C-x C-e
;;
;; 2. then either:
;;       M-x cfrac-dev-run-all-tests
;;
;;    or:
;;       M-x ert                  ; then add:  "^cfrac-.*"
;;
;;    or:
;;      (ert "^cfrac-.*")         ;<--C-x C-e
;;
;;    (See variable ‘ert-select-tests’ for other selectors, such as :new,
;;    :failed, etc.)
;;
;;;;; From the command line
;;
;; At the root folder of cfrac, execute:
;;
;;   ./run-tests.sh
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;



;;; Code:
;;;; Libraries

(require 'exemplify-ert)
(require 'dash)
(require 'ert)
(require 'f)
(require 'cfrac
         (->> (f-this-file)  f-parent  f-parent
              (f-expand "cfrac")))


;;;; Commands

(defun cfrac-dev-run-all-tests ()
  "Run interactively all available ERT tests for cfrac."
  (interactive)
  (ert-run-tests-interactively "^cfrac-.*"))


;;;; Examples
;;;;; In one direction

(exemplify-ert cfrac-flo->cfr
  (cfrac-flo->cfr -2.5135135135135135135) => [-3 2 18]
  (cfrac-flo->cfr 4.46236559139784946236) => [4 2 6 7]
  (cfrac-flo->cfr 1.43333333333333333333) => [1 2 3 4]
  (cfrac-flo->cfr 3.875)                  => [3 1 7]

  ;;;; Higher precision
  (cfrac-flo->cfr float-pi 20) => [3 7 15 1 292 1 1 1 2 1 3 1 14 3 3 23 1 1 7 4]
  (cfrac-flo->cfr float-e  20) => [2 1 2 1 1 4 1 1 6 1 1 8 1 1 10 1 1 12 1 1]
  (cfrac-flo->cfr (sqrt 2) 20) => [1 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2]

  ;; 1+√5                   1
  ;; ---- =  1 + ------------------------
  ;;  2                     1
  ;;             1 + --------------------
  ;;                        1
  ;;                 1 + ----------------
  ;;                     1 + ...

  (let ((float-φ (* .5 (1+ (sqrt 5)))))
    (cfrac-flo->cfr float-φ 30))
  => [1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1])

(exemplify-ert cfrac-cfr->fra
  (cfrac-cfr->fra [-3 2 18]) => '(-93 . 37)
  (cfrac-cfr->fra [4 2 6 7]) => '(415 . 93)
  (cfrac-cfr->fra [1 2 3 4]) => '(43 . 30)
  (cfrac-cfr->fra [3 1 7])   => '(31 . 8)

  ;;;; Different fractional approximations of π
  (mapcar (lambda (cfr)
            (cfrac-cfr->fra cfr))
          '([3]
            [3 7]
            [3 7 15]  ; i.e. 3 + 1/(7 + 1/15)
            [3 7 15 1]
            [3 7 15 1 292]))
  => '((3 . 1)           ; 3/1
       (22 . 7)          ; 22/7
       (333 . 106)       ; 333/106
       (355 . 113)       ; 355/113
       (103993 . 33102)) ; 103993/33102
  )

(exemplify-ert cfrac-fra->flo
  (cfrac-fra->flo '(-93 . 37)) ~> -2.5135135135135136
  (cfrac-fra->flo '(415 . 93)) ~> 4.462365591397849
  (cfrac-fra->flo '(43 . 30))  ~> 1.4333333333333333
  (cfrac-fra->flo '(31 . 8))   => 3.875)


;;;;; In the opposite direction

(exemplify-ert cfrac-flo->fra
  (cfrac-flo->fra -2.5135135135135135135) => '(-93 . 37)
  (cfrac-flo->fra 4.46236559139784946236) => '(415 . 93)
  (cfrac-flo->fra 1.43333333333333333333) => '(43 . 30)
  (cfrac-flo->fra 3.875)                  => '(31 . 8)

  ;;;; Different fractional approximations of π
  (mapcar (lambda (maxsteps)
            (cfrac-flo->fra float-pi maxsteps))
          '(1 2 3 4 5))
  => '((3 . 1)           ; 3/1
       (22 . 7)          ; 22/7
       (333 . 106)       ; 333/106
       (355 . 113)       ; 355/113
       (103993 . 33102)) ; 103993/33102
  )

(exemplify-ert cfrac-fra->cfr
  (cfrac-fra->cfr '(-93 . 37)) => [-3 2 18]
  (cfrac-fra->cfr '(415 . 93)) => [4 2 6 7]
  (cfrac-fra->cfr '(43 . 30))  => [1 2 3 4]
  (cfrac-fra->cfr '(31 . 8))   => [3 1 7]

  ;;;; Different continued fractional approximations of π
  (mapcar (lambda (fra)
            (cfrac-fra->cfr fra))
          '((3 . 1)            ; 3/1
            (22 . 7)           ; 22/7
            (333 . 106)        ; 333/106
            (355 . 113)        ; 355/113
            (103993 . 33102))) ; 103993/33102
  => '([3]
       [3 7]
       [3 7 15]  ; i.e. 3 + 1/(7 + 1/15)
       [3 7 16]
       [3 7 15 1 292]))

(exemplify-ert cfrac-cfr->flo
  (cfrac-cfr->flo [-3 2 18]) ~> -2.5135135135135136
  (cfrac-cfr->flo [4 2 6 7]) ~> 4.462365591397849
  (cfrac-cfr->flo [1 2 3 4]) ~> 1.4333333333333333
  (cfrac-cfr->flo [3 1 7])   => 3.875)


;;;;; Utilities

(exemplify-ert cfrac-canon-fra
  (cfrac-canon-fra '(36 . 8)) => '(9 . 2)
  (cfrac-canon-fra '(9 . 2))  => '(9 . 2))

(exemplify-ert cfrac-gcd
  (cfrac-gcd 36 8) => 4
  (cfrac-gcd 9 2)  => 1)


;;;;; Unsolved — not the expected results

(exemplify-ert cfrac--irrational-failures
  ;;;; Deviations from expected: when input is an irrational number and the
  ;;;; step count is high. Floating-point error. May not have a simple fix.
  ;;
  ;; For the exact values of those, see Wikipedia:
  ;;   Mathematical constants by continued fraction representation

  (cfrac-flo->cfr float-e 21)
  => [2 1 2 1 1 4 1 1 6 1 1 8 1 1 10 1 1 12 1 1 11]
  ;;     Fails on the 21st position: should be ^14

  (cfrac-flo->cfr float-pi 21)
  => [3 7 15 1 292 1 1 1 2 1 3 1 14 3 3 23 1 1 7 4 35]
  ;;  Fails on the 14th: should be ^2 1  1 2 2 2 2  1

  (cfrac-flo->cfr (expt float-e float-pi) 10)
  => [23 7 9 3 1 1 591 2 9 2]
  ;; Fails: should be ^9 1 2

  (cfrac-flo->cfr (sqrt 42) 20)
  => [6 2 12 2 12 2 12 2 12 2 12 2 288 1 5 1 1 3 7 2]
  ;;  Fails on the 13th: should be ^12 2 12 2 12 2 12 2 12…

  (cfrac-flo->cfr (sqrt 2) 30)
  => [1 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 1 1 1 3 3 1 3 1 1]
  ;;     Fails on the 22nd position: should be ^2 2 2 2 2 2 2 2 2…

  (let ((float-φ (* .5 (1+ (sqrt 5)))))
    (cfrac-flo->cfr float-φ 50))
  => [ 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1
       1 1 1 1 1 1 1 1 1 1 1 1 1 2 2 1 8 2 2 2 3 2 1 2 3]
  ;; Fails on the 39th position:^1 1 1 1 1 1 1 1 1 1 1 1…
  )


;;;; Wrapping up

;; Local Variables:
;; coding:                        utf-8
;; mode:                          emacs-lisp
;; indent-tabs-mode:              nil
;; sentence-end-double-space:     nil
;; outline-regexp:                ";;;;* "
;; End:

;;; examples.el ends here
