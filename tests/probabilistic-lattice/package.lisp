;;;; tests/probabilistic-lattice/package.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package :cl-user)

(defpackage #:hyperlattices/probabilistic-lattice-test
  (:use #:common-lisp #:cl-falsify #:hyperlattices)
  (:export #:all
           ;; The lattice models, which the tests of probabilistic
           ;; hyperlattices use too
           #:iota #:model-n #:model-leq #:model-lt #:model-join #:model-meet
           #:model-zero #:model-unit #:model-modular-p #:model-lattice
           #:lattices-up-to-8 #:make-model
           ;; and the tests of quantum measures
           #:model-distributive-p #:valuation-space #:null-space))
