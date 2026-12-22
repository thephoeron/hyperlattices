;;;; tests/ortholattice/package.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package :cl-user)

(defpackage #:hyperlattices/ortholattice-test
  (:use #:common-lisp #:cl-falsify #:hyperlattices)
  (:import-from #:hyperlattices/probabilistic-lattice-test
                #:iota #:make-model #:model-n #:model-leq #:model-join #:model-meet
                #:model-zero #:model-unit #:model-distributive-p #:model-lattice
                #:lattices-up-to-8)
  (:export #:all
           ;; The models, which the tests of quantum lattices and
           ;; tests/tools/join-readings.lisp use too
           #:small-ortholattices #:model-perp #:model-orthogonal-p #:model-orthomodular-p
           #:orthogonal-pairs #:ortholattice-of #:orthomodular-lattice-of
           #:narens-conditions #:affine-plane-blocks #:refusal #:refused-with-p
           ;; For the tests of orthomodular hyperlattices
           #:model-commutes-p #:hexagon #:*hexagon-orthocomplement*))
