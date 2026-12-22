;;;; tests/quantum-lattice/package.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package :cl-user)

(defpackage #:hyperlattices/quantum-lattice-test
  (:use #:common-lisp #:cl-falsify #:hyperlattices)
  (:import-from #:hyperlattices/probabilistic-lattice-test
                #:iota #:model-n #:model-join #:null-space)
  (:import-from #:hyperlattices/ortholattice-test
                #:small-ortholattices #:model-orthomodular-p #:orthogonal-pairs
                #:orthomodular-lattice-of #:affine-plane-blocks #:refusal #:refused-with-p)
  (:export #:all
           ;; The matrices, which tests/tools/join-readings.lisp uses too
           #:matrix #:times #:matrix-trace #:projector-on #:bloch-matrix #:axis-projectors
           #:basis-projectors
           ;; For the tests of quantum hyperlattices
           #:*z-and-x* #:*bases-that-share-a-vector* #:two-block-state #:wrong-pairs))
