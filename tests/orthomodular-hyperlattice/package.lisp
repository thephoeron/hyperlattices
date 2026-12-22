;;;; tests/orthomodular-hyperlattice/package.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package :cl-user)

(defpackage #:hyperlattices/orthomodular-hyperlattice-test
  (:use #:common-lisp #:cl-falsify #:hyperlattices)
  (:import-from #:hyperlattices/probabilistic-lattice-test
                #:iota #:model-n #:model-leq #:model-join #:model-meet)
  (:import-from #:hyperlattices/ortholattice-test
                #:small-ortholattices #:model-perp #:model-orthogonal-p #:model-orthomodular-p
                #:model-commutes-p #:ortholattice-of #:orthomodular-lattice-of
                #:hexagon #:*hexagon-orthocomplement* #:refused-with-p)
  (:export #:all
           ;; The models, which the tests of quantum hyperlattices use too
           #:orthomodular-models #:model-modular-p #:superposition-join
           ;; The search, which tests/tools/ uses too
           #:automorphisms #:identity-group #:image-of #:orthogonal-orbit-p #:pair-orbits
           #:join-candidates #:members #:visit-hyperjoins))
