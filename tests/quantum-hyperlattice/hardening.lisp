;;;; tests/quantum-hyperlattice/hardening.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/quantum-hyperlattice-test)

(deftest refusals-of-states-on-hyperlattices (:suite hardening :claim "A state or a functional that is no map to numbers of its kind signals HYPERLATTICE-ERROR, a hyperlattice with no orthocomplement or an argument that is no map TYPE-ERROR")
  (let ((h (upset-hyperlattice (horizontal-lattice 2))))
    (expect-signals hyperlattice-error (make-quantum-hyperlattice h (constantly 0.5)))
    (expect-signals hyperlattice-error (make-quantum-hyperlattice h '((1 . 1/2))))
    (expect-signals type-error (make-quantum-hyperlattice h 42))
    (expect-signals type-error (state-p h 42))
    (expect-signals type-error (make-quantum-hyperlattice (upset-hyperlattice (boolean-lattice 2)) (constantly 0)))
    (expect-signals hyperlattice-error
                    (make-decoherence-quantum-hyperlattice h (lambda (x y) (declare (ignore x y)) 0.5)))
    (expect-signals axiom-violation (make-decoherence-quantum-hyperlattice h (constantly 0)))
    (expect-signals type-error (make-decoherence-quantum-hyperlattice h 42))
    (let ((s (make-quantum-hyperlattice h (two-block-state 1 0))))
      (expect-signals not-an-element (probability s 7))
      (expect-signals type-error (decoherence s 1 2))
      (expect-signals type-error (conditional-quasiprobability s 1 2))
      ;; Decided on the lattice of the meet: a quantum hyperlattice is none.
      (expect-signals type-error (representing-density-matrix s *z-and-x*)))
    (expect-signals type-error (probability h 1))))

(deftest refusals-of-conditions (:suite hardening :claim "Conditioning on an element of probability 0 signals HYPERLATTICE-ERROR, and an unchecked functional answers for its own positivity")
  (let ((h (superposition-hyperlattice (born-lattice (horizontal-lattice 2) *z-and-x* (bloch-matrix 0 0 1)))))
    (expect (refused-with-p "has probability 0" (lambda () (conditional-quasiprobability h 1 -1)))))
  (let ((unchecked (make-decoherence-quantum-hyperlattice
                    (upset-hyperlattice (horizontal-lattice 2)) (lambda (x y) (if (eql x y) -1 0)) :check nil)))
    (expect (not (strongly-positive-p unchecked)))))

(deftest refusals-of-mixtures-and-products (:suite hardening :claim "States on two hyperjoins, or of two lattices, have no mixture; a weight outside 0 to 1 signals HYPERLATTICE-ERROR")
  (let* ((s (make-quantum-lattice (horizontal-lattice 2) (two-block-state 1 0)))
         (upset (upset-hyperlattice s))
         (superposition (superposition-hyperlattice s)))
    (expect (refused-with-p "have different joins" (lambda () (mix-states upset superposition 1/2))))
    (expect (refused-with-p "have different joins" (lambda () (mix-states s superposition 1/2))))
    (expect (refused-with-p "not states of one lattice"
                            (lambda () (mix-states upset (upset-hyperlattice (find-state (horizontal-lattice 3))) 1/2))))
    (dolist (weight '(-1 3/2 0.5))
      (expect-signals hyperlattice-error (mix-states upset upset weight))
      (expect-signals hyperlattice-error (direct-product upset superposition :weight weight))
      (expect-signals hyperlattice-error (direct-product s s :weight weight)))))
