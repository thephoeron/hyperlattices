;;;; tests/projection-hyperlattice/hardening.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/projection-hyperlattice-test)

(deftest refusals-of-structures-and-vectors
    (:suite hardening
     :claim "Factors that are no positive integers, encodings that are none, and vectors of the wrong length, field or space signal HYPERLATTICE-ERROR")
  (dolist (factors '(0 -1 () (2 0) (2 1/2) (2 . 2)))
    (expect-signals hyperlattice-error (make-projection-hyperlattice factors))
    (expect-signals hyperlattice-error (make-projection-lattice factors)))
  (expect-signals type-error (make-projection-hyperlattice "2"))
  (expect-signals hyperlattice-error (make-projection-hyperlattice 2 :encoding 'no-such-encoding))
  (expect-signals hyperlattice-error (make-projection-hyperlattice 2 :encoding 42))
  (let ((h (make-projection-hyperlattice '(2 2))))
    (dolist (vector '((1 0) (1 0 0 0 0) (1 0 0 0.5) (1 0 0 #C(0.5 1)) (1 0 0 a)))
      (expect-signals hyperlattice-error (projection-onto h (list vector)))
      (expect-signals hyperlattice-error (superpose h '(1) (list vector))))
    (expect-signals hyperlattice-error (product-vector h '((1 0))))
    (expect-signals hyperlattice-error (product-vector h '((1 0) (1 0 0))))
    (expect-signals hyperlattice-error (superpose h '(1 2) '((1 0 0 0))))
    (expect-signals hyperlattice-error (superpose h '(0.5) '((1 0 0 0))))
    (expect-signals hyperlattice-error (projection-onto h (list (qubits 3 '(1 0)))))
    (expect-signals hyperlattice-error (projection-onto h (qubits 3 '(1 0))))
    (expect-signals hyperlattice-error (projection-onto h '(42)))
    (expect (not (basis-equal-p (qubits 2 '(1 0)) (qubits 3 '(1 0)))))
    (expect (equal-elements-p h (bottom h) (projection-onto h '((0 0 0 0)))))))

(deftest refusals-of-elements
    (:suite hardening
     :claim "An operation with something that is no projection of its space signals NOT-AN-ELEMENT, and one that lists all elements TYPE-ERROR")
  (let* ((h (make-projection-hyperlattice '(2 2)))
         (l (meet-lattice h))
         (x (top h))
         (stranger (top (make-projection-hyperlattice 4))))
    (expect (not (element-p h stranger)))
    (expect (not (element-p h '((1 0)))))
    (dolist (operation (list #'leq #'lt #'meet #'meet-set #'join #'join-set #'orthogonal-p
                             #'commutes-p #'equal-elements-p))
      (dolist (structure (list h l))
        (expect-signals not-an-element (funcall operation structure x stranger))
        (expect-signals not-an-element (funcall operation structure stranger x))))
    (dolist (structure (list h l))
      (expect-signals not-an-element (in-join-p structure stranger x x))
      (expect-signals not-an-element (orthocomplement structure 42))
      (expect-signals not-an-element (element-key structure 42))
      (expect-signals type-error (elements structure))
      (expect-signals type-error (cardinality structure))
      (expect-signals type-error (covers structure)))
    (expect-signals not-an-element (associativity-witness h x x x stranger))
    (expect-signals type-error (modular-p h))
    (expect-signals type-error (distributive-p h))))

(deftest refusals-of-indexes-and-streams
    (:suite hardening
     :claim "An index refuses strangers and positions it lacks, and a stream that is no train signals HYPERLATTICE-ERROR")
  (let* ((h (make-projection-hyperlattice 2))
         (index (make-projection-index h)))
    (store-element index (top h))
    (expect-signals not-an-element (store-element index 42))
    (expect-signals not-an-element (stored-position index 0))
    (dolist (position '(1 -1 1/2 a))
      (expect-signals not-an-element (stored-element index position))
      (expect-signals not-an-element (leq index 0 position)))
    ;; Another format, no factor, a factor of dimension 0, a denominator of 0.
    (dolist (octets '((0 2) (0 1 0) (0 1 1 0 1) (0 1 1 2 1 0 0) (0 1 1 3 1 0 1 0 1 0 1 0 1 0 1 0 1 0 1)))
      (expect-signals hyperlattice-error (read-element h (source-of octets))))
    (expect-signals type-error (write-basis (qubits 1 '(1 0)) 42))
    (expect-signals type-error (read-basis 'tensor-train 42))
    (expect-signals type-error (read-basis 'no-such-encoding (source-of '())))
    (expect-signals type-error (encode-basis 'no-such-encoding '(2) '()))))
