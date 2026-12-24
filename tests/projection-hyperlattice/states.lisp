;;;; tests/projection-hyperlattice/states.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/projection-hyperlattice-test)

;;; States and Kirkwood-Dirac values, against density matrices and projectors
;;; multiplied out in full.

(defun scaled (matrix factor)
  "MATRIX times FACTOR."
  (let ((result (make-array (array-dimensions matrix))))
    (dotimes (k (array-total-size matrix) result)
      (setf (row-major-aref result k) (* factor (row-major-aref matrix k))))))

(defun mixture-matrix (mixture)
  "The density matrix of MIXTURE, conses of a weight and a list."
  (sum-of (loop for (weight . vector) in mixture
                collect (scaled (projector-on vector) weight))))

(defun drawn-mixture (prng width)
  "One to three drawn vectors with weights that add up to 1, one of them 0 at
times and two of them equal at times."
  (let* ((count (1+ (prng-below prng 3)))
         (vectors (loop repeat count
                        collect (loop for v = (drawn-vector prng width 2)
                                      unless (every #'zerop v) return v)))
         (weights (loop repeat count collect (prng-below prng 4))))
    (when (and (< 1 count) (zerop (prng-below prng 4)))
      (setf (second vectors) (first vectors)))
    (when (every #'zerop weights)
      (setf weights (cons 1 (rest weights))))
    (mapcar (lambda (w v) (cons (/ w (reduce #'+ weights)) v)) weights vectors)))

(deftest a-qubit-in-a-state
    (:suite known-answers
     :claim "The pure state 3/5 |0> + 4i/5 |1> has the Born probabilities 9/25, 16/25, 1/2, and the Kirkwood-Dirac values worked by hand")
  (let* ((h (make-projection-hyperlattice 2))
         (q (make-projection-quantum-hyperlattice h '((1 3 #C(0 4)))))
         (zero (projection-onto h '((1 0))))
         (one (projection-onto h '((0 1))))
         (plus (projection-onto h '((1 1)))))
    (expect-equal '(9/25 16/25 1/2) (mapcar (lambda (x) (probability q x)) (list zero one plus)))
    (expect-equal '(0 1) (list (probability q (bottom q)) (probability q (top q))))
    ;; <+|0><0|psi><psi|+> = (1/2) (3/5) conj(3/5 + 4i/5)
    (expect-equal #C(9/50 -12/50) (decoherence q zero plus))
    (expect-equal #C(9/50 12/50) (decoherence q plus zero))
    (expect-equal #C(9/25 -12/25) (conditional-quasiprobability q zero plus))
    (expect-equal 1 (+ (conditional-quasiprobability q zero plus) (conditional-quasiprobability q one plus)))
    (expect (matrix-equal-p (matrix '((9/25 #C(0 -12/25)) (#C(0 12/25) 16/25))) (density-matrix q)))
    (expect-equal 1 (purity q))
    (expect-equal 1 (projection-rank (state-support q)))
    (expect-equal 1 (probability q (state-support q)))
    (expect (strongly-positive-p q))
    (expect (equal-states-p (conditional-state q zero)
                            (make-projection-quantum-hyperlattice h '((1 1 0)))))
    (expect (search "on 2 with a state of rank 1" (princ-to-string q)))))

(deftest mixtures-have-one-density-matrix
    (:suite known-answers
     :claim "Half |0> and half |1>, half |+> and half |->, and the matrix 1/2 are one state, of purity 1/2, which is no pure one")
  (let* ((h (make-projection-hyperlattice 2))
         (a (make-projection-quantum-hyperlattice h '((1/2 1 0) (1/2 0 1))))
         (b (make-projection-quantum-hyperlattice h '((1/2 1 1) (1/2 3 -3))))
         (c (make-projection-quantum-hyperlattice h (matrix '((1/2 0) (0 1/2)))))
         (d (make-projection-quantum-hyperlattice h '((1 1 0)))))
    (expect (equal-states-p a b))
    (expect (equal-states-p a c))
    (expect (not (equal-states-p a d)))
    (expect-equal 1/2 (purity a))
    (expect (equal-states-p a (mix-states d (make-projection-quantum-hyperlattice h '((1 0 1))) 1/2)))
    (expect (equal-states-p d (mix-states d a 1)))
    (expect (equal-states-p a (mix-states d a 0)))))

(deftest states-of-sixty-four-qubits
    (:suite known-answers
     :claim "The GHZ state of 64 qubits gives |0...0> probability 1/2 and Kirkwood-Dirac values with product events, exactly")
  (let* ((h (make-projection-hyperlattice (make-list 64 :initial-element 2)))
         (zeros (qubits 64 '(1 0)))
         (q (make-projection-quantum-hyperlattice h (superpose h '(1 1) (list zeros (qubits 64 '(0 1))))))
         (x (projection-onto h (list zeros)))
         (y (projection-onto h (list (qubits 64 '(1 1))))))
    (expect-equal 1/2 (probability q x))
    (expect-equal 1/2 (probability q (orthocomplement h x)))
    (expect-equal (expt 2 -63) (probability q y))
    (expect-equal (expt 2 -64) (decoherence q x y))
    (expect-equal 1/2 (conditional-quasiprobability q x y))
    (expect (equal-states-p (conditional-state q x) (make-projection-quantum-hyperlattice h zeros)))))

(deftest check-3-against-the-lattice-of-a-qubit
    (:suite roadmap-checks :trials 60 :evidence (:max-failure-rate 1/20)
     :claim "For a drawn density matrix, s, D and the conditional form on the six projections of a qubit along z and x are those of BORN-LATTICE of 1.4.0, on the hyperlattice and on the lattice")
  (with-factors ((seed (integers 0 1000000)))
    (let* ((density (mixture-matrix (drawn-mixture (make-prng seed) 2)))
           (rays '((1 1 0) (-1 0 1) (2 1 1) (-2 1 -1)))
           (finite (born-lattice (horizontal-lattice 2)
                                 (loop for (a . v) in rays collect (cons a (projector-on v)))
                                 density))
           (h (make-projection-quantum-hyperlattice (make-projection-hyperlattice 2) density))
           (pairs (list* (cons :bottom (bottom h)) (cons :top (top h))
                         (loop for (a . v) in rays collect (cons a (projection-onto h (list v)))))))
      (dolist (q (list h (meet-lattice h)))
        (loop for (a . x) in pairs
              do (expect-equal (probability finite a) (probability q x))
                 (loop for (b . y) in pairs
                       do (expect-equal (decoherence finite a b) (decoherence q x y))
                          (unless (zerop (probability finite b))
                            (expect-equal (conditional-quasiprobability finite a b)
                                          (conditional-quasiprobability q x y)))))))))

(deftest check-3-kirkwood-dirac-values
    (:suite roadmap-checks :trials 300 :evidence (:max-failure-rate 1/50)
     :claim "For drawn states and events, s(p) = tr(p R) and D(p, q) = tr(p R q), and D satisfies the axioms of 1.4.0: Hermitian, 1 at (1, 1), 0 and additive on orthogonal pairs, and strongly positive")
  (with-factors ((encoding (encodings))
                 (system (systems 3)) (seed (integers 0 1000000)))
    (destructuring-bind (factors width spaces) system
      (let* ((h (make-projection-hyperlattice factors :encoding encoding))
             (mixture (drawn-mixture (make-prng seed) width))
             (density (mixture-matrix mixture))
             (q (make-projection-quantum-hyperlattice h mixture))
             (elements (mapcar (lambda (space) (projection-onto h space)) spaces))
             (projectors (mapcar (lambda (space) (space-projector (row-echelon space width) width)) spaces)))
        (expect (matrix-equal-p density (density-matrix q)))
        (expect (equal-states-p q (make-projection-quantum-hyperlattice h density)))
        (expect-equal (matrix-trace (times density density)) (purity q))
        (expect-equal 1 (decoherence q (top h) (top h)))
        (loop for x in elements
              for p in projectors
              do (expect-equal (matrix-trace (times p density)) (probability q x))
                 (loop for y in elements
                       for r in projectors
                       for value = (decoherence q x y)
                       do (expect-equal (matrix-trace (times p density r)) value)
                          (expect-equal (conjugate value) (decoherence q y x))
                          ;; y meet x' is orthogonal to x
                          (let ((z (meet h y (orthocomplement h x))))
                            (expect-equal 0 (decoherence q x z))
                            (dolist (w elements)
                              (expect-equal (+ (decoherence q x w) (decoherence q z w))
                                            (decoherence q (join (meet-lattice h) x z) w))))))
        ;; The matrix [D(x, y)] of a decoherence functional has no negative minor.
        (let ((gram (matrix (loop for x in elements
                                  collect (loop for y in elements collect (decoherence q x y))))))
          (expect (null (hyperlattices/internals:%positive-semidefinite-witness gram))))))))

(deftest check-3-superpositions
    (:suite roadmap-checks :trials 300 :evidence (:max-failure-rate 1/50)
     :claim "For orthogonal events x and y and any drawn z in their superposition join, s(z) = D(z, x) + D(z, y), as in 1.5.0")
  (with-factors ((encoding (encodings))
                 (system (systems 2)) (seed (integers 0 1000000)))
    (destructuring-bind (factors width (a b)) system
      (let* ((prng (make-prng seed))
             (h (make-projection-hyperlattice factors :encoding encoding))
             (q (make-projection-quantum-hyperlattice h (drawn-mixture prng width)))
             (x (projection-onto h a))
             (y (meet h (projection-onto h b) (orthocomplement h x)))
             (z (projection-onto h (drawn-in-join prng (range-of x) (range-of y) width))))
        (expect (in-join-p h z x y))
        (expect-equal (probability q z) (+ (decoherence q z x) (decoherence q z y)))))))

(deftest check-3-after-an-event
    (:suite roadmap-checks :trials 300 :evidence (:max-failure-rate 1/50)
     :claim "The state after a drawn event x is x R x / tr(x R), refused at probability 0; a mixture is that of the matrices; and both forget how the state was made")
  (with-factors ((encoding (encodings))
                 (system (systems 1)) (seed (integers 0 1000000)) (weight (integers 0 4)))
    (destructuring-bind (factors width (space)) system
      (let* ((prng (make-prng seed))
             (l (make-projection-lattice factors :encoding encoding))
             (first (drawn-mixture prng width))
             (second (drawn-mixture prng width))
             (q (make-projection-quantum-hyperlattice l first))
             (r (make-projection-quantum-hyperlattice l second))
             (density (mixture-matrix first))
             (x (projection-onto l space))
             (p (space-projector (row-echelon space width) width))
             (value (matrix-trace (times p density)))
             (mixed (mix-states q r (/ weight 4))))
        (expect-equal 'projection-quantum-lattice (class-name (class-of mixed)))
        (expect (matrix-equal-p (sum-of (list (scaled density (/ weight 4))
                                              (scaled (mixture-matrix second) (- 1 (/ weight 4)))))
                                (density-matrix mixed)))
        (if (zerop value)
            (expect-signals hyperlattice-error (conditional-state q x))
            (let ((after (conditional-state q x)))
              (expect (matrix-equal-p (scaled (times p density p) (/ value)) (density-matrix after)))
              (expect-equal 1 (probability after x))
              (expect (leq l (state-support after) x))
              (expect (equal-states-p after (conditional-state after x)))))
        (expect (equal-states-p q (superposition-to-lattice q)))))))

(defun superposition-to-lattice (q)
  "The quantum lattice Q, taken to its hyperlattice and back."
  (let ((h (superposition-hyperlattice q)))
    (expect-equal 'projection-quantum-hyperlattice (class-name (class-of h)))
    (meet-lattice h)))

(deftest refusals-of-states-on-projections
    (:suite hardening
     :claim "A matrix that is no density matrix, a mixture whose weights are not, a zero vector, and an event of probability 0 as a condition signal HYPERLATTICE-ERROR")
  (let* ((h (make-projection-hyperlattice 2))
         (q (make-projection-quantum-hyperlattice h '((1 1 0))))
         (one (projection-onto h '((0 1)))))
    (dolist (rows '(((1 0) (0 1)) ((1/2 1) (0 1/2)) ((3/2 0) (0 -1/2)) ((1/2 1) (1 1/2))
                    ((0.5 0) (0 0.5)) ((1)) ((1 0 0) (0 0 0) (0 0 0))))
      (expect-signals hyperlattice-error (make-projection-quantum-hyperlattice h (matrix rows))))
    (dolist (state (list '() '((1/2 1 0)) '((2 1 0) (-1 0 1)) '((1.0 1 0)) '((1 0 0)) '((1 1)) '(1)
                         '((1 1 0) . 2) "ab" 42 (qubits 2 '(1 0))
                         (append-bases (qubits 1 '(1 0)) (qubits 1 '(0 1)))
                         (list (cons 1 (append-bases (qubits 1 '(1 0)) (qubits 1 '(0 1)))))))
      (expect-signals hyperlattice-error (make-projection-quantum-hyperlattice h state)))
    (expect-signals hyperlattice-error (conditional-state q one))
    (expect-signals hyperlattice-error (conditional-quasiprobability q one one))
    (expect-signals not-an-element (probability q 42))
    (expect-signals not-an-element (decoherence q one 42))
    (dolist (weight '(-1 2 0.5))
      (expect-signals hyperlattice-error (mix-states q q weight)))
    (expect-signals hyperlattice-error (mix-states q (meet-lattice q) 1/2))
    (expect-signals hyperlattice-error
                    (mix-states q (make-projection-quantum-hyperlattice (make-projection-hyperlattice '(1 2)) '((1 1 0)))
                                1/2))
    (expect-signals type-error (probability h one))
    (expect-signals type-error (density-matrix h))
    (expect-signals type-error (probabilities q))))
