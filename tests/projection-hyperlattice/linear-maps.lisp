;;;; tests/projection-hyperlattice/linear-maps.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/projection-hyperlattice-test)

;;; Linear maps, against whole matrices multiplied out on lists.

(defsuite linear-map-checks :parent all
  :documentation "The checks of ROADMAP.md, milestone 2.1.0.")

(defun unit-matrix (d)
  "The D by D identity."
  (matrix (loop for i below d collect (loop for j below d collect (if (= i j) 1 0)))))

(defun adjoint-of (m)
  "The conjugate transpose of the matrix M."
  (matrix (loop for j below (array-dimension m 1)
                collect (loop for i below (array-dimension m 0) collect (conjugate (aref m i j))))))

(defun whole-matrix (factors terms)
  "The matrix of the map with TERMS on the whole space of FACTORS."
  (let ((width (reduce #'* factors)))
    (sum-of (cons (make-array (list width width) :initial-element 0)
                  (loop for term in terms
                        collect (reduce #'kronecker
                                        (loop for d in factors
                                              for k from 0
                                              collect (or (cdr (assoc k term)) (unit-matrix d)))))))))

(defun matrix-image (m vector)
  "The matrix M times the list VECTOR."
  (loop for i below (array-dimension m 0)
        collect (loop for x in vector
                      for j from 0
                      sum (* (aref m i j) x))))

(defun whole-unitary-factor (m)
  "The c > 0 with M* M = c 1 for the matrix M, or NIL."
  (let* ((product (times (adjoint-of m) m))
         (c (aref product 0 0)))
    (and (plusp c)
         (matrix-equal-p product (scaled (unit-matrix (array-dimension m 0)) c))
         c)))

(defun drawn-matrix (prng d)
  "A D by D matrix of small drawn numbers."
  (matrix (loop repeat d collect (drawn-vector prng d 1))))

(defun drawn-unitary (prng d)
  "A D by D matrix with one phase in each row and column, or for D = 2 at times the
Hadamard matrix or one with U* U = 3, which has no unitary multiple with such entries."
  (if (and (= d 2) (zerop (prng-below prng 2)))
      (matrix (if (zerop (prng-below prng 2)) '((1 1) (1 -1)) '((#C(1 1) 1) (-1 #C(1 -1)))))
      (let ((left (loop for j below d collect j))
            (rows '()))
        (loop while left
              do (let ((column (nth (prng-below prng (length left)) left))
                       (phase (nth (prng-below prng 4) '(1 -1 #C(0 1) #C(3/5 4/5)))))
                   (setf left (remove column left))
                   (push (loop for j below d collect (if (= j column) phase 0)) rows)))
        (matrix rows))))

(defun drawn-terms (prng factors)
  "Up to three terms with drawn matrices on some of FACTORS."
  (loop repeat (prng-below prng 4)
        collect (loop for d in factors
                      for k from 0
                      when (zerop (prng-below prng 2)) collect (cons k (drawn-matrix prng d)))))

(defun drawn-gate-terms (prng factors)
  "The terms of a map that is a multiple of a unitary one: one matrix for each of some
factors, or a permutation with phases on one factor for one value of another."
  (let* ((count (length factors))
         (control (prng-below prng count))
         (target (prng-below prng count))
         (d (nth control factors))
         (e (nth target factors)))
    (if (or (= control target) (zerop (prng-below prng 3)))
        (list (loop for d in factors
                    for k from 0
                    unless (zerop (prng-below prng 3)) collect (cons k (drawn-unitary prng d))))
        (let ((value (prng-below prng d))
              (shift (matrix (loop for i below e
                                   collect (loop for j below e
                                                 collect (- (if (= i (mod (1+ j) e)) #C(0 1) 0)
                                                            (if (= i j) 1 0)))))))
          ;; 1 + P (U - 1) is U for the value of P, and 1 for the others.
          (list '()
                (list (cons target shift)
                      (cons control (matrix (loop for i below d
                                                  collect (loop for j below d
                                                                collect (if (= i j value) 1 0)))))))))))

(defun controlled-x (controls target)
  "The terms of X on the qubit TARGET when each of the qubits CONTROLS is 1."
  (list '()
        (cons (cons target (matrix '((-1 1) (1 -1))))
              (loop for k in controls collect (cons k (matrix '((0 0) (0 1))))))))

(deftest gates-of-one-and-two-qubits
    (:suite known-answers
     :claim "Hadamard without its root takes |0> to |+> and has U* U = 2, a matrix with U* U = 3 has no unitary multiple here, and CNOT makes a Bell state of |+0>")
  (let* ((qubit (make-projection-hyperlattice 2))
         (pair (make-projection-hyperlattice '(2 2)))
         (hadamard (make-linear-map 2 (list (list (cons 0 (matrix '((1 1) (1 -1))))))))
         (three (make-linear-map '(2) (list (list (cons 0 (matrix '((#C(1 1) 1) (-1 #C(1 -1)))))))))
         (cnot (make-linear-map '(2 2) (controlled-x '(0) 1)))
         (zero (projection-onto qubit '((1 0))))
         (plus-zero (projection-onto pair '((1 0 1 0))))
         (bell (projection-onto pair '((1 0 0 1)))))
    (expect-equal '(2) (factor-dimensions hadamard))
    (expect-equal '(2 3 1) (mapcar #'unitary-factor (list hadamard three cnot)))
    (expect (equal-elements-p qubit (projection-onto qubit '((1 1))) (transform hadamard zero)))
    (expect (equal-elements-p qubit zero (transform hadamard (transform hadamard zero))))
    (expect-equal '((1 1) (1 -1))
                  (decode-basis (transform-basis hadamard (encode-basis 'tensor-train '(2) '((1 0) (0 1))))))
    (expect (equal-elements-p pair bell (transform cnot plus-zero)))
    (expect-equal '(2) (schmidt-ranks (transform cnot plus-zero)))
    (multiple-value-bind (state weight)
        (transform hadamard (make-projection-quantum-hyperlattice qubit '((1 1 0))))
      (expect-equal 2 weight)
      (expect-equal 1/2 (probability state zero))
      (expect (equal-states-p state (make-projection-quantum-hyperlattice qubit '((1 1 1))))))
    (expect (search "on 2^2, 2 terms" (princ-to-string cnot)))
    (expect (search "on 2, 1 term>" (princ-to-string hadamard)))))

(deftest the-least-maps
    (:suite known-answers
     :claim "The empty term is the identity, two of them are 2, no terms are the map to 0, and a shift of three values is a unitary map with no control")
  (let* ((space (make-projection-hyperlattice '(3 2)))
         (x (projection-onto space '((1 2 0 #C(0 1) 0 3))))
         (one (make-linear-map '(3 2) '(())))
         (two (make-linear-map '(3 2) '(() ())))
         (none (make-linear-map '(3 2) '()))
         (shift (make-linear-map '(3 2) (list (list (cons 0 (matrix '((0 0 1) (1 0 0) (0 1 0)))))))))
    (expect-equal '(1 4 nil 1) (mapcar #'unitary-factor (list one two none shift)))
    (expect-equal '(()) (linear-map-terms one))
    (expect (equal-elements-p space x (transform one x)))
    (expect (equal-elements-p space x (transform two x)))
    (expect-equal '((2 4 0 #C(0 2) 0 6))
                  (decode-basis (transform-basis two (encode-basis 'tensor-train '(3 2) '((1 2 0 #C(0 1) 0 3))))))
    (expect-equal '((0 0 0 0 0 0))
                  (decode-basis (transform-basis none (encode-basis 'tensor-train '(3 2) '((1 2 0 #C(0 1) 0 3))))))
    (expect-equal 0 (basis-size (transform-basis one (encode-basis 'tensor-train '(3 2) '()))))
    (expect (equal-elements-p space (projection-onto space '((0 3 1 2 0 #C(0 1)))) (transform shift x)))
    (expect (not (equal-elements-p space x (transform shift x))))
    (expect (equal-elements-p space x (transform shift (transform shift (transform shift x)))))))

(deftest gates-on-sixty-four-qubits
    (:suite known-answers
     :claim "Hadamard and 63 CNOT make the GHZ state of 64 qubits exactly, with no cut above 2, and X with 63 controls is found to be unitary without its matrix")
  (let* ((factors (make-list 64 :initial-element 2))
         (h (make-projection-hyperlattice factors))
         (state (make-projection-quantum-hyperlattice h (qubits 64 '(1 0))))
         (weights '()))
    (flet ((move (terms)
             (multiple-value-bind (moved weight) (transform (make-linear-map factors terms) state)
               (push weight weights)
               (setf state moved))))
      (move (list (list (cons 0 (matrix '((1 1) (1 -1)))))))
      (dotimes (k 63)
        (move (controlled-x (list k) (1+ k)))))
    (expect-equal (append (make-list 63 :initial-element 1) '(2)) weights)
    (expect-equal (make-list 63 :initial-element 2) (schmidt-ranks state))
    (expect (equal-states-p state (make-projection-quantum-hyperlattice
                                   h (superpose h '(1 1) (list (qubits 64 '(1 0)) (qubits 64 '(0 1)))))))
    (expect-equal 1 (unitary-factor
                     (make-linear-map factors (controlled-x (loop for k below 63 collect k) 63))))))

(deftest check-images-of-vectors
    (:suite linear-map-checks :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "TRANSFORM-BASIS on a drawn map and drawn vectors gives the whole matrix times each vector, in their order and with no factor lost")
  (with-factors ((system (systems 1)) (seed (integers 0 1000000)))
    (destructuring-bind (factors width (vectors)) system
      (let* ((terms (drawn-terms (make-prng seed) factors))
             (whole (whole-matrix factors terms))
             (map (make-linear-map factors terms))
             (basis (encode-basis 'tensor-train factors vectors)))
        (dolist (basis (list basis (canonical-form basis)))
          (expect-equal (mapcar (lambda (v) (matrix-image whole v)) (decode-basis basis))
                        (decode-basis (transform-basis map basis))))
        (expect-equal width (reduce #'* (factor-dimensions map)))))))

(deftest check-unitary-factors
    (:suite linear-map-checks :trials 200 :evidence (:max-failure-rate 1/50)
     :claim "UNITARY-FACTOR of a drawn map is the c > 0 with M* M = c for its whole matrix M, or NIL, at every call")
  (with-factors ((system (systems 0)) (seed (integers 0 1000000)) (kind (integers 0 1)))
    (let* ((factors (first system))
           (prng (make-prng seed))
           (terms (if (zerop kind) (drawn-terms prng factors) (drawn-gate-terms prng factors)))
           (map (make-linear-map factors terms))
           (c (whole-unitary-factor (whole-matrix factors terms))))
      (when (= kind 1)
        (expect c))
      (expect-equal c (unitary-factor map))
      (expect-equal c (unitary-factor map)))))

(deftest check-events-under-a-unitary-map
    (:suite linear-map-checks :trials 120 :evidence (:max-failure-rate 1/40)
     :claim "A drawn multiple U of a unitary map takes an event to the projection onto the image of its range, and keeps order, meet, span, orthocomplement and the superposition join, with s and D of the moved state at moved events the old values")
  (with-factors ((system (systems 2)) (seed (integers 0 1000000)))
    (destructuring-bind (factors width (a b)) system
      (let* ((prng (make-prng seed))
             (terms (drawn-gate-terms prng factors))
             (whole (whole-matrix factors terms))
             (u (make-linear-map factors terms))
             (h (make-projection-hyperlattice factors))
             (l (meet-lattice h))
             (q (make-projection-quantum-hyperlattice h (drawn-mixture prng width)))
             (x (projection-onto h a))
             (y (projection-onto h b))
             (z (projection-onto h (if (zerop (prng-below prng 2))
                                       (drawn-in-join prng (range-of x) (range-of y) width)
                                       (list (drawn-vector prng width 1)))))
             (moved (transform u q)))
        (flet ((image (e) (transform u e)))
          (expect-equal (row-echelon (mapcar (lambda (v) (matrix-image whole v)) (range-of x)) width)
                        (range-of (image x)))
          (expect-equal (leq h x y) (leq h (image x) (image y)))
          (expect (equal-elements-p h (image (meet h x y)) (meet h (image x) (image y))))
          (expect (equal-elements-p h (image (join l x y)) (join l (image x) (image y))))
          (expect (equal-elements-p h (image (orthocomplement h x)) (orthocomplement h (image x))))
          (expect-equal (in-join-p h z x y) (in-join-p h (image z) (image x) (image y)))
          (expect-equal (probability q x) (probability moved (image x)))
          (expect-equal (decoherence q x y) (decoherence moved (image x) (image y))))))))

(deftest check-states-under-a-map
    (:suite linear-map-checks :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A drawn map K takes a drawn state R to K R K* / tr(K R K*), with that trace as the second value and the kind of join kept, or refuses when the trace is 0")
  (with-factors ((system (systems 0)) (seed (integers 0 1000000)))
    (destructuring-bind (factors width spaces) system
      (declare (ignore spaces))
      (let* ((prng (make-prng seed))
             (terms (drawn-terms prng factors))
             (whole (whole-matrix factors terms))
             (k (make-linear-map factors terms))
             (mixture (drawn-mixture prng width))
             (image (times whole (mixture-matrix mixture) (adjoint-of whole)))
             (trace (matrix-trace image)))
        (dolist (structure (list (make-projection-hyperlattice factors) (make-projection-lattice factors)))
          (let ((q (make-projection-quantum-hyperlattice structure mixture)))
            (if (zerop trace)
                (expect-signals hyperlattice-error (transform k q))
                (multiple-value-bind (moved weight) (transform k q)
                  (expect-equal trace weight)
                  (expect (eq (class-of q) (class-of moved)))
                  (expect (matrix-equal-p (scaled image (/ trace)) (density-matrix moved)))
                  (expect (matrix-equal-p (mixture-matrix mixture) (density-matrix q)))))))))))

(deftest check-a-projection-as-a-map
    (:suite linear-map-checks :trials 120 :evidence (:max-failure-rate 1/40)
     :claim "The state after the map |v><v| on one factor is the CONDITIONAL-STATE of that event of the factor, and its weight the probability of the event")
  (with-factors ((system (systems 0)) (seed (integers 0 1000000)))
    (destructuring-bind (factors width spaces) system
      (declare (ignore spaces))
      (let* ((prng (make-prng seed))
             (k (prng-below prng (length factors)))
             (d (nth k factors))
             (v (loop for v = (drawn-vector prng d 1) unless (every #'zerop v) return v))
             (q (make-projection-quantum-hyperlattice (make-projection-hyperlattice factors)
                                                      (drawn-mixture prng width)))
             (map (make-linear-map factors (list (list (cons k (projector-on v))))))
             (event (reduce #'tensor-product
                            (loop for e in factors
                                  for j from 0
                                  for part = (make-projection-hyperlattice e)
                                  collect (if (= j k) (projection-onto part (list v)) (top part)))))
             (probability (probability q event)))
        (if (zerop probability)
            (expect-signals hyperlattice-error (transform map q))
            (multiple-value-bind (after weight) (transform map q)
              (expect-equal probability weight)
              (expect (equal-states-p (conditional-state q event) after))))))))

(deftest a-homomorphism-need-not-be-a-gate
    (:suite linear-map-checks
     :claim "The map [[1, 1], [0, 1]] keeps meet, span and superposition join of all pairs of ten events of a qubit, but not the orthocomplement, and TRANSFORM refuses it")
  (let* ((h (make-projection-hyperlattice 2))
         (l (meet-lattice h))
         (shear (matrix '((1 1) (0 1))))
         (map (make-linear-map 2 (list (list (cons 0 shear)))))
         (events (list* (bottom h) (top h)
                        (mapcar (lambda (v) (projection-onto h (list v)))
                                '((1 0) (0 1) (1 1) (1 -1) (1 #C(0 1)) (1 #C(0 -1)) (2 1) (1 -2))))))
    (flet ((image (x) (projection-onto h (mapcar (lambda (v) (matrix-image shear v)) (projection-basis x)))))
      (dolist (x events)
        (dolist (y events)
          (expect (equal-elements-p h (image (meet h x y)) (meet h (image x) (image y))))
          (expect (equal-elements-p h (image (join l x y)) (join l (image x) (image y))))
          (dolist (z events)
            (expect-equal (in-join-p h z x y) (in-join-p h (image z) (image x) (image y))))))
      (expect (notevery (lambda (x) (equal-elements-p h (image (orthocomplement h x))
                                                      (orthocomplement h (image x))))
                        events)))
    (expect-equal nil (unitary-factor map))
    (expect-signals hyperlattice-error (transform map (third events)))
    (expect-equal 1 (nth-value 1 (transform map (make-projection-quantum-hyperlattice h '((1 1 0))))))))

(deftest bounds-of-projections-are-found
    (:suite known-answers
     :claim "BOTTOM and TOP of every projection type return T as their second value, so COMPLEMENTS finds the bounds and signals NOT-ENUMERABLE")
  (let ((h (make-projection-hyperlattice '(2 3))))
    (dolist (s (list h (meet-lattice h)
                     (make-projection-quantum-hyperlattice h '((1 1 0 0 0 0 0)))
                     (meet-lattice (make-projection-quantum-hyperlattice h '((1 1 0 0 0 0 0))))))
      (expect-equal '(0 6) (list (projection-rank (bottom s)) (projection-rank (top s))))
      (expect-equal '(t t) (list (nth-value 1 (bottom s)) (nth-value 1 (top s))))
      (expect (bounded-p s))
      (expect-signals not-enumerable (complements s (top s)))
      (expect-signals not-enumerable (complemented-p s)))))

(deftest refusals-of-linear-maps
    (:suite hardening
     :claim "Factors, terms, positions and matrices that are none, two matrices for one factor and objects of another space signal HYPERLATTICE-ERROR, and a later change to a matrix does not reach a map")
  (let* ((x (matrix '((0 1) (1 0))))
         (map (make-linear-map '(2 2) (list (list (cons 0 x)))))
         (one (make-linear-map 2 '(())))
         (h (make-projection-hyperlattice 2)))
    (dolist (factors '(0 () (2 0) (2 . 2) (1/2)))
      (expect-signals hyperlattice-error (make-linear-map factors '())))
    (expect-signals type-error (make-linear-map "2" '()))
    (dolist (terms (list 42 '(42) '((42)) '(() . 1) (list (cons (cons 0 x) 1)) (list (list (cons 2 x)))
                         (list (list (cons -1 x))) (list (list (cons 1/2 x))) (list (list (cons 0 '((0 1) (1 0)))))
                         (list (list (cons 0 (matrix '((1 0 0) (0 1 0) (0 0 1))))))
                         (list (list (cons 0 (make-array '(1 2) :initial-element 0)))) (list (list (cons 0 (vector 1 0))))
                         (list (list (cons 0 (matrix '((1.0 0) (0 1)))))) (list (list (cons 0 (matrix '((1 a) (0 1))))))
                         (list (list (cons 0 x) (cons 0 x)))))
      (expect-signals hyperlattice-error (make-linear-map '(2 2) terms)))
    (setf (aref x 0 1) 0)
    (expect-equal 1 (unitary-factor map))
    (expect-signals hyperlattice-error (transform-basis map (qubits 3 '(1 0))))
    (expect-signals hyperlattice-error (transform map (top h)))
    (expect-signals hyperlattice-error (transform map (make-projection-quantum-hyperlattice h '((1 1 0)))))
    (expect-signals type-error (transform one h))
    (expect-signals type-error (transform one (meet-lattice h)))
    (expect-signals type-error (transform one '(1 0)))
    (expect-signals type-error (transform x (top h)))
    (expect-signals type-error (transform-basis one '((1 0))))
    (expect-signals type-error (unitary-factor x))
    (expect-signals type-error (linear-map-terms x))))
