;;;; tests/projection-hyperlattice/linear-maps.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/projection-hyperlattice-test)

;;; Linear maps, against whole matrices multiplied out on lists.

(defsuite linear-map-checks :parent all
  :documentation "The checks of ROADMAP.md, milestones 2.1.0 and 2.2.0.")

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
    (:suite linear-map-checks :trials 300 :evidence (:max-failure-rate 1/50)
     :claim "TRANSFORM-BASIS on a drawn map and drawn vectors gives the whole matrix times each vector, in their order and with no factor lost")
  (with-factors ((encoding (encodings))
                 (system (systems 1)) (seed (integers 0 1000000)))
    (destructuring-bind (factors width (vectors)) system
      (let* ((terms (drawn-terms (make-prng seed) factors))
             (whole (whole-matrix factors terms))
             (map (make-linear-map factors terms))
             (basis (encode-basis encoding factors vectors)))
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
    (:suite linear-map-checks :trials 240 :evidence (:max-failure-rate 1/40)
     :claim "A drawn multiple U of a unitary map takes an event to the projection onto the image of its range, and keeps order, meet, span, orthocomplement and the superposition join, with s and D of the moved state at moved events the old values")
  (with-factors ((encoding (encodings))
                 (system (systems 2)) (seed (integers 0 1000000)))
    (destructuring-bind (factors width (a b)) system
      (let* ((prng (make-prng seed))
             (terms (drawn-gate-terms prng factors))
             (whole (whole-matrix factors terms))
             (u (make-linear-map factors terms))
             (h (make-projection-hyperlattice factors :encoding encoding))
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
    (:suite linear-map-checks :trials 300 :evidence (:max-failure-rate 1/50)
     :claim "A drawn map K takes a drawn state R to K R K* / tr(K R K*), with that trace as the second value and the kind of join kept, or refuses when the trace is 0")
  (with-factors ((encoding (encodings))
                 (system (systems 0)) (seed (integers 0 1000000)))
    (destructuring-bind (factors width spaces) system
      (declare (ignore spaces))
      (let* ((prng (make-prng seed))
             (terms (drawn-terms prng factors))
             (whole (whole-matrix factors terms))
             (k (make-linear-map factors terms))
             (mixture (drawn-mixture prng width))
             (image (times whole (mixture-matrix mixture) (adjoint-of whole)))
             (trace (matrix-trace image)))
        (dolist (structure (list (make-projection-hyperlattice factors :encoding encoding) (make-projection-lattice factors :encoding encoding)))
          (let ((q (make-projection-quantum-hyperlattice structure mixture)))
            (if (zerop trace)
                (expect-signals hyperlattice-error (transform k q))
                (multiple-value-bind (moved weight) (transform k q)
                  (expect-equal trace weight)
                  (expect (eq (class-of q) (class-of moved)))
                  (expect (matrix-equal-p (scaled image (/ trace)) (density-matrix moved)))
                  (expect (matrix-equal-p (mixture-matrix mixture) (density-matrix q)))))))))))

(deftest check-a-projection-as-a-map
    (:suite linear-map-checks :trials 240 :evidence (:max-failure-rate 1/40)
     :claim "The state after the map |v><v| on one factor is the CONDITIONAL-STATE of that event of the factor, and its weight the probability of the event")
  (with-factors ((encoding (encodings))
                 (system (systems 0)) (seed (integers 0 1000000)))
    (destructuring-bind (factors width spaces) system
      (declare (ignore spaces))
      (let* ((prng (make-prng seed))
             (k (prng-below prng (length factors)))
             (d (nth k factors))
             (v (loop for v = (drawn-vector prng d 1) unless (every #'zerop v) return v))
             (q (make-projection-quantum-hyperlattice (make-projection-hyperlattice factors :encoding encoding)
                                                      (drawn-mixture prng width)))
             (map (make-linear-map factors (list (list (cons k (projector-on v))))))
             (event (reduce #'tensor-product
                            (loop for e in factors
                                  for j from 0
                                  for part = (make-projection-hyperlattice e :encoding encoding)
                                  collect (if (= j k) (projection-onto part (list v)) (top part)))))
             (probability (probability q event)))
        (if (zerop probability)
            (expect-signals hyperlattice-error (transform map q))
            (multiple-value-bind (after weight) (transform map q)
              (expect-equal probability weight)
              (expect (equal-states-p (conditional-state q event) after))))))))

;;; Images in canonical form, against the canonical form of all images

(defun entangled-vectors (prng factors count)
  "COUNT vectors on FACTORS, each a sum of a few products of drawn vectors that come from a
small stock. So the cuts are small, and a map on one factor can make cuts far from it
smaller."
  (let ((stock (loop for d in factors
                     collect (loop repeat 2 collect (drawn-vector prng d 1)))))
    (loop repeat count
          collect (reduce (lambda (u v) (mapcar #'+ u v))
                          (loop repeat (1+ (prng-below prng 3))
                                collect (reduce (lambda (u v)
                                                  (loop for x in u
                                                        append (loop for y in v collect (* x y))))
                                                (mapcar (lambda (pair) (nth (prng-below prng 2) pair))
                                                        stock)))))))

(defun drawn-diagonal (prng d)
  "A D by D diagonal matrix, at times with 0 on the diagonal."
  (matrix (loop for i below d
                collect (loop for j below d
                              collect (if (= i j)
                                          (nth (prng-below prng 6) '(1 1 -1 #C(0 1) 2 0))
                                          0)))))

(defun drawn-map-terms (prng factors)
  "The terms of a map of one of seven kinds: a sum of drawn products, a multiple of a unitary
map, the projection onto a vector of one factor, a product of diagonal matrices, one drawn
matrix, a sum of two terms on neighbours, or a sum whose terms share no factor."
  (let* ((count (length factors))
         (k (prng-below prng count))
         (next (min (1+ k) (1- count)))
         (d (nth k factors)))
    (flet ((part (place) (cons place (drawn-matrix prng (nth place factors)))))
      (ecase (prng-below prng 7)
        (0 (drawn-terms prng factors))
        (1 (drawn-gate-terms prng factors))
        (2 (let ((value (prng-below prng d)))
             (list (list (cons k (projector-on (loop for i below d
                                                     collect (if (= i value) 1 0))))))))
        (3 (list (loop for d in factors
                       for place from 0
                       when (zerop (prng-below prng 2))
                         collect (cons place (drawn-diagonal prng d)))))
        (4 (list (list (part k))))
        (5 (loop repeat 2
                 collect (remove-duplicates (list (part k) (part next)) :key #'car)))
        (6 (list (list (part 0)) (list (part (1- count))) '()))))))

(defun entangled-systems ()
  "Lists of a list of factors, their product and a number to draw from."
  (make-generator (lambda (prng)
                    (let ((factors (nth (prng-below prng 7)
                                        '((2 2 2 2 2) (2 2 2 2 2 2) (3 2 3 2) (2 1 3 2 2) (2 2 2)
                                          (2 2 2 2) (3 3 3)))))
                      (list factors (reduce #'* factors) (prng-below prng 1000000))))
                  "factors of four to seventy-two dimensions with a number to draw from"))

(deftest check-canonical-images
    (:suite linear-map-checks :trials 600 :evidence (:max-failure-rate 1/90)
     :claim "The image that is made canonical only where a drawn map acts, whether or not the map loses rank, has the cores of the canonical form of all images, and with its matrix X it gives the image of each vector")
  (with-factors ((encoding (encodings))
                 (system (entangled-systems)) (count (integers 0 4)))
    (destructuring-bind (factors width seed) system
      (let* ((prng (make-prng seed))
             (map (make-linear-map factors (drawn-map-terms prng factors)))
             (basis (canonical-form
                     (encode-basis encoding factors (entangled-vectors prng factors count))))
             (images (transform-basis map basis)))
        (multiple-value-bind (canonical change) (hyperlattices/internals:%canonical-image map basis)
          (expect (basis-equal-p (canonical-form images) canonical))
          (expect-equal (list (basis-size canonical) (basis-size basis)) (array-dimensions change))
          (let ((rows (decode-basis canonical)))
            (expect-equal (decode-basis images)
                          (loop for j below (basis-size basis)
                                collect (reduce (lambda (u v) (mapcar #'+ u v))
                                                (loop for row in rows
                                                      for i from 0
                                                      collect (mapcar (lambda (x) (* (aref change i j) x))
                                                                      row))
                                                :initial-value (make-list width :initial-element 0))))))))))

(defun moved-mixture (whole mixture)
  "The mixture K R K* / tr(K R K*) for the matrix WHOLE of K and the MIXTURE R, a list of
conses of a weight and a vector, and that trace. The list is empty when the trace is 0."
  (let* ((parts (loop for (weight . vector) in mixture
                      for image = (matrix-image whole vector)
                      collect (cons (/ (* weight (scalar-product image image))
                                       (scalar-product vector vector))
                                    image)))
         (trace (reduce #'+ parts :key #'car)))
    (values (loop for (weight . image) in parts
                  unless (zerop weight) collect (cons (/ weight trace) image))
            trace)))

(deftest check-states-core-by-core
    (:suite linear-map-checks :trials 500 :evidence (:max-failure-rate 1/80)
     :claim "A drawn map takes a pure or mixed state of entangled vectors to the state that is made from the images of the vectors, with the same cores and the same matrix on them, and gives the trace, or refuses when the trace is 0")
  (with-factors ((encoding (encodings))
                 (system (entangled-systems)) (count (integers 1 3)))
    (destructuring-bind (factors width seed) system
      (declare (ignore width))
      (let* ((prng (make-prng seed))
             (h (make-projection-hyperlattice factors :encoding encoding))
             (terms (drawn-map-terms prng factors))
             (map (make-linear-map factors terms))
             (vectors (or (remove-if (lambda (v) (every #'zerop v))
                                     (entangled-vectors prng factors count))
                          (list (loop repeat (reduce #'* factors) collect 1))))
             (mixture (loop for v in vectors collect (cons (/ (length vectors)) v)))
             (state (make-projection-quantum-hyperlattice h mixture)))
        (multiple-value-bind (moved trace) (moved-mixture (whole-matrix factors terms) mixture)
          (if (zerop trace)
              (expect-signals hyperlattice-error (transform map state))
              (multiple-value-bind (after weight) (transform map state)
                (expect-equal trace weight)
                (expect (equal-states-p (make-projection-quantum-hyperlattice h moved) after)))))))))

(deftest far-cuts-shrink
    (:suite known-answers
     :claim "A projection of one qubit of a GHZ state of 9, or of a mixture of two entangled states, takes the cuts on both sides to 1, and one of two equal qubits leaves the far cuts as they are")
  (let* ((factors (make-list 9 :initial-element 2))
         (h (make-projection-hyperlattice factors))
         (ghz (superpose h '(1 1) (list (qubits 9 '(1 0)) (qubits 9 '(0 1)))))
         (other (superpose h '(1 -1) (list (qubits 9 '(1 0)) (qubits 9 '(0 1)))))
         (pure (make-projection-quantum-hyperlattice h ghz))
         (mixed (mix-states pure (make-projection-quantum-hyperlattice h other) 1/2))
         (zeros (make-projection-quantum-hyperlattice h (qubits 9 '(1 0))))
         (halves (make-projection-quantum-hyperlattice (make-projection-hyperlattice factors)
                                                       (superpose h '(1 1) (list (qubits 9 '(1 1)) (qubits 9 '(1 -1)))))))
    (expect-equal '(2 2 2 2 2 2 2 2) (schmidt-ranks pure))
    (dolist (k '(0 4 8))
      (let ((map (make-linear-map factors (list (list (cons k (matrix '((1 0) (0 0)))))))))
        (dolist (state (list pure mixed))
          (multiple-value-bind (after weight) (transform map state)
            (expect-equal 1/2 weight)
            (expect-equal '(1 1 1 1 1 1 1 1) (schmidt-ranks after))
            (expect (equal-states-p zeros after))))
        ;; |0...0> + |1...1> along x: nothing is learned of the others but a parity.
        (multiple-value-bind (after weight) (transform map halves)
          (expect-equal 1/2 weight)
          (expect-equal (loop for cut from 1 to 8
                              collect (if (or (and (= k 0) (= cut 1)) (and (= k 8) (= cut 8))) 1 2))
                        (schmidt-ranks after)))))
    (let ((none (make-linear-map factors (list (list (cons 4 (matrix '((0 0) (0 1)))))))))
      (expect-signals hyperlattice-error (transform none zeros)))))

(deftest diagonal-matrices-only-scale
    (:suite known-answers
     :claim "Phases on qubits of a GHZ state multiply, and give the phase of its second part")
  (let* ((factors (make-list 5 :initial-element 2))
         (h (make-projection-hyperlattice factors))
         (parts (list (qubits 5 '(1 0)) (qubits 5 '(0 1))))
         (state (make-projection-quantum-hyperlattice h (superpose h '(1 1) parts)))
         (s (matrix '((1 0) (0 #C(0 1)))))
         (z (matrix '((1 0) (0 -1)))))
    (loop for (term phase) in (list (list (list (cons 0 s)) #C(0 1))
                                    (list (list (cons 4 s) (cons 2 z)) #C(0 -1))
                                    (list (list (cons 1 z) (cons 3 z)) 1)
                                    (list (list (cons 2 (matrix '((2 0) (0 2))))) 1))
          do (expect (equal-states-p
                      (transform (make-linear-map factors (list term)) state)
                      (make-projection-quantum-hyperlattice h (superpose h (list 1 phase) parts)))))))

;;; An encoding of its own

(defclass listed-vectors ()
  ((factors :initarg :factors :reader factor-dimensions
            :documentation "The dimensions of the factors.")
   (rows :initarg :rows :reader rows-of
         :documentation "The vectors, a list of lists of numbers."))
  (:documentation "A basis as plain lists, an encoding with the methods that the documentation asks for
and no other."))

(defun listed (factors rows)
  "The LISTED-VECTORS with ROWS on FACTORS."
  (make-instance 'listed-vectors :factors factors :rows rows))

(defmethod encode-basis ((encoding (eql 'listed-vectors)) factors vectors)
  "Keep the lists."
  (listed factors (mapcar (lambda (v) (coerce v 'list)) vectors)))

(defmethod decode-basis ((basis listed-vectors))
  "Copy the lists."
  (mapcar #'copy-list (rows-of basis)))

(defmethod basis-size ((basis listed-vectors))
  "The number of lists."
  (length (rows-of basis)))

(defmethod canonical-form ((basis listed-vectors))
  "The echelon form of the model."
  (let ((factors (factor-dimensions basis)))
    (listed factors (row-echelon (rows-of basis) (reduce #'* factors)))))

(defmethod basis-equal-p ((first listed-vectors) (second listed-vectors))
  "Compare the lists."
  (equal (rows-of first) (rows-of second)))

(defmethod inner-products ((first listed-vectors) (second listed-vectors))
  "One by one."
  (matrix-of-rows (loop for u in (rows-of first)
                        collect (loop for v in (rows-of second) collect (scalar-product u v)))
                  (basis-size second)))

(defmethod transform-basis ((map linear-map) (basis listed-vectors))
  "The whole matrix times each list."
  (let* ((factors (factor-dimensions basis))
         (whole (whole-matrix factors (linear-map-terms map))))
    (listed factors (mapcar (lambda (v) (matrix-image whole v)) (rows-of basis)))))

(deftest check-an-encoding-of-its-own
    (:suite linear-map-checks :trials 100 :evidence (:max-failure-rate 1/30)
     :claim "A drawn map gives the same events, states and traces with an encoding that has no way of its own to an image in canonical form")
  (with-factors ((system (entangled-systems)))
    (destructuring-bind (factors width seed) system
      (let* ((prng (make-prng seed))
             (map (make-linear-map factors (drawn-map-terms prng factors)))
             (vectors (or (remove-if (lambda (v) (every #'zerop v)) (entangled-vectors prng factors 2))
                          (list (loop repeat width collect 1))))
             (results (loop for encoding in '(tensor-train listed-vectors)
                            for h = (make-projection-hyperlattice factors :encoding encoding)
                            for state = (make-projection-quantum-hyperlattice
                                         h (loop for v in vectors
                                                 collect (cons (/ (length vectors)) v)))
                            collect (append
                                     (when (unitary-factor map)
                                       (list (projection-basis (transform map (projection-onto h vectors)))))
                                     (handler-case (multiple-value-bind (after weight) (transform map state)
                                                     (list weight (projection-basis (state-support after))
                                                           (density-matrix after)))
                                       (hyperlattice-error () '(:none)))))))
        (expect (equalp (first results) (second results)))))))

;;; One map on other factors

(deftest a-map-on-other-factors
    (:suite known-answers
     :claim "CNOT placed on qubits 3 and 1 of four has its control on 3, and a map placed with its factors in their old order is the same map")
  (let* ((cnot (make-linear-map '(2 2) (controlled-x '(0) 1)))
         (factors '(2 2 2 2))
         (placed (place-linear-map cnot '(3 1) factors)))
    (expect-equal factors (factor-dimensions placed))
    (expect-equal 1 (unitary-factor placed))
    (expect (equalp (linear-map-terms (place-linear-map cnot '(0 1) '(2 2))) (linear-map-terms cnot)))
    (expect (matrix-equal-p (whole-matrix factors (controlled-x '(3) 1))
                            (whole-matrix factors (linear-map-terms placed))))
    (expect-equal nil (unitary-factor (place-linear-map (make-linear-map 2 '()) '(1) '(3 2))))))

(deftest check-placed-maps
    (:suite linear-map-checks :trials 120 :evidence (:max-failure-rate 1/40)
     :claim "A drawn map placed on drawn positions has the matrix of the map with 1 on the other factors, and its UNITARY-FACTOR")
  (with-factors ((system (systems 0)) (seed (integers 0 1000000)) (kind (integers 0 1)))
    (let* ((prng (make-prng seed))
           (factors (first system))
           (positions (loop with left = (loop for k below (length factors) collect k)
                            repeat (1+ (prng-below prng (length factors)))
                            for k = (nth (prng-below prng (length left)) left)
                            do (setf left (remove k left))
                            collect k))
           (own (loop for k in positions collect (nth k factors)))
           (map (make-linear-map own (if (zerop kind) (drawn-terms prng own) (drawn-gate-terms prng own))))
           (placed (place-linear-map map positions factors))
           (terms (loop for term in (linear-map-terms map)
                        collect (loop for (k . m) in term collect (cons (nth k positions) m)))))
      (expect (matrix-equal-p (whole-matrix factors terms)
                              (whole-matrix factors (linear-map-terms placed))))
      (expect-equal (whole-unitary-factor (whole-matrix factors terms)) (unitary-factor placed)))))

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
    (expect-signals type-error (linear-map-terms x))
    (dolist (positions '(0 () (0 1) (2) (-1) (1/2) (x) (0 . 1)))
      (expect-signals hyperlattice-error (place-linear-map one positions '(2 2))))
    (expect-signals hyperlattice-error (place-linear-map map '(1 1) '(2 2)))
    (expect-signals hyperlattice-error (place-linear-map one '(1) '(2 3)))
    (dolist (factors '(2 () (2 0)))
      (expect-signals hyperlattice-error (place-linear-map one '(0) factors)))
    (expect-signals type-error (place-linear-map x '(0) '(2)))))
