;;;; projection-hyperlattice/root-two-states.lisp -- states with the root of 2

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; A density matrix R with the root r of 2 in it is kept as vectors v_i of complex rationals
;;;; with one more factor of dimension 2, the last, and a matrix W with entries p + q r, such that
;;;; R = sum over i and j of W[i, j] |V v_i><V v_j|. Here V v = a + b w, for the parts a and b of
;;;; v for the values 0 and 1 of the added factor and the eighth root of unity w = (1 + i) r / 2.
;;;; The vectors V v_i are independent over the numbers with r, W has full rank, and the v_i are
;;;; in the canonical form of their encoding, so that the encodings move them as any others.
;;;;
;;;; R does not say which v_i are kept, since a multiple by a number with r has another v. So two
;;;; states are compared by what they are, and not by what is kept.

(in-package #:hyperlattices/projection-hyperlattice)

(defclass root-two-space (projection-space)
  ((vectors :initarg :vectors :reader space-vectors
            :documentation "The basis v, on one more factor than the space has.")
   (matrix :initarg :matrix :reader space-matrix
           :documentation "The matrix W, an array or a ROOT-TWO-MATRIX."))
  (:documentation "The encoding of the projections on a space, with a density matrix that may have
the root of 2 in it. Its SPACE-SUPPORT is NIL, so that nothing takes the vectors for vectors of the
space."))

(defclass root-two-quantum-structure (projection-structure) ()
  (:documentation "A PROJECTION-STRUCTURE with a density matrix that may have the root of 2 in it,
whatever its join is. Abstract. It is no PROJECTION-QUANTUM-STRUCTURE, whose methods compute with
complex rationals."))

(defclass root-two-quantum-hyperlattice
    (root-two-quantum-structure projection-hyperlattice decoherence-quantum-hyperlattice)
  ()
  (:documentation "A PROJECTION-HYPERLATTICE with a density matrix R whose entries are p + q r, for
the root r of 2 and complex rationals p and q. Its state s(P) = tr(P R) and its decoherence
functional D(P, Q) = tr(P R Q) have such values, a ROOT-TWO-NUMBER where they need r. TRANSFORM
with a ROOT-TWO-MAP makes one, and so does MAKE-PROJECTION-QUANTUM-HYPERLATTICE of a state with
such a number."))

(defclass root-two-quantum-lattice
    (root-two-quantum-structure projection-lattice decoherence-quantum-lattice)
  ()
  (:documentation "A PROJECTION-LATTICE with a density matrix that may have the root of 2 in it."))

(defmethod print-object ((structure root-two-quantum-structure) stream)
  "Print the factors and the rank of the density matrix."
  (print-unreadable-object (structure stream :type t)
    (format stream "on ~A with a state of rank ~D"
            (%factors-name (factor-dimensions structure))
            (basis-size (%root-two-vectors structure)))))

;;; Both kinds of states in this form

(defun %with-added-factor (basis)
  "The vectors of BASIS with one more factor, in its state 0, so that V gives them back."
  (tensor-basis basis (encode-basis (%encoding basis) '(2) '((1 0)))))

(defgeneric %root-two-vectors (structure)
  (:documentation "The vectors v_i of the density matrix of STRUCTURE, in canonical form.")
  (:method ((structure root-two-quantum-structure))
    (space-vectors (encoding structure)))
  (:method ((structure projection-quantum-structure))
    (canonical-form (%with-added-factor (%support structure)))))

(defgeneric %root-two-weights (structure)
  (:documentation "The matrix W of the density matrix of STRUCTURE on %ROOT-TWO-VECTORS.")
  (:method ((structure root-two-quantum-structure))
    (space-matrix (encoding structure)))
  (:method ((structure projection-quantum-structure))
    (%weights structure)))

(defun %with-root-two-space (structure vectors weights)
  "The projections of STRUCTURE, with its join, and the density matrix WEIGHTS on VECTORS, which are
as the head of this file says."
  (make-instance (if (typep structure 'projection-lattice)
                     'root-two-quantum-lattice
                     'root-two-quantum-hyperlattice)
                 :encoding (make-instance 'root-two-space
                                          :factors (factor-dimensions structure)
                                          :basis-encoding (%structure-encoding structure)
                                          :vectors vectors
                                          :matrix weights)))

(defun %with-root-two (structure)
  "STRUCTURE, a PROJECTION-QUANTUM-STRUCTURE, as a ROOT-TWO-QUANTUM-STRUCTURE with the same state."
  (%with-root-two-space structure (%root-two-vectors structure) (%root-two-weights structure)))

;;; Canonical form

(defun %on-canonical-vectors (vectors weights)
  "The canonical form of VECTORS, and the matrix on it of the operator with WEIGHTS on VECTORS."
  (let ((basis (canonical-form vectors)))
    (values basis
            (%root-two-conjugated (%solve (inner-products basis basis)
                                          (inner-products basis vectors))
                                  weights))))

(defun %chosen-vectors (basis chosen)
  "The vectors of BASIS with the numbers in the list CHOSEN."
  (let ((chosen (coerce chosen 'simple-vector)))
    (combine-basis (%matrix (length chosen) (basis-size basis)
                            (lambda (i j) (if (= j (svref chosen i)) 1 0)))
                   basis)))

(defun %root-two-combinations (matrix basis)
  "Vectors u_j with V u_j = the sum over i of MATRIX[i, j] V v_i, for the vectors v_i of BASIS."
  (let ((p (%transposed (%rational-part matrix)))
        (q (%root-part matrix))
        (size (basis-size basis)))
    (if q
        (combine-basis (%matrix (%column-count matrix) (* 2 size)
                                (lambda (j i) (if (< i size) (aref p j i) (aref q (- i size) j))))
                       ;; The root of 2 is (1 - i) w.
                       (append-bases basis (%on-added-factor
                                     (%matrix 2 2 (lambda (i j)
                                                    (* #C(1 -1) (aref *root-of-unity* i j))))
                                     basis)))
        (combine-basis p basis))))

(defun %canonical-root-two-state (vectors weights)
  "Vectors and a matrix as the head of this file says, for the positive operator that has WEIGHTS on
the vectors V v for VECTORS. VECTORS may be dependent and WEIGHTS singular."
  (multiple-value-bind (basis weights) (%on-canonical-vectors vectors weights)
    (let ((changed-p nil))
      ;; Independent over the complex rationals, they can still depend on each other with the root
      ;; of 2. The echelon form of their inner products says how.
      (multiple-value-bind (echelon pivots) (%root-two-echelon (%root-two-products basis basis))
        (when (< (length pivots) (basis-size basis))
          (setf basis (%chosen-vectors basis pivots)
                weights (%root-two-conjugated echelon weights)
                changed-p t)))
      ;; For the independent columns J of a positive matrix W, W = W[*, J] W[J, J]^-1 W[J, *].
      (let ((pivots (nth-value 1 (%root-two-echelon weights))))
        (when (< (length pivots) (basis-size basis))
          (setf basis (%root-two-combinations (%root-two-part weights t pivots) basis)
                weights (%root-two-solve (%root-two-part weights pivots pivots)
                                         (%matrix (length pivots) (length pivots)
                                                  (lambda (i j) (if (= i j) 1 0))))
                changed-p t)))
      (if changed-p
          (%on-canonical-vectors basis weights)
          (values basis weights)))))

(defun %root-two-state (structure vectors weights)
  "The projections of STRUCTURE, with its join, and the density matrix WEIGHTS on the vectors V v
for VECTORS, which may be dependent."
  (multiple-value-call #'%with-root-two-space structure
    (%canonical-root-two-state vectors weights)))

;;; Construction

(defun %exact-real-p (object)
  "True for a rational and for a real ROOT-TWO-NUMBER."
  (or (rationalp object)
      (and (typep object 'root-two-number)
           (rationalp (exact-rational-part object))
           (rationalp (exact-root-part object)))))

(defun %root-two-entry-p (numbers)
  "True when a ROOT-TWO-NUMBER is in the sequence or array NUMBERS. An improper list has none."
  (flet ((root-two-p (x) (typep x 'root-two-number)))
    (typecase numbers
      (list (and (proper-list-p numbers) (some #'root-two-p numbers)))
      (array (dotimes (k (array-total-size numbers) nil)
               (when (root-two-p (row-major-aref numbers k))
                 (return t)))))))

(defun %root-two-given-p (state)
  "True when a number in STATE, a matrix or a mixture, has the root of 2 in it. STATE need not be
well-formed."
  (typecase state
    (array (%root-two-entry-p state))
    (list (and (proper-list-p state)
               (some (lambda (part)
                       (and (consp part)
                            (or (typep (car part) 'root-two-number)
                                (%root-two-entry-p (cdr part)))))
                     state)))))

(defun %parts-of-numbers (numbers)
  "The vectors of the rational parts and of the root parts of the sequence NUMBERS. Signals an error
for what is no exact number."
  (let ((numbers (coerce numbers 'simple-vector)))
    (flet ((parts (reader other)
             (map 'simple-vector
                  (lambda (x) (if (typep x 'root-two-number) (funcall reader x) (funcall other x)))
                  numbers)))
      (%check-numbers (parts #'exact-rational-part #'identity))
      (values (parts #'exact-rational-part #'identity)
              (parts #'exact-root-part (constantly 0))))))

(defun %check-root-two-density-matrix (matrix dimension)
  "The array MATRIX of exact numbers as a ROOT-TWO-MATRIX. Signals an error unless it is a DIMENSION
by DIMENSION density matrix."
  (unless (equal (array-dimensions matrix) (list dimension dimension))
    (hl-error "~S is no ~D by ~D matrix." matrix dimension dimension))
  (%parts-of-numbers (make-array (array-total-size matrix) :displaced-to matrix))
  (let ((density (%matrix-of-numbers dimension dimension (lambda (i j) (aref matrix i j)))))
    (dotimes (i dimension)
      (loop for j from i below dimension
            unless (exact-equal-p (aref matrix i j) (exact-conjugate (aref matrix j i)))
              do (hl-error "~S is not Hermitian." matrix)))
    (unless (exact-equal-p 1 (reduce #'exact-sum (loop for i below dimension
                                                       collect (aref matrix i i))))
      (hl-error "The trace of ~S is not 1." matrix))
    (when (%negative-direction-p density)
      (hl-error "~S has a negative eigenvalue." matrix))
    density))

(defun %encoded-with-root-two (structure vector)
  "A basis with the one v such that V v is VECTOR, a sequence of exact numbers or an encoded
vector."
  (if (typep vector 'sequence)
      (multiple-value-bind (p q) (%parts-of-numbers vector)
        (unless (= (length p) (%dimension structure))
          (hl-error "~S has ~D entries, not ~D." vector (length p) (%dimension structure)))
        (encode-basis (%structure-encoding structure)
                      (append (factor-dimensions structure) '(2))
                      (list (loop for a across p
                                  for b across q
                                  collect a
                                  collect (* #C(1 -1) b)))))
      (let ((basis (%check-basis structure vector)))
        (unless (= 1 (basis-size basis))
          (hl-error "~S holds more than one vector." vector))
        (%with-added-factor basis))))

(defun %root-two-mixture (structure mixture)
  "The state of MIXTURE, a list of conses of a weight and a vector, some of them with the root of
2."
  (unless (and (every (lambda (part)
                        (and (consp part)
                             (%exact-real-p (car part))
                             (not (minusp (exact-sign (car part))))))
                      mixture)
               (exact-equal-p 1 (reduce #'exact-sum mixture :key #'car)))
    (hl-error "~S is no list of non-negative numbers that add up to 1, each with a vector."
              mixture))
  (let* ((vectors (reduce #'append-bases
                          (loop for (nil . vector) in mixture
                                collect (%encoded-with-root-two structure vector))))
         (products (%root-two-products vectors vectors))
         (weights (coerce (loop for (weight) in mixture
                                for i from 0
                                for norm = (%real-number (%entry products i i))
                                when (exact-equal-p 0 norm)
                                  do (hl-error "Vector ~D of ~S is 0." i mixture)
                                collect (exact-quotient weight norm))
                          'simple-vector))
         (count (length weights)))
    (%root-two-state structure vectors
                     (%matrix-of-numbers count count
                                         (lambda (i j) (if (= i j) (svref weights i) 0))))))

(defmethod make-projection-quantum-hyperlattice :around ((structure projection-structure) state)
  "A ROOT-TWO-QUANTUM-HYPERLATTICE or ROOT-TWO-QUANTUM-LATTICE when STATE needs one."
  (cond ((not (%root-two-given-p state)) (call-next-method))
        ((listp state) (%root-two-mixture structure state))
        (t (let* ((dimension (%dimension structure))
                  (density (%check-root-two-density-matrix state dimension)))
             (%root-two-state structure
                              (%with-added-factor
                               (encode-basis (%structure-encoding structure)
                                             (factor-dimensions structure)
                                             (loop for i below dimension
                                                   collect (loop for j below dimension
                                                                 collect (if (= i j) 1 0)))))
                              density)))))

(defmethod meet-lattice ((structure root-two-quantum-structure))
  "The lattice keeps the state."
  (make-instance 'root-two-quantum-lattice :encoding (encoding structure)))

(defmethod superposition-hyperlattice ((lattice root-two-quantum-lattice) &key (check t))
  "The hyperlattice keeps the state. There is nothing to check."
  (declare (ignore check))
  (make-instance 'root-two-quantum-hyperlattice :encoding (encoding lattice)))

;;; Values

(defun %root-two-components (structure basis)
  "The inner products <x_i, V v_j> of the vectors x_i of BASIS, which are vectors of the space, with
those of the state, and the matrix X such that the projection onto the span of BASIS sends V v_j to
the sum over i of X[i, j] x_i."
  (let* ((vectors (%root-two-vectors structure))
         (pairs (inner-products (tensor-basis basis (encode-basis (%encoding basis) '(2)
                                                                  '((1 0) (0 1))))
                                vectors))
         (products (%folded (basis-size basis) (basis-size vectors)
                            (lambda (i j)
                              (values (aref pairs (* 2 i) j) (aref pairs (1+ (* 2 i)) j))))))
    (values products (%root-two-solve (inner-products basis basis) products))))

(defun %root-two-span-value (structure basis)
  "tr(P R), for the projection P onto the span of BASIS."
  (if (zerop (basis-size basis))
      0
      (multiple-value-bind (products components) (%root-two-components structure basis)
        (%real-number (%root-two-trace (%root-two-weights structure)
                                       (%root-two-product (%root-two-adjoint products)
                                                          components))))))

(defun %root-two-span-decoherence (structure first second)
  "tr(P R Q), for the projections P and Q onto the spans of FIRST and SECOND."
  (if (or (zerop (basis-size first)) (zerop (basis-size second)))
      0
      (let ((p (nth-value 1 (%root-two-components structure first)))
            (q (nth-value 1 (%root-two-components structure second))))
        (%root-two-trace (%root-two-weights structure)
                         (%root-two-product (%root-two-adjoint q)
                                            (%root-two-product (inner-products second first)
                                                               p))))))

(defmethod probability ((structure root-two-quantum-structure) x)
  "tr(X R), from the smaller of the range of X and its complement."
  (%check-elements structure x)
  (let ((value (%root-two-span-value structure (%basis x))))
    (if (%complement-p x) (exact-difference 1 value) value)))

(defmethod decoherence ((structure root-two-quantum-structure) x y)
  "tr(X R Y). With 1 - P for X or 1 - Q for Y it is a sum of values at P, Q and 1."
  (%check-elements structure x y)
  (let* ((first (%basis x))
         (second (%basis y))
         (value (%root-two-span-decoherence structure first second)))
    (when (%complement-p x)
      (setf value (exact-difference (%root-two-span-value structure second) value)))
    ;; VALUE is D(X, Q), and D(X, 1) is the probability of X.
    (if (%complement-p y)
        (exact-difference (probability structure x) value)
        value)))

(defun %probability-of-given (structure given)
  "The probability of GIVEN in STRUCTURE. Signals an error when it is 0."
  (let ((weight (probability structure given)))
    (when (exact-equal-p 0 weight)
      (hl-error "~S has probability 0, so nothing is conditional on it." given))
    weight))

(defmethod conditional-quasiprobability ((structure root-two-quantum-structure) x given)
  "D(X, GIVEN) / D(GIVEN, GIVEN)."
  (let ((weight (%probability-of-given structure given)))
    (exact-quotient (decoherence structure x given) weight)))

(defmethod strongly-positive-p ((structure root-two-quantum-structure))
  "True: D(X, Y) is an inner product of the parts of the state in X and in Y."
  (values t nil))

;;; Reading a state

(defun %both-parts (vectors)
  "The parts a and b of each of VECTORS for the values 0 and 1 of its last factor, one after the
other, as vectors of the other factors."
  (multiple-value-bind (left right)
      (split-basis vectors (1- (length (factor-dimensions vectors))))
    (let ((pairs (coerce (decode-basis right) 'simple-vector)))
      (combine-basis (%matrix (* 2 (basis-size vectors)) (basis-size left)
                              (lambda (row column)
                                (multiple-value-bind (i part) (floor row 2)
                                  (multiple-value-bind (j k) (floor column (length pairs))
                                    (if (= i j) (elt (svref pairs k) part) 0)))))
                     left))))

(defmethod density-matrix ((structure root-two-quantum-structure))
  "Expand the vectors."
  (let* ((vectors (coerce (mapcar (lambda (vector) (coerce vector 'simple-vector))
                                  (decode-basis (%root-two-vectors structure)))
                          'simple-vector))
         (columns (%folded (%dimension structure) (length vectors)
                           (lambda (i j)
                             (values (svref (svref vectors j) (* 2 i))
                                     (svref (svref vectors j) (1+ (* 2 i))))))))
    (%array-of-numbers (%root-two-conjugated columns (%root-two-weights structure)))))

(defmethod state-support ((structure root-two-quantum-structure))
  "The span of the parts a and b of all vectors a + b w. A subspace with a basis of complex
rationals that holds a vector with the root of 2 holds the one with the other root too, and so both
its parts."
  (%projection (canonical-form (%both-parts (%root-two-vectors structure)))))

(defun %trace-of-both (first second)
  "tr(R S), for the density matrices R of FIRST and S of SECOND."
  (let ((products (%root-two-products (%root-two-vectors first) (%root-two-vectors second))))
    (%real-number (%root-two-trace (%root-two-weights first)
                                   (%root-two-conjugated products (%root-two-weights second))))))

(defmethod purity ((structure root-two-quantum-structure))
  "tr(R R), from the inner products of the vectors."
  (%trace-of-both structure structure))

(defun %equal-root-two-states-p (first second)
  "True when tr((R - S)^2) = tr(R R) + tr(S S) - 2 tr(R S) is 0, which only R = S gives."
  (and (equal (factor-dimensions first) (factor-dimensions second))
       (exact-equal-p (exact-sum (%trace-of-both first first) (%trace-of-both second second))
                      (exact-product 2 (%trace-of-both first second)))))

(defmethod equal-states-p ((first root-two-quantum-structure) (second root-two-quantum-structure))
  "Compare the density matrices, since the same one can be kept in several ways."
  (%equal-root-two-states-p first second))

(defmethod equal-states-p ((first root-two-quantum-structure)
                           (second projection-quantum-structure))
  "The first may need no root of 2 after all."
  (%equal-root-two-states-p first second))

(defmethod equal-states-p ((first projection-quantum-structure)
                           (second root-two-quantum-structure))
  "The second may need no root of 2 after all."
  (%equal-root-two-states-p first second))

(defmethod schmidt-ranks ((object root-two-quantum-structure))
  "The space of all multiples of the vector by numbers with the root of 2 has the basis v and w v
over the complex rationals. So at each cut the parts to the right span twice as many dimensions as
the Schmidt rank says."
  (let ((vectors (%root-two-vectors object)))
    (unless (= 1 (basis-size vectors))
      (hl-error "The state of ~S has rank ~D, and only a pure state has Schmidt ranks."
                object (basis-size vectors)))
    (loop for size in (cut-sizes (canonical-form
                                  (append-bases vectors
                                                (%on-added-factor *root-of-unity* vectors))))
          repeat (1- (length (factor-dimensions object)))
          collect (floor size 2))))

;;; New states from old

(defun %block-diagonal (a b)
  "The matrix with the square matrices A and B on its diagonal and 0 elsewhere."
  (let* ((m (%row-count a))
         (size (+ m (%row-count b))))
    (%matrix-of-numbers size size
                        (lambda (i j)
                          (cond ((and (< i m) (< j m)) (%entry a i j))
                                ((and (>= i m) (>= j m)) (%entry b (- i m) (- j m)))
                                (t 0))))))

(defun %mixed-with-root-two (first second weight)
  "The state WEIGHT R + (1 - WEIGHT) S, for the density matrices R of FIRST and S of SECOND."
  (unless (and (%exact-real-p weight)
               (not (exact-less-p weight 0))
               (not (exact-less-p 1 weight)))
    (hl-error "~S is no number from 0 to 1." weight))
  (unless (and (eq (typep first 'projection-lattice) (typep second 'projection-lattice))
               (equal (factor-dimensions first) (factor-dimensions second))
               (eq (%structure-encoding first) (%structure-encoding second)))
    (hl-error "~S and ~S are not states of one structure." first second))
  (%root-two-state first
                   (append-bases (%root-two-vectors first) (%root-two-vectors second))
                   (%block-diagonal
                    (%root-two-scaled (%root-two-weights first) weight)
                    (%root-two-scaled (%root-two-weights second) (exact-difference 1 weight)))))

(defmethod mix-states ((first root-two-quantum-structure) (second root-two-quantum-structure)
                       weight)
  "The mixed density matrix, on the vectors of both."
  (%mixed-with-root-two first second weight))

(defmethod mix-states ((first root-two-quantum-structure) (second projection-quantum-structure)
                       weight)
  "The mixed density matrix, on the vectors of both."
  (%mixed-with-root-two first second weight))

(defmethod mix-states ((first projection-quantum-structure) (second root-two-quantum-structure)
                       weight)
  "The mixed density matrix, on the vectors of both."
  (%mixed-with-root-two first second weight))

(defmethod mix-states ((first projection-quantum-structure) (second projection-quantum-structure)
                       (weight root-two-number))
  "The weight takes the state out of the complex rationals."
  (%mixed-with-root-two first second weight))

(defun %some-root-two-map-p (maps)
  "True when one of the list MAPS of maps in turn is a ROOT-TWO-MAP. MAPS need not be
well-formed."
  (and (proper-list-p maps)
       (some (lambda (map) (typep (if (consp map) (first map) map) 'root-two-map)) maps)))

(defmethod transform-in-turn :around ((maps list) (object projection-quantum-structure))
  "The state gets another class when a map takes it out of the complex rationals."
  (if (%some-root-two-map-p maps)
      (transform-in-turn maps (%with-root-two object))
      (call-next-method)))

(defmethod transform-in-turn ((maps list) (object root-two-quantum-structure))
  "The matrix W follows each map on the vectors, as for complex rationals. The trace is that of the
UNITARY-FACTORs, and what they leave of it needs inner products once, at the end."
  (%check-maps maps object '(or linear-map root-two-map))
  (let* ((joined (%joined-for (%root-two-vectors object)
                              (%unfolded-in-turn maps (length (factor-dimensions object)))))
         (weights (%root-two-weights object))
         (trace 1)
         (all-known-p t))
    (multiple-value-bind (vectors changes)
        (%canonical-image-in-turn joined (%root-two-vectors object))
      (loop for map in joined
            for change in changes
            for factor = (unitary-factor map)
            do (when change
                 (setf weights (%root-two-conjugated change weights)))
               (if factor
                   (setf trace (* trace factor)
                         weights (%root-two-scaled weights (/ factor)))
                   (setf all-known-p nil)))
      (unless all-known-p
        (let ((left (%real-number (%root-two-trace weights
                                                   (%root-two-products vectors vectors)))))
          (when (exact-equal-p 0 left)
            (hl-error "The ~D maps take the state of ~S to 0." (length maps) object))
          (setf trace (exact-product trace left)
                weights (%root-two-scaled weights (exact-quotient 1 left)))))
      ;; Maps that are no multiple of a unitary one can make vectors depend on each other.
      (values (if (every #'%placed-factor maps)
                  (%with-root-two-space object vectors weights)
                  (%root-two-state object vectors weights))
              trace))))

(defmethod transform ((map root-two-map) (object projection-quantum-structure))
  "One map in turn. The state gets another class."
  (transform-in-turn (list map) object))

(defmethod transform ((map root-two-map) (object root-two-quantum-structure))
  "One map in turn."
  (transform-in-turn (list map) object))

(defmethod transform ((map linear-map) (object root-two-quantum-structure))
  "One map in turn."
  (transform-in-turn (list map) object))

(defmethod transform-in-turn :around ((maps list) (object projection))
  "The image of an event under maps with the root of 2 is an event of the structure when it has a
basis of complex rationals, which the parts a and b of all its vectors a + b w then span."
  (cond ((not (%some-root-two-map-p maps)) (call-next-method))
        ((zerop (basis-size (%basis object)))
         (%check-maps maps object '(or linear-map root-two-map))
         object)
        (t (%check-maps maps object '(or linear-map root-two-map))
           (dolist (map maps)
             (unless (%placed-factor map)
               (hl-error "~S is no multiple of a unitary map, so it has no image of an event." map)))
           (let* ((basis (canonical-form (%with-added-factor (%basis object))))
                  (joined (%joined-for basis
                                       (%unfolded-in-turn maps (length (factor-dimensions object)))))
                  (image (canonical-form
                          (%both-parts (values (%canonical-image-in-turn joined basis))))))
             (unless (= (basis-size image) (basis-size basis))
               (hl-error "The image of ~S has the root of 2 in it, so it is no element of the structure."
                         object))
             (%projection image (%complement-p object))))))

(defmethod transform ((map root-two-map) (object projection))
  "One map in turn."
  (transform-in-turn (list map) object))

(defmethod conditional-state ((structure root-two-quantum-structure) given)
  "X R X / tr(X R), for the projection X = GIVEN, on the basis of X, or for the complement 1 - P of a
span on the vectors of the state followed by the basis of P."
  (let* ((weight (%probability-of-given structure given))
         (basis (%basis given))
         (vectors (%root-two-vectors structure))
         (scaled (%root-two-scaled (%root-two-weights structure) (exact-quotient 1 weight))))
    (cond ((zerop (basis-size basis)) structure) ; GIVEN is 1.
          ((%complement-p given)
           (let ((components (nth-value 1 (%root-two-components structure basis)))
                 (size (basis-size vectors)))
             (%root-two-state structure
                              (append-bases vectors (%with-added-factor basis))
                              (%root-two-conjugated
                               (%matrix-of-numbers
                                (+ size (basis-size basis)) size
                                (lambda (i j)
                                  (cond ((>= i size)
                                         (exact-difference 0 (%entry components (- i size) j)))
                                        ((= i j) 1)
                                        (t 0))))
                               scaled))))
          (t (%root-two-state structure (%with-added-factor basis)
                              (%root-two-conjugated
                               (nth-value 1 (%root-two-components structure basis))
                               scaled))))))

;;; Composites

(defun %root-two-composite (first second)
  "The composite of FIRST and SECOND in the product of both states. With a + b w for a vector of the
first and v for one of the second, (a + b w) (x) V v = V (a (x) v + b (x) W v)."
  (%check-same-join first second)
  (let* ((parts (%both-parts (%root-two-vectors first)))
         (vectors (%root-two-vectors second))
         (size (basis-size vectors))
         (products (tensor-basis parts
                                 (append-bases vectors
                                               (%on-added-factor *root-of-unity* vectors)))))
    (%root-two-state (%make-structure (if (typep first 'projection-lattice)
                                          'projection-lattice
                                          'projection-hyperlattice)
                                      (append (factor-dimensions first) (factor-dimensions second))
                                      (%structure-encoding first))
                     ;; Vector (k, part, copy, l) of PRODUCTS counts where PART and COPY agree.
                     (combine-basis (%matrix (* (floor (basis-size parts) 2) size)
                                             (basis-size products)
                                             (lambda (row column)
                                               (multiple-value-bind (k l) (floor row size)
                                                 (multiple-value-bind (part place)
                                                     (floor column (* 2 size))
                                                   (multiple-value-bind (copy m) (floor place size)
                                                     (if (and (= l m)
                                                              (= part (+ (* 2 k) copy)))
                                                         1
                                                         0))))))
                                    products)
                     (%root-two-kronecker (%root-two-weights first) (%root-two-weights second)))))

(defmethod tensor-product ((first root-two-quantum-structure) (second root-two-quantum-structure))
  "The composite in the product of both states: two independent systems."
  (%root-two-composite first second))

(defmethod tensor-product ((first root-two-quantum-structure)
                           (second projection-quantum-structure))
  "The composite in the product of both states: two independent systems."
  (%root-two-composite first second))

(defmethod tensor-product ((first projection-quantum-structure)
                           (second root-two-quantum-structure))
  "The composite in the product of both states: two independent systems."
  (%root-two-composite first second))

(defun %refuse-composite (first second)
  "Signal the error for a composite of a structure with a state and one without."
  (%check-same-join first second)
  (hl-error "Only one of ~S and ~S has a state, so their composite has none." first second))

(defmethod tensor-product ((first root-two-quantum-structure) (second projection-structure))
  "The second has no state."
  (%refuse-composite first second))

(defmethod tensor-product ((first projection-structure) (second root-two-quantum-structure))
  "The first has no state."
  (%refuse-composite first second))

(defmethod reduced-state ((structure root-two-quantum-structure) positions)
  "The added factor stays. The partial trace is linear, so it goes over both parts of the matrix W
alone, by the way that the encoding knows."
  (%check-increasing positions structure)
  (let* ((factors (factor-dimensions structure))
         (kept (append positions (list (length factors))))
         (basis (%root-two-vectors structure))
         (weights (%root-two-weights structure))
         (part (%make-structure (if (typep structure 'projection-lattice)
                                    'projection-lattice
                                    'projection-hyperlattice)
                                (mapcar (lambda (k) (nth k factors)) positions)
                                (%structure-encoding structure))))
    (multiple-value-bind (vectors matrix) (%traced-out basis (%rational-part weights) kept)
      (if (%root-part weights)
          (multiple-value-bind (others root) (%traced-out basis (%root-part weights) kept)
            (%root-two-state part (append-bases vectors others)
                             (%block-diagonal matrix
                                              (%root-two-scaled root (make-root-two-number 0 1)))))
          (%root-two-state part vectors matrix)))))

(defmethod draw-values ((structure root-two-quantum-structure) positions number split)
  "The encoding of the vectors does the work."
  (%check-increasing positions structure)
  (check-type number (integer 0))
  (if (zerop number)
      '()
      (%draw-root-two-values (%root-two-vectors structure) (%root-two-weights structure)
                             positions number split)))
