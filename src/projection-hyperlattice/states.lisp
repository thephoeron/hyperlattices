;;;; projection-hyperlattice/states.lisp -- states and their Kirkwood-Dirac values

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; A density matrix R is kept as the canonical basis b of its range and the
;;;; matrix W with R = sum over i and j of W[i, j] |b_i><b_j|. Both depend on R
;;;; alone, and W has full rank. A value of the state is read from inner
;;;; products of small bases, so it costs nothing in the dimension of the space.

(in-package #:hyperlattices/projection-hyperlattice)

(defclass projection-quantum-structure (projection-structure) ()
  (:documentation "A PROJECTION-STRUCTURE with a density matrix, whatever its join is. Abstract."))

(defclass projection-quantum-hyperlattice
    (projection-quantum-structure projection-hyperlattice decoherence-quantum-hyperlattice)
  ()
  (:documentation "A PROJECTION-HYPERLATTICE with a density matrix R, and so with the state
s(P) = tr(P R) and the decoherence functional D(P, Q) = tr(P R Q), whose values
are the Kirkwood-Dirac quasiprobabilities of R. Make instances with
MAKE-PROJECTION-QUANTUM-HYPERLATTICE."))

(defclass projection-quantum-lattice
    (projection-quantum-structure projection-lattice decoherence-quantum-lattice)
  ()
  (:documentation "A PROJECTION-LATTICE with a density matrix."))

(defun %support (structure)
  "Canonical basis of the range of the density matrix of STRUCTURE."
  (space-support (encoding structure)))

(defun %weights (structure)
  "The density matrix of STRUCTURE in terms of its support."
  (space-weights (encoding structure)))

(defun %with-space (class structure support weights)
  "An instance of CLASS on the space of STRUCTURE with the density matrix WEIGHTS on
SUPPORT."
  (make-instance class
                 :encoding (make-instance 'projection-space
                                          :factors (factor-dimensions structure)
                                          :basis-encoding (%structure-encoding structure)
                                          :support support
                                          :weights weights)))

(defmethod print-object ((structure projection-quantum-structure) stream)
  "Print the factors and the rank of the density matrix."
  (print-unreadable-object (structure stream :type t)
    (format stream "on ~A with a state of rank ~D"
            (%factors-name (factor-dimensions structure))
            (basis-size (%support structure)))))

;;; Density matrices on a basis

(defun %trace-of-product (a b)
  "The trace of A B, for an M by N matrix A and an N by M matrix B."
  (loop for i below (array-dimension a 0)
        sum (loop for k below (array-dimension a 1)
                  sum (* (aref a i k) (aref b k i)))))

(defun %conjugated (matrix weights)
  "MATRIX times WEIGHTS times the conjugate transpose of MATRIX."
  (%product matrix (%product weights (%adjoint matrix))))

(defun %divided (matrix number)
  "MATRIX with each entry divided by NUMBER, or MATRIX itself when that is 1."
  (if (eql number 1)
      matrix
      (%matrix (array-dimension matrix 0) (array-dimension matrix 1)
               (lambda (i j) (/ (aref matrix i j) number)))))

(defun %on-basis (basis vectors weights)
  "The matrix W' on the independent BASIS of the operator that has the matrix
WEIGHTS on VECTORS, which must all lie in the span of BASIS."
  (%conjugated (%solve (inner-products basis basis) (inner-products basis vectors)) weights))

(defun %canonical-state (vectors weights)
  "The canonical basis of the range of the positive operator with the matrix
WEIGHTS on VECTORS, and its matrix on that basis. VECTORS may be dependent and
WEIGHTS singular."
  (let* ((basis (canonical-form vectors))
         (on-basis (%on-basis basis vectors weights))
         (size (basis-size basis)))
    (if (= size (array-dimension (%echelon on-basis) 0))
        (values basis on-basis)
        ;; The images of the basis vectors span the range.
        (let ((range (canonical-form
                      (combine-basis (%matrix size size (lambda (i j) (aref on-basis j i)))
                                     basis))))
          (values range (%on-basis range basis on-basis))))))

(defun %state-class (structure)
  "The name of the class with a state that has the join of STRUCTURE."
  (if (typep structure 'projection-lattice)
      'projection-quantum-lattice
      'projection-quantum-hyperlattice))

(defun %with-state (structure vectors weights)
  "The projections of STRUCTURE with the density matrix WEIGHTS on VECTORS, and
the join of STRUCTURE."
  (multiple-value-bind (support weights) (%canonical-state vectors weights)
    (%with-space (%state-class structure) structure support weights)))

;;; Construction

(defun %check-density-matrix (matrix dimension)
  "Signal an error unless MATRIX is a DIMENSION by DIMENSION density matrix."
  (unless (equal (array-dimensions matrix) (list dimension dimension))
    (hl-error "~S is no ~D by ~D matrix." matrix dimension dimension))
  (%check-numbers (make-array (array-total-size matrix) :displaced-to matrix))
  (dotimes (i dimension)
    (loop for j from i below dimension
          unless (= (aref matrix i j) (conjugate (aref matrix j i)))
            do (hl-error "~S is not Hermitian." matrix)))
  (unless (= 1 (loop for i below dimension sum (aref matrix i i)))
    (hl-error "The trace of ~S is not 1." matrix))
  (when (%positive-semidefinite-witness
         (%matrix dimension dimension (lambda (i j) (aref matrix i j))))
    (hl-error "~S has a negative eigenvalue." matrix)))

(defun %state-of-mixture (structure mixture)
  "The state of MIXTURE, a list of conses of a weight and a vector."
  (unless (and mixture
               (proper-list-p mixture)
               (every (lambda (part) (and (consp part) (typep (car part) '(rational 0)))) mixture)
               (= 1 (reduce #'+ mixture :key #'car)))
    (hl-error "~S is no list of non-negative rationals that add up to 1, each with a vector."
              mixture))
  (let* ((vectors (%encoded structure (mapcar #'cdr mixture)))
         (count (length mixture)))
    (unless (= count (basis-size vectors))
      (hl-error "A part of ~S holds more than one vector." mixture))
    (let* ((products (inner-products vectors vectors))
           (weights (coerce (loop for (weight) in mixture
                                  for i from 0
                                  for norm = (aref products i i)
                                  when (zerop norm)
                                    do (hl-error "Vector ~D of ~S is 0." i mixture)
                                  collect (/ weight norm))
                            'simple-vector)))
      (%with-state structure vectors
                   (%matrix count count (lambda (i j) (if (= i j) (svref weights i) 0)))))))

(defmethod make-projection-quantum-hyperlattice ((structure projection-structure) state)
  "A matrix, a list of weighted vectors, or one encoded vector."
  (typecase state
    ((array * (* *))
     (let ((dimension (%dimension structure)))
       (%check-density-matrix state dimension)
       (%with-state structure
                    (encode-basis (%structure-encoding structure) (factor-dimensions structure)
                                  (loop for i below dimension
                                        collect (loop for j below dimension
                                                      collect (if (= i j) 1 0))))
                    state)))
    (list (%state-of-mixture structure state))
    (t (%state-of-mixture structure (list (cons 1 (%check-basis structure state)))))))

(defmethod meet-lattice ((structure projection-quantum-structure))
  "The lattice keeps the state."
  (make-instance 'projection-quantum-lattice :encoding (encoding structure)))

(defmethod superposition-hyperlattice ((lattice projection-quantum-lattice) &key (check t))
  "The hyperlattice keeps the state. There is nothing to check."
  (declare (ignore check))
  (make-instance 'projection-quantum-hyperlattice :encoding (encoding lattice)))

;;; Values

(defun %components (structure basis)
  "The inner products A of BASIS with the support of the state, and the matrix X
such that the projection onto the span of BASIS sends vector i of the support to
the sum over l of X[l, i] times vector l of BASIS."
  (let ((products (inner-products basis (%support structure))))
    (values products (%solve (inner-products basis basis) products))))

(defun %span-value (structure basis)
  "tr(P R), for the projection P onto the span of BASIS."
  (multiple-value-bind (products components) (%components structure basis)
    (realpart (%trace-of-product (%weights structure)
                                 (%product (%adjoint products) components)))))

(defun %span-decoherence (structure first second)
  "tr(P R Q), for the projections P and Q onto the spans of FIRST and SECOND."
  (let ((p (nth-value 1 (%components structure first)))
        (q (nth-value 1 (%components structure second))))
    (%trace-of-product (%weights structure)
                       (%product (%adjoint q) (%product (inner-products second first) p)))))

(defmethod probability ((structure projection-quantum-structure) x)
  "tr(X R), from the smaller of the range of X and its complement."
  (%check-elements structure x)
  (let ((value (%span-value structure (%basis x))))
    (if (%complement-p x) (- 1 value) value)))

(defmethod decoherence ((structure projection-quantum-structure) x y)
  "tr(X R Y). With 1 - P for X or 1 - Q for Y it is a sum of values at P, Q and 1."
  (%check-elements structure x y)
  (let* ((first (%basis x))
         (second (%basis y))
         (value (%span-decoherence structure first second)))
    (cond ((and (%complement-p x) (%complement-p y))
           (+ 1 (- (%span-value structure first)) (- (%span-value structure second)) value))
          ((%complement-p x) (- (%span-value structure second) value))
          ((%complement-p y) (- (%span-value structure first) value))
          (t value))))

(defmethod conditional-quasiprobability ((structure projection-quantum-structure) x given)
  "D(X, GIVEN) / D(GIVEN, GIVEN)."
  (let ((weight (probability structure given)))
    (when (zerop weight)
      (hl-error "~S has probability 0, so nothing is conditional on it." given))
    (/ (decoherence structure x given) weight)))

(defmethod strongly-positive-p ((structure projection-quantum-structure))
  "True: D(X, Y) is an inner product of the parts of the state in X and in Y."
  (values t nil))

;;; Reading a state

(defmethod density-matrix ((structure projection-quantum-structure))
  "Expand the support."
  (let* ((vectors (coerce (mapcar (lambda (vector) (coerce vector 'simple-vector))
                                  (decode-basis (%support structure)))
                          'simple-vector))
         (columns (%matrix (%dimension structure) (length vectors)
                           (lambda (i j) (svref (svref vectors j) i)))))
    (%conjugated columns (%weights structure))))

(defmethod state-support ((structure projection-quantum-structure))
  "The projection with the stored basis."
  (%projection (%support structure)))

(defmethod purity ((structure projection-quantum-structure))
  "tr(R R), from the inner products of the support."
  (let ((product (%product (%weights structure)
                           (inner-products (%support structure) (%support structure)))))
    (realpart (%trace-of-product product product))))

(defmethod equal-states-p ((first projection-quantum-structure)
                           (second projection-quantum-structure))
  "Compare the supports and the matrices on them."
  (and (basis-equal-p (%support first) (%support second))
       (equalp (%weights first) (%weights second))))

;;; New states from old

(defun %same-type-p (first second)
  "True when FIRST and SECOND have one kind of join, the same factors and the
same encoding."
  (and (eq (class-of first) (class-of second))
       (equal (factor-dimensions first) (factor-dimensions second))
       (eq (%structure-encoding first) (%structure-encoding second))))

(defmethod mix-states ((first projection-quantum-structure)
                       (second projection-quantum-structure) weight)
  "The mixed density matrix, on the supports of both."
  (unless (typep weight '(rational 0 1))
    (hl-error "~S is no rational from 0 to 1." weight))
  (unless (%same-type-p first second)
    (hl-error "~S and ~S are not states of one structure." first second))
  (let* ((a (%weights first))
         (b (%weights second))
         (m (array-dimension a 0))
         (size (+ m (array-dimension b 0))))
    (%with-state first
                 (append-bases (%support first) (%support second))
                 (%matrix size size
                          (lambda (i j)
                            (cond ((and (< i m) (< j m)) (* weight (aref a i j)))
                                  ((and (>= i m) (>= j m))
                                   (* (- 1 weight) (aref b (- i m) (- j m))))
                                  (t 0)))))))

(defmethod transform ((map linear-map) (object projection))
  "Move the basis that is kept. A multiple of a unitary map takes the
orthocomplement of a range to the orthocomplement of its image."
  (unless (unitary-factor map)
    (hl-error "~S is no multiple of a unitary map, so it has no image of an event." map))
  (%projection (values (%canonical-image map (%basis object)))
               (%complement-p object)))

(defmethod transform ((map linear-map) (object projection-quantum-structure))
  "K R K* / tr(K R K*), for the density matrix R and the map K. The images of the support
span the range of K R K*, so their canonical form is the new support. The trace is the
UNITARY-FACTOR when there is one, and needs inner products otherwise."
  (multiple-value-bind (support change) (%canonical-image map (%support object))
    (let* ((weights (%conjugated change (%weights object)))
           (trace (or (unitary-factor map)
                      (realpart (%trace-of-product weights (inner-products support support))))))
      (when (zerop trace)
        (hl-error "~S takes the state of ~S to 0." map object))
      (values (%with-space (%state-class object) object support (%divided weights trace))
              trace))))

(defmethod transform-in-turn ((maps list) (object projection))
  "Move the basis that is kept, as TRANSFORM does."
  (%check-maps maps object)
  (dolist (map maps)
    (unless (%placed-factor map)
      (hl-error "~S is no multiple of a unitary map, so it has no image of an event." map)))
  (let ((basis (%basis object)))
    (%projection (values (%canonical-image-in-turn (%joined-maps maps (factor-dimensions basis))
                                                   basis))
                 (%complement-p object))))

(defmethod transform-in-turn ((maps list) (object projection-quantum-structure))
  "The density matrix follows each map on the support, and is divided by the UNITARY-FACTOR of
each map that has one. What the others leave of the trace needs inner products once, at the
end."
  (%check-maps maps object)
  (let ((joined (%joined-maps maps (factor-dimensions object)))
        (weights (%weights object))
        (trace 1)
        (all-known-p t))
    (multiple-value-bind (support changes) (%canonical-image-in-turn joined (%support object))
      (loop for map in joined
            for change in changes
            for factor = (unitary-factor map)
            do (when change
                 (setf weights (%conjugated change weights)))
               (if factor
                   (setf trace (* trace factor)
                         weights (%divided weights factor))
                   (setf all-known-p nil)))
      (unless all-known-p
        (let ((left (realpart (%trace-of-product weights (inner-products support support)))))
          (when (zerop left)
            (hl-error "The ~D maps take the state of ~S to 0." (length maps) object))
          (setf trace (* trace left)
                weights (%divided weights left))))
      (values (%with-space (%state-class object) object support weights)
              trace))))

(defmethod conditional-state ((structure projection-quantum-structure) given)
  "X R X / tr(X R), for the projection X = GIVEN, on the basis of X, or for the
complement 1 - P of a span on the support followed by the basis of P."
  (let ((weight (probability structure given)))
    (when (zerop weight)
      (hl-error "~S has probability 0, so nothing is conditional on it." given))
    (let* ((basis (%basis given))
           (support (%support structure))
           (size (basis-size support))
           (components (nth-value 1 (%components structure basis)))
           (scaled (%matrix size size
                            (lambda (i j) (/ (aref (%weights structure) i j) weight)))))
      (if (%complement-p given)
          (%with-state structure (append-bases support basis)
                       (%conjugated (%matrix (+ size (basis-size basis)) size
                                             (lambda (i j)
                                               (cond ((>= i size) (- (aref components (- i size) j)))
                                                     ((= i j) 1)
                                                     (t 0))))
                                    scaled))
          (%with-state structure basis (%conjugated components scaled))))))
