;;;; linear-map.lisp -- linear maps, as sums of products of matrices

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; A linear map of a tensor product of spaces to itself is kept as a list of
;;;; terms, and is their sum. A term is a list of conses of the position of a
;;;; factor and a matrix, and is their tensor product, with 1 on every other
;;;; factor. Every linear map is such a sum. One that acts on few factors has few
;;;; terms, however many factors there are.
;;;;
;;;; What a map does to a basis is up to the encoding of the basis, so the methods
;;;; of TRANSFORM-BASIS are with the encodings.

(in-package #:hyperlattices/linear-map)

(defclass linear-map ()
  ((factors :initarg :factors :reader factor-dimensions
            :documentation "List of the dimensions of the factors, from left to right.")
   (terms :initarg :terms :reader linear-map-terms
          :documentation "List of terms, each a list of conses of a position and a matrix.")
   (unitary-factor :documentation "The value of UNITARY-FACTOR, once it was asked for."))
  (:documentation "A linear map of a tensor product of finite-dimensional complex spaces to
itself, with rational and complex rational entries. Make instances with
MAKE-LINEAR-MAP."))

(defmethod print-object ((map linear-map) stream)
  "Print the factors and the number of terms."
  (print-unreadable-object (map stream :type t)
    (format stream "on ~A, ~D term~:P"
            (%factors-name (factor-dimensions map)) (length (linear-map-terms map)))))

;;; Construction

(defun %copied-part (part factors)
  "A copy of PART, a cons of a position in the list FACTORS and a matrix. Signals an
error when it is none."
  (unless (and (consp part) (integerp (car part)) (< -1 (car part) (length factors)))
    (hl-error "~S is no cons of the position of one of ~D factors and a matrix."
              part (length factors)))
  (destructuring-bind (position . matrix) part
    (let ((d (nth position factors)))
      (unless (and (arrayp matrix) (equal (array-dimensions matrix) (list d d)))
        (hl-error "~S is no ~D by ~D matrix, for the factor at ~D." matrix d d position))
      (let ((copy (%matrix d d (lambda (i j) (aref matrix i j)))))
        (%check-numbers (make-array (* d d) :displaced-to copy))
        (cons position copy)))))

(defun %copied-term (term factors)
  "A copy of TERM, a list of parts for different positions in the list FACTORS."
  (unless (proper-list-p term)
    (hl-error "~S is no list of conses of a position and a matrix." term))
  (let* ((parts (mapcar (lambda (part) (%copied-part part factors)) term))
         (positions (mapcar #'car parts)))
    (unless (= (length positions) (length (remove-duplicates positions)))
      (hl-error "~S has two matrices for one factor." term))
    parts))

(defmethod make-linear-map ((factors list) terms)
  "Copy the matrices, so that a later change to one does not reach the map."
  (%check-factors factors)
  (unless (proper-list-p terms)
    (hl-error "~S is no list of terms." terms))
  (make-instance 'linear-map
                 :factors (copy-list factors)
                 :terms (mapcar (lambda (term) (%copied-term term factors)) terms)))

(defmethod make-linear-map ((factors integer) terms)
  "A single factor."
  (make-linear-map (list factors) terms))

;;; Maps that are a multiple of a unitary map
;;;
;;; An operator U on a space with an orthonormal basis e has U* U = c 1 exactly when
;;; U* U sends the sum of e_i (x) e_i to c times itself, with U* U on the first of
;;; each two factors. That sum is a vector with small cuts, and so are its images
;;; when U has few terms. So the matrix of U is never written out.

(defun %adjoint-terms (terms)
  "The terms of the adjoint of the map with TERMS."
  (loop for term in terms
        collect (loop for (position . matrix) in term
                      collect (cons position (%adjoint matrix)))))

(defun %doubled-terms (terms positions)
  "TERMS on the first of two copies of each factor at POSITIONS, with no other factor
left."
  (loop for term in terms
        collect (loop for (place . matrix) in term
                      collect (cons (* 2 (position place positions)) matrix))))

(defun %paired-units (dimensions)
  "The one vector that is the tensor product, over the list DIMENSIONS, of the sums of
e_i (x) e_i."
  (reduce #'tensor-basis
          (mapcar (lambda (d)
                    (encode-basis 'hyperlattices/tensor-train:tensor-train (list d d)
                                  (list (loop for i below d
                                              append (loop for j below d
                                                          collect (if (= i j) 1 0))))))
                  dimensions)))

(defun %norm (basis)
  "The inner product of the one vector of BASIS with itself."
  (aref (inner-products basis basis) 0 0))

(defun %with-small-cuts (basis)
  "The one vector of BASIS, not 0, in an encoding with the least cuts. The canonical
form loses a number, and two inner products give it back."
  (let* ((canonical (canonical-form basis))
         (number (/ (aref (inner-products canonical basis) 0 0) (%norm canonical))))
    (combine-basis (%matrix 1 1 (constantly number)) canonical)))

(defun %unitary-factor (map)
  "The c > 0 with U* U = c 1, for the MAP U, or NIL."
  (let* ((terms (linear-map-terms map))
         (touched (loop for term in terms append (mapcar #'car term)))
         ;; The factors that no term touches make no difference. One has to stay.
         (positions (or (sort (remove-duplicates touched) #'<) '(0)))
         (dimensions (loop for position in positions
                           collect (nth position (factor-dimensions map))))
         (factors (loop for d in dimensions collect d collect d))
         (units (%paired-units dimensions))
         (doubled (%doubled-terms terms positions))
         (image (transform-basis (make-linear-map factors doubled) units))
         (c (/ (%norm image) (%norm units))))
    (when (plusp c)
      (let ((back (transform-basis (make-linear-map factors (%adjoint-terms doubled))
                                   (%with-small-cuts image))))
        (when (zerop (%norm (combine-basis (%matrix 1 2 (lambda (i j)
                                                          (declare (ignore i))
                                                          (if (zerop j) 1 (- c))))
                                           (append-bases back units))))
          c)))))

(defmethod unitary-factor ((map linear-map))
  "Compute it at the first call, and keep it."
  (if (slot-boundp map 'unitary-factor)
      (slot-value map 'unitary-factor)
      (setf (slot-value map 'unitary-factor) (%unitary-factor map))))
