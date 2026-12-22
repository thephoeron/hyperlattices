;;;; projection-hyperlattice/projection.lisp -- projections as elements

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; A projection is kept as a basis of its range, or as a basis of the
;;;; orthocomplement of its range when that is the smaller of the two. At equal
;;;; size it is the range. The basis is in canonical form, so a projection has
;;;; exactly one representation, and the orthocomplement costs next to nothing.
;;;;
;;;; Every function here is written on the generic functions of an encoding, and
;;;; knows nothing of how a basis is stored.

(in-package #:hyperlattices/projection-hyperlattice)

(defclass projection ()
  ((basis :initarg :basis :reader %basis
          :documentation "Canonical basis of the range, or of its orthocomplement.")
   (complement :initarg :complement :reader %complement-p
               :documentation "True when BASIS spans the orthocomplement of the range."))
  (:documentation "A projection on a finite-dimensional complex space: an operator P with
P P = P and P its own conjugate transpose. It stands for its range as well.
Make instances with PROJECTION-ONTO and the operations of a
PROJECTION-HYPERLATTICE, and compare them with EQUAL-ELEMENTS-P."))

(defmethod factor-dimensions ((object projection))
  "Those of its basis."
  (factor-dimensions (%basis object)))

(defun %dimension (object)
  "The dimension of the whole space of OBJECT."
  (reduce #'* (factor-dimensions object)))

(defmethod projection-rank ((projection projection))
  "Count the basis."
  (let ((size (basis-size (%basis projection))))
    (if (%complement-p projection)
        (- (%dimension projection) size)
        size)))

(defmethod print-object ((projection projection) stream)
  "Print the rank and the factors."
  (print-unreadable-object (projection stream :type t)
    (format stream "of rank ~D on ~A"
            (projection-rank projection) (%factors-name (factor-dimensions projection)))))

;;; Linear algebra on bases

(defun %encoding (basis)
  "The name of the encoding of BASIS, which is the name of its class."
  (class-name (class-of basis)))

(defun %null-combinations (first second)
  "The weights, one row for each, of the combinations of the basis FIRST that are
orthogonal to all of SECOND."
  (%null-vectors (inner-products second first)))

(defun %orthogonal-part (first second)
  "A canonical basis of the vectors in the span of FIRST that are orthogonal to
all of SECOND."
  (canonical-form (combine-basis (%null-combinations first second) first)))

(defun %sum (first second)
  "A canonical basis of the span of both."
  (canonical-form (append-bases first second)))

(defun %dependencies (first second)
  "The ways to write a vector of the span of FIRST also in the span of SECOND, as
weights on FIRST. Both are bases, so the null vectors of the matrix of inner
products of all their vectors are the linear dependencies between them."
  (let* ((both (append-bases first second))
         (null (%null-vectors (inner-products both both))))
    (%columns null (loop for j below (basis-size first) collect j))))

(defun %intersection (first second)
  "A canonical basis of the intersection of both spans."
  (canonical-form (combine-basis (%dependencies first second) first)))

(defun %spans-within-p (first second)
  "True when the span of FIRST is inside that of SECOND."
  (and (<= (basis-size first) (basis-size second))
       (= (basis-size first) (array-dimension (%dependencies first second) 0))))

(defun %orthogonal-bases-p (first second)
  "True when every vector of FIRST is orthogonal to every one of SECOND."
  (%zero-matrix-p (inner-products first second)))

(defun %whole-complement (basis)
  "A canonical basis of the orthocomplement of BASIS in the whole space. It lists
every entry, so it is only for a basis with at least half the dimension."
  (let* ((vectors (decode-basis basis))
         (dimension (%dimension basis))
         (rows (make-array (list (length vectors) dimension))))
    (loop for vector in vectors
          for i from 0
          do (loop for x in vector
                   for j from 0
                   do (setf (aref rows i j) (conjugate x))))
    (let ((null (%null-vectors rows)))
      (canonical-form
       (encode-basis (%encoding basis) (factor-dimensions basis)
                     (loop for i below (array-dimension null 0)
                           collect (loop for j below dimension collect (aref null i j))))))))

(defun %projection (basis &optional complement)
  "The projection whose range is the span of the canonical BASIS, or, when
COMPLEMENT is true, the orthocomplement of that span."
  (let ((twice (* 2 (basis-size basis)))
        (dimension (%dimension basis)))
    (if (if complement (>= twice dimension) (> twice dimension))
        (make-instance 'projection :basis (%whole-complement basis) :complement (not complement))
        (make-instance 'projection :basis basis :complement (and complement t)))))

(defun %range-basis (projection)
  "A canonical basis of the range of PROJECTION, whatever its size."
  (if (%complement-p projection)
      (%whole-complement (%basis projection))
      (%basis projection)))

;;; The lattice operations

(defun %perp-of (x)
  "The orthocomplement of the projection X."
  (let ((basis (%basis x)))
    (if (and (not (%complement-p x))
             (= (* 2 (basis-size basis)) (%dimension x)))
        (%projection basis t)
        (make-instance 'projection :basis basis :complement (not (%complement-p x))))))

(defun %meet-of (x y)
  "The intersection of the ranges of X and Y."
  (let ((a (%basis x))
        (b (%basis y)))
    (cond ((and (%complement-p x) (%complement-p y)) (%projection (%sum a b) t))
          ((%complement-p x) (%projection (%orthogonal-part b a)))
          ((%complement-p y) (%projection (%orthogonal-part a b)))
          (t (%projection (%intersection a b))))))

(defun %span-of (x y)
  "The span of the ranges of X and Y."
  (let ((a (%basis x))
        (b (%basis y)))
    (cond ((and (%complement-p x) (%complement-p y)) (%projection (%intersection a b) t))
          ((%complement-p x) (%projection (%orthogonal-part a b) t))
          ((%complement-p y) (%projection (%orthogonal-part b a) t))
          (t (%projection (%sum a b))))))

(defun %below-p (x y)
  "True when the range of X is inside that of Y."
  (let ((a (%basis x))
        (b (%basis y)))
    (cond ((and (%complement-p x) (%complement-p y)) (%spans-within-p b a))
          ;; A range kept by its complement has more than half the dimension.
          ((%complement-p x) nil)
          ((%complement-p y) (%orthogonal-bases-p a b))
          (t (%spans-within-p a b)))))

(defun %same-p (x y)
  "True when X and Y are the same projection."
  (and (eq (%complement-p x) (%complement-p y))
       (basis-equal-p (%basis x) (%basis y))))

;;; Reading a projection

(defmethod projection-basis ((projection projection))
  "Decode a basis of the range."
  (decode-basis (%range-basis projection)))

(defmethod projection-matrix ((projection projection))
  "U G^-1 U* for the basis U of the range or of its complement, with the inner
products G."
  (let* ((basis (%basis projection))
         (vectors (coerce (mapcar (lambda (vector) (coerce vector 'simple-vector))
                                  (decode-basis basis))
                          'simple-vector))
         (count (length vectors))
         (dimension (%dimension projection))
         ;; The columns are the vectors.
         (columns (%matrix dimension count (lambda (i j) (svref (svref vectors j) i))))
         (matrix (%product columns
                           (%solve (inner-products basis basis) (%adjoint columns)))))
    (if (%complement-p projection)
        (%matrix dimension dimension
                 (lambda (i j) (- (if (= i j) 1 0) (aref matrix i j))))
        matrix)))
