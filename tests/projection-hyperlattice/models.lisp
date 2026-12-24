;;;; tests/projection-hyperlattice/models.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/projection-hyperlattice-test)

;;; The tests of projection hyperlattices.  The reference is linear algebra on
;;; lists, written here without the library's matrices or tensor trains: a
;;; subspace is the reduced row echelon form of a basis, as a list of rows, so
;;; two subspaces are the same exactly when their lists are EQUAL.

(defsuite all :parent hyperlattices-test:all
  :documentation "The tests of projection hyperlattices and their encodings.")
(defsuite known-answers :parent all
  :documentation "Fixed examples, worked by hand.")
(defsuite roadmap-checks :parent all
  :documentation "The checks of ROADMAP.md, milestone 1.6.0.")
(defsuite hardening :parent all
  :documentation "Malformed input and refusals.")

;;; Subspaces

(defun row-echelon (rows width)
  "The reduced row echelon form of ROWS, lists of WIDTH numbers, without zeros."
  (let ((rows (copy-list rows))
        (done '()))
    (dotimes (c width done)
      (let ((pivot (find-if-not (lambda (row) (zerop (nth c row))) rows)))
        (when pivot
          (let ((lead (mapcar (lambda (x) (/ x (nth c pivot))) pivot)))
            (flet ((clear (row)
                     (let ((factor (nth c row)))
                       (mapcar (lambda (x y) (- x (* factor y))) row lead))))
              (setf rows (mapcar #'clear (remove pivot rows :test #'eq))
                    done (append (mapcar #'clear done) (list lead))))))))))

(defun scalar-product (u v)
  "The inner product of the lists U and V, conjugate linear in U."
  (loop for a in u
        for b in v
        sum (* (conjugate a) b)))

(defun space-perp (x width)
  "The orthocomplement of the subspace X: one row for each column with no pivot."
  (let ((pivots (mapcar (lambda (row) (position-if-not #'zerop row)) x)))
    (row-echelon (loop for free below width
                       unless (member free pivots)
                         collect (loop for j below width
                                       for i = (position j pivots)
                                       collect (cond (i (- (conjugate (nth free (nth i x)))))
                                                     ((= j free) 1)
                                                     (t 0))))
                 width)))

(defun space-span (x y width)
  "The span of the subspaces X and Y."
  (row-echelon (append x y) width))

(defun space-meet (x y width)
  "The intersection of the subspaces X and Y."
  (space-perp (space-span (space-perp x width) (space-perp y width) width) width))

(defun in-space-join-p (z x y width)
  "True when any two of the subspaces X, Y and Z have the same span."
  (let ((w (space-span x y width)))
    (and (equal w (space-span x z width))
         (equal w (space-span y z width)))))

(defun space-projector (x width)
  "The projector on the subspace X, a sum over an orthogonal basis."
  (let ((basis '()))
    (dolist (v x)
      (dolist (b basis)
        (let ((factor (/ (scalar-product b v) (scalar-product b b))))
          (setf v (mapcar (lambda (p q) (- p (* factor q))) v b))))
      (push v basis))
    (sum-of (cons (make-array (list width width) :initial-element 0)
                  (mapcar #'projector-on basis)))))

(defun matrix-equal-p (a b)
  "True when the matrices A and B have equal numbers."
  (and (equal (array-dimensions a) (array-dimensions b))
       (every #'= (make-array (array-total-size a) :displaced-to a)
              (make-array (array-total-size b) :displaced-to b))))

(defun matrix-of-rows (rows width)
  "The matrix with the list of lists ROWS, each of length WIDTH, which may be 0.
Filled one by one: ABCL's MAKE-ARRAY refuses :INITIAL-CONTENTS with no columns."
  (let ((matrix (make-array (list (length rows) width))))
    (loop for row in rows
          for i from 0
          do (loop for x in row
                   for j from 0
                   do (setf (aref matrix i j) x)))
    matrix))

;;; Drawn systems

(defparameter *factorizations*
  '((1) (2) (3) (4) (2 2) (1 3) (3 2) (2 2 2) (2 1 3) (2 2 2 2))
  "Lists of the dimensions of the factors of small systems.")

(defun drawn-number (prng size)
  "A Gaussian integer with parts from -SIZE to SIZE, real half of the time."
  (flet ((part () (- (prng-below prng (1+ (* 2 size))) size)))
    (complex (part) (if (zerop (prng-below prng 2)) (part) 0))))

(defun drawn-vector (prng width size)
  "A list of WIDTH drawn numbers, some of them 0."
  (loop repeat width
        collect (if (zerop (prng-below prng 3)) 0 (drawn-number prng size))))

(defun drawn-combination (prng vectors width)
  "A sum of VECTORS with small weights."
  (reduce (lambda (u v) (mapcar #'+ u v))
          (mapcar (lambda (v) (let ((c (drawn-number prng 1))) (mapcar (lambda (x) (* c x)) v)))
                  vectors)
          :initial-value (make-list width :initial-element 0)))

(defun related-spaces (prng width count)
  "COUNT lists of vectors. Each takes some of a few common vectors, their sums and
new ones, so that meets, orders and orthogonal pairs occur."
  (let* ((common (append (loop repeat 3 collect (drawn-vector prng width 1))
                         (loop repeat 2
                               for j = (prng-below prng width)
                               collect (loop for k below width collect (if (= j k) 1 0)))))
         (sums (loop repeat 3 collect (drawn-combination prng common width)))
         (spaces '()))
    (loop repeat count
          do (let ((space (loop for v in (append common sums)
                                when (zerop (prng-below prng 4)) collect v)))
               (when (zerop (prng-below prng 4))
                 (push (drawn-vector prng width 2) space))
               (when (zerop (prng-below prng 3))
                 (setf space (space-perp (row-echelon space width) width)))
               (push space spaces)))
    spaces))

(defun systems (count &key (max-dimension 8))
  "Lists of factors, their product, and COUNT lists of vectors."
  (let ((choices (remove-if (lambda (factors) (< max-dimension (reduce #'* factors)))
                            *factorizations*)))
    (make-generator (lambda (prng)
                      (let* ((factors (nth (prng-below prng (length choices)) choices))
                             (width (reduce #'* factors)))
                        (list factors width (related-spaces prng width count))))
                    "related subspaces of small systems")))

(defun encodings ()
  "The names of the encodings of the library."
  (one-of '(tensor-train flat-basis)))

(defun drawn-in-join (prng x y width)
  "A subspace in the superposition join of the subspaces X and Y: sums of the
rows of their span until one fits. The span itself always does."
  (let ((w (space-span x y width)))
    (or (loop repeat 12
              for z = (row-echelon (loop repeat (prng-below prng (1+ (length w)))
                                         collect (drawn-combination prng w width))
                                   width)
              when (in-space-join-p z x y width) return z)
        w)))

;;; Reading the library

(defun range-of (projection)
  "The range of PROJECTION as a subspace of the model."
  (row-echelon (projection-basis projection)
               (reduce #'* (factor-dimensions projection))))

(defun qubits (count vector)
  "The vector of COUNT qubits that all have VECTOR."
  (product-vector (make-projection-hyperlattice (make-list count :initial-element 2))
                  (make-list count :initial-element vector)))

(defun octets-of (write)
  "The list of the octets that WRITE sends to the function it is called with."
  (let ((octets '()))
    (funcall write (lambda (octet) (push octet octets)))
    (nreverse octets)))

(defun source-of (octets)
  "A function that returns the next of OCTETS at each call, and then 0."
  (lambda () (or (pop octets) 0)))
