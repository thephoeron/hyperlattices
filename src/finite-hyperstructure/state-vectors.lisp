;;;; finite-hyperstructure/state-vectors.lisp -- a functional of two elements as vectors

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; A decoherence functional D on N elements is a matrix. When its rank is r, it
;;;; is kept as a vector v(x) of r numbers for each element and one matrix W of
;;;; size r, with D(x, y) = v(x) W v(y)*, where * is the conjugate transpose. A
;;;; projection-valued state is kept in the same way, see
;;;; projection-hyperlattice/. Let S be the pivot columns of the reduced row
;;;; echelon form R of D. Then D = D[., S] R, and when D is Hermitian its rows S
;;;; are D[S, S] R and its columns S are their conjugate transpose, so
;;;; D = R* D[S, S] R. This gives v and W with no equations to solve.

(in-package #:hyperlattices/state-vectors)

(defclass state-vectors ()
  ((vectors :initarg :vectors :reader state-rows
            :documentation "Matrix; row I is v(I).")
   (weights :initarg :weights :reader state-weights
            :documentation "The matrix W."))
  (:documentation "A functional D(i, j) = v(i) W v(j)* on the indices of a finite carrier."))

(defun make-state-vectors (n entries)
  "The STATE-VECTORS of the N by N matrix whose entries, row by row, are in the
simple vector ENTRIES."
  (let ((d (%matrix n n (lambda (i j) (svref entries (+ (* i n) j))))))
    (multiple-value-bind (echelon pivots) (%echelon d)
      (let* ((places (coerce pivots 'simple-vector))
             (rank (length places)))
        (if (dotimes (i n t)
              (unless (loop for j from i below n
                            always (= (aref d i j) (conjugate (aref d j i))))
                (return nil)))
            (make-instance 'state-vectors
                           :vectors (%adjoint echelon)
                           :weights (%matrix rank rank
                                             (lambda (a b)
                                               (aref d (svref places a) (svref places b)))))
            ;; Not Hermitian, so no valid functional, but one can be made with no
            ;; check. The first half of v(i) is row i of D[., S], and the second
            ;; the conjugate of column i of the echelon form.
            (make-instance 'state-vectors
                           :vectors (%matrix n (* 2 rank)
                                             (lambda (i a)
                                               (if (< a rank)
                                                   (aref d i (svref places a))
                                                   (conjugate (aref echelon (- a rank) i)))))
                           :weights (%matrix (* 2 rank) (* 2 rank)
                                             (lambda (a b) (if (= (+ a rank) b) 1 0)))))))))

(defun state-value (states i j)
  "D(I, J) of STATES."
  (let* ((vectors (state-rows states))
         (weights (state-weights states))
         (rank (array-dimension weights 0))
         (sum 0))
    (dotimes (a rank sum)
      (let ((x (aref vectors i a)))
        (unless (eql x 0)
          (dotimes (b rank)
            (let ((y (aref vectors j b))
                  (w (aref weights a b)))
              (unless (or (eql y 0) (eql w 0))
                (incf sum (* x w (conjugate y)))))))))))

(defun state-entries (states)
  "Simple vector of the values D(i, j) of STATES, row by row, for a loop over all of
them."
  (let* ((vectors (state-rows states))
         (n (array-dimension vectors 0))
         (matrix (%product (%product vectors (state-weights states)) (%adjoint vectors)))
         (entries (make-array (* n n))))
    (dotimes (k (* n n) entries)
      (setf (svref entries k) (row-major-aref matrix k)))))
