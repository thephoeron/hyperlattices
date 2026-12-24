;;;; root-two-matrices.lisp -- exact matrices with the root of 2

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; A matrix P + Q r, for the positive root r of 2, is kept as the two matrices P and Q of
;;;; complex rationals, so that its products are those of HYPERLATTICES/MATRICES. As with the
;;;; numbers, it is the array P itself when Q is 0, and every function here takes both kinds.
;;;; Nothing here is part of the API.
;;;;
;;;; Let w = (1 + i) r / 2, an eighth root of unity, so that w w = i and r = (1 - i) w. The
;;;; number a + b w, for complex rationals a and b, is kept as the vector (a, b), and w times it
;;;; is W (a, b) for the matrix W = ((0 i) (1 0)). So a matrix P + Q r = P + (1 - i) Q w acts on
;;;; such pairs as the unfolded matrix P (x) 1 + (1 - i) Q (x) W, and a linear system is solved,
;;;; and an echelon form found, by that of the unfolded one.

(in-package #:hyperlattices/root-two-matrices)

(defclass root-two-matrix ()
  ((rational-part :initarg :rational-part :reader %rational-part
                  :documentation "The matrix P.")
   (root-part :initarg :root-part :reader %root-part
              :documentation "The matrix Q, of the same size, which is not 0."))
  (:documentation "The matrix P + Q r, for the positive root r of 2."))

(defmethod %rational-part ((matrix array))
  "The array itself."
  matrix)

(defmethod %root-part ((matrix array))
  "NIL stands for 0."
  nil)

(defun %root-two-matrix (rational-part root-part)
  "The matrix RATIONAL-PART + ROOT-PART times the root of 2. ROOT-PART may be NIL, for 0."
  (if (or (null root-part) (%zero-matrix-p root-part))
      rational-part
      (make-instance 'root-two-matrix :rational-part rational-part :root-part root-part)))

(defun %row-count (matrix)
  "The number of rows of MATRIX."
  (array-dimension (%rational-part matrix) 0))

(defun %column-count (matrix)
  "The number of columns of MATRIX."
  (array-dimension (%rational-part matrix) 1))

(defun %entry (matrix i j)
  "The number in row I and column J of MATRIX."
  (let ((q (%root-part matrix)))
    (if q
        (make-root-two-number (aref (%rational-part matrix) i j) (aref q i j))
        (aref (%rational-part matrix) i j))))

(defun %matrix-of-numbers (rows columns function)
  "The ROWS by COLUMNS matrix of the values of FUNCTION, exact numbers, on a row and a column."
  (let ((p (make-array (list rows columns)))
        (q (make-array (list rows columns))))
    (dotimes (i rows)
      (dotimes (j columns)
        (let ((x (funcall function i j)))
          (setf (aref p i j) (exact-rational-part x)
                (aref q i j) (exact-root-part x)))))
    (%root-two-matrix p q)))

(defun %array-of-numbers (matrix)
  "MATRIX as an array of exact numbers."
  (if (%root-part matrix)
      (%matrix (%row-count matrix) (%column-count matrix) (lambda (i j) (%entry matrix i j)))
      matrix))

;;; Products

(defun %entrywise (function a b)
  "The matrix of the values of FUNCTION on the entries of A and B at each place, for two arrays of
one size. One of them may be NIL, which stands for 0."
  (let ((given (or a b)))
    (%matrix (array-dimension given 0) (array-dimension given 1)
             (lambda (i j)
               (funcall function (if a (aref a i j) 0) (if b (aref b i j) 0))))))

(defun %product-or-nil (a b)
  "The product of two arrays, or NIL when one of them is NIL."
  (and a b (%product a b)))

(defun %root-two-product (a b)
  "The matrix product A B."
  (let ((p (%rational-part a))
        (q (%root-part a))
        (s (%rational-part b))
        (u (%root-part b)))
    (if (or q u)
        (%root-two-matrix (%entrywise (lambda (x y) (+ x (* 2 y)))
                                      (%product p s) (%product-or-nil q u))
                          (%entrywise #'+ (%product-or-nil p u) (%product-or-nil q s)))
        (%product p s))))

(defun %root-two-adjoint (a)
  "The conjugate transpose of A."
  (%root-two-matrix (%adjoint (%rational-part a))
                    (and (%root-part a) (%adjoint (%root-part a)))))

(defun %with-each-part (function a)
  "The matrix P' + Q' r for the values P' and Q' of FUNCTION, which is linear and returns a fresh
array, on the parts of A = P + Q r."
  (%root-two-matrix (funcall function (%rational-part a))
                    (and (%root-part a) (funcall function (%root-part a)))))

(defun %transposed (a)
  "The transpose of A."
  (%with-each-part (lambda (array)
                     (%matrix (array-dimension array 1) (array-dimension array 0)
                              (lambda (i j) (aref array j i))))
                   a))

(defun %root-two-conjugated (matrix weights)
  "MATRIX times WEIGHTS times the conjugate transpose of MATRIX."
  (%root-two-product matrix (%root-two-product weights (%root-two-adjoint matrix))))

(defun %root-two-scaled (matrix number)
  "MATRIX times the exact NUMBER, or MATRIX itself when that is 1."
  (if (eql number 1)
      matrix
      (let ((s (exact-rational-part number))
            (u (exact-root-part number)))
        (%root-two-matrix (%entrywise (lambda (p q) (+ (* s p) (* 2 u q)))
                                      (%rational-part matrix) (%root-part matrix))
                          (%entrywise (lambda (p q) (+ (* u p) (* s q)))
                                      (%rational-part matrix) (%root-part matrix))))))

(defun %root-two-kronecker (a b)
  "The matrix with A[i, j] B[k, l] in row (i, k) and column (j, l)."
  (let ((rows (%row-count b))
        (columns (%column-count b)))
    (%matrix-of-numbers (* rows (%row-count a)) (* columns (%column-count a))
                        (lambda (row column)
                          (multiple-value-bind (i k) (floor row rows)
                            (multiple-value-bind (j l) (floor column columns)
                              (exact-product (%entry a i j) (%entry b k l))))))))

(defun %root-two-trace (a b)
  "The trace of A B, for an M by N matrix A and an N by M matrix B."
  (flet ((trace-of (a b)
           (let ((sum 0))
             (when (and a b)
               (dotimes (i (array-dimension a 0))
                 (dotimes (k (array-dimension a 1))
                   (setf sum (%plus-product sum (aref a i k) (aref b k i))))))
             sum)))
    (let ((p (%rational-part a))
          (q (%root-part a))
          (s (%rational-part b))
          (u (%root-part b)))
      (make-root-two-number (+ (trace-of p s) (* 2 (trace-of q u)))
                            (+ (trace-of p u) (trace-of q s))))))

(defun %real-number (number)
  "The real part of the exact NUMBER."
  (make-root-two-number (realpart (exact-rational-part number))
                        (realpart (exact-root-part number))))

;;; Linear systems

(defun %unfolded (matrix &optional (columns 2))
  "The matrix P (x) 1 + (1 - i) Q (x) W, for MATRIX = P + Q r, that acts on pairs as above. With
COLUMNS 1, only the first of the two columns that each column of MATRIX gives."
  (let ((p (%rational-part matrix))
        (q (%root-part matrix)))
    (%matrix (* 2 (%row-count matrix)) (* columns (%column-count matrix))
             (lambda (row column)
               (multiple-value-bind (i a) (floor row 2)
                 (multiple-value-bind (j b) (floor column columns)
                   (cond ((= a b) (aref p i j))
                         ((null q) 0)
                         ((= a 1) (* #C(1 -1) (aref q i j)))
                         (t (* #C(1 1) (aref q i j))))))))))

(defun %folded (rows columns function)
  "The ROWS by COLUMNS matrix whose entry in row i and column j is a + b w for the two values of
FUNCTION on i and j."
  (%matrix-of-numbers rows columns
                      (lambda (i j)
                        (multiple-value-bind (a b) (funcall function i j)
                          (make-root-two-number a (* #C(1/2 1/2) b))))))

(defun %root-two-solve (matrix right)
  "The matrix X with MATRIX X = RIGHT, for an invertible MATRIX."
  (if (or (%root-part matrix) (%root-part right))
      (let ((pairs (%solve (%unfolded matrix) (%unfolded right 1))))
        (%folded (%row-count matrix) (%column-count right)
                 (lambda (i j) (values (aref pairs (* 2 i) j) (aref pairs (1+ (* 2 i)) j)))))
      (%solve matrix right)))

(defun %root-two-echelon (matrix)
  "The reduced row echelon form of MATRIX without its zero rows, and the list of its pivot
columns."
  (if (%root-part matrix)
      ;; The unfolded echelon form of MATRIX is the echelon form of the unfolded MATRIX, since it is
      ;; in that form and spans the same rows.
      (multiple-value-bind (echelon pivots) (%echelon (%unfolded matrix))
        (values (%folded (floor (length pivots) 2) (%column-count matrix)
                         (lambda (i j)
                           (values (aref echelon (* 2 i) (* 2 j))
                                   (aref echelon (1+ (* 2 i)) (* 2 j)))))
                (loop for pivot in pivots
                      when (evenp pivot) collect (floor pivot 2))))
      (%echelon matrix)))

(defun %root-two-part (matrix rows columns)
  "The submatrix of MATRIX on the lists ROWS, or T for all of them, and COLUMNS."
  (flet ((part (array)
           (let ((chosen (%columns array columns)))
             (if (eq rows t)
                 chosen
                 (let ((rows (coerce rows 'simple-vector)))
                   (%matrix (length rows) (length columns)
                            (lambda (i j) (aref chosen (svref rows i) j))))))))
    (%root-two-matrix (part (%rational-part matrix))
                      (and (%root-part matrix) (part (%root-part matrix))))))

(defun %negative-direction-p (matrix)
  "True when the Hermitian MATRIX has a negative eigenvalue, by elimination: a pivot is not
negative, and where it is 0 all of its row is."
  (let* ((size (%row-count matrix))
         (rows (%array-of-numbers matrix))
         (left (%matrix size size (lambda (i j) (aref rows i j)))))
    (dotimes (k size nil)
      (let* ((pivot (aref left k k))
             (sign (exact-sign pivot)))
        (cond ((minusp sign) (return t))
              ((zerop sign)
               (unless (loop for j from k below size always (exact-equal-p 0 (aref left k j)))
                 (return t)))
              (t (loop for i from (1+ k) below size
                       for factor = (exact-quotient (aref left i k) pivot)
                       do (loop for j from k below size
                                do (setf (aref left i j)
                                         (exact-difference (aref left i j)
                                                           (exact-product factor
                                                                          (aref left k j))))))))))))

(defun %jointly-primitive (matrix)
  "MATRIX times the positive rational that makes the entries of both its parts whole with no
common divisor."
  (let ((p (%rational-part matrix))
        (q (%root-part matrix))
        (width (%column-count matrix)))
    (if q
        (let ((both (%primitive (%matrix (%row-count matrix) (* 2 width)
                                         (lambda (i j)
                                           (if (< j width) (aref p i j) (aref q i (- j width))))))))
          (%root-two-matrix (%columns both (loop for j below width collect j))
                            (%columns both (loop for j from width below (* 2 width) collect j))))
        (%primitive p))))
