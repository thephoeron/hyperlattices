;;;; matrices.lisp -- exact matrices over the complex rationals

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; A matrix is a two-dimensional array of rationals and complex rationals.
;;;; Everything here is exact, and nothing here is part of the API.

(in-package #:hyperlattices/matrices)

(defun %matrix (rows columns function)
  "The ROWS by COLUMNS matrix of the values of FUNCTION on a row and a column."
  (let ((matrix (make-array (list rows columns))))
    (dotimes (i rows matrix)
      (dotimes (j columns)
        (setf (aref matrix i j) (funcall function i j))))))


(defun %product (a b)
  "The matrix product A B."
  (let ((inner (array-dimension b 0)))
    (%matrix (array-dimension a 0) (array-dimension b 1)
             (lambda (i j)
               (let ((sum 0))
                 (dotimes (k inner sum)
                   (let ((x (aref a i k)))
                     (unless (eql x 0)
                       (incf sum (* x (aref b k j)))))))))))

(defun %adjoint (a)
  "The conjugate transpose of A."
  (%matrix (array-dimension a 1) (array-dimension a 0)
           (lambda (i j) (conjugate (aref a j i)))))

(defun %columns (matrix columns)
  "The submatrix of MATRIX on the list COLUMNS."
  (let ((columns (coerce columns 'simple-vector)))
    (%matrix (array-dimension matrix 0) (length columns)
             (lambda (i j) (aref matrix i (svref columns j))))))

(defun %zero-matrix-p (matrix)
  "True when every entry of MATRIX is 0."
  (dotimes (k (array-total-size matrix) t)
    (unless (zerop (row-major-aref matrix k))
      (return nil))))

(defun %echelon (matrix)
  "The reduced row echelon form of MATRIX without its zero rows, and the list of
its pivot columns. It depends only on the space that the rows span."
  (let* ((width (array-dimension matrix 1))
         (rows (loop for i below (array-dimension matrix 0)
                     collect (let ((row (make-array width)))
                               (dotimes (j width row)
                                 (setf (svref row j) (aref matrix i j))))))
         (done '())
         (pivots '()))
    (dotimes (column width)
      (when (null rows)
        (return))
      (let ((pivot (find-if-not (lambda (row) (zerop (svref row column))) rows)))
        (when pivot
          (let ((lead (svref pivot column)))
            (unless (eql lead 1)
              (loop for j from column below width
                    do (setf (svref pivot j) (/ (svref pivot j) lead)))))
          (setf rows (remove pivot rows :test #'eq))
          (flet ((clear (row)
                   (let ((factor (svref row column)))
                     (unless (zerop factor)
                       (loop for j from column below width
                             for x = (svref pivot j)
                             unless (eql x 0)
                               do (decf (svref row j) (* factor x)))))))
            (mapc #'clear rows)
            (mapc #'clear done))
          (push pivot done)
          (push column pivots))))
    (let ((basis (coerce (nreverse done) 'simple-vector)))
      (values (%matrix (length basis) width (lambda (i j) (svref (svref basis i) j)))
              (nreverse pivots)))))

(defun %null-vectors (matrix)
  "A basis of the row vectors v with sum over j of MATRIX[i, j] v[j] = 0 for
every row i, as the rows of a matrix."
  (multiple-value-bind (echelon pivots) (%echelon matrix)
    (let* ((width (array-dimension matrix 1))
           (free (coerce (loop for j below width unless (member j pivots) collect j)
                         'simple-vector)))
      (%matrix (length free) width
               (lambda (i j)
                 (let ((pivot (position j pivots)))
                   (cond (pivot (- (aref echelon pivot (svref free i))))
                         ((= j (svref free i)) 1)
                         (t 0))))))))

(defun %solve (matrix right)
  "The matrix X with MATRIX X = RIGHT, for an invertible MATRIX."
  (let* ((n (array-dimension matrix 0))
         (echelon (%echelon (%matrix n (+ n (array-dimension right 1))
                                     (lambda (i j)
                                       (if (< j n)
                                           (aref matrix i j)
                                           (aref right i (- j n))))))))
    (%matrix n (array-dimension right 1)
             (lambda (i j) (aref echelon i (+ n j))))))
