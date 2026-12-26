;;;; matrices.lisp -- exact matrices over the complex rationals

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; A matrix is a two-dimensional array of rationals and complex rationals.
;;;; Everything here is exact, and nothing here is part of the API.

(in-package #:hyperlattices/matrices)

(deftype exact-matrix ()
  "An array of the type that %MATRIX makes."
  '(simple-array t (* *)))

(deftype matrix-size ()
  "A number of rows, columns or entries. The bound makes sums and products of two of them
small integers where these have 60 bits."
  '(unsigned-byte 30))

(defun %matrix (rows columns function)
  "The ROWS by COLUMNS matrix of the values of FUNCTION on a row and a column."
  (let ((matrix (make-array (list rows columns))))
    (dotimes (i rows matrix)
      (dotimes (j columns)
        (setf (aref matrix i j) (funcall function i j))))))

(defun %exact-matrix (array)
  "The two-dimensional ARRAY, or a copy of it when it has another type than EXACT-MATRIX."
  (if (typep array 'exact-matrix)
      array
      (%matrix (array-dimension array 0) (array-dimension array 1)
               (lambda (i j) (aref array i j)))))

;;; Whole numbers
;;;
;;; A sum of fractions is brought to lowest terms after each addition. So a product and an
;;; elimination first multiply each row by its common denominator, work with integers and
;;; Gaussian integers, and make each entry a fraction once, at the end. Where nothing is added
;;; they leave the fractions alone, since a common denominator can then only cost time.

(declaim (inline %plus-product))
(defun %plus-product (sum x y)
  "SUM + X Y, where 0 and 1 are frequent."
  (cond ((or (eql x 0) (eql y 0)) sum)
        ((eql x 1) (if (eql sum 0) y (+ sum y)))
        ((eql sum 0) (* x y))
        (t (+ sum (* x y)))))

(defun %whole-number-p (x)
  "True for an integer or a Gaussian integer."
  (or (integerp x)
      (and (complexp x) (integerp (realpart x)) (integerp (imagpart x)))))

(defun %whole-matrix-p (matrix)
  "True when every entry of MATRIX is an integer or a Gaussian integer."
  (declare (type exact-matrix matrix))
  (dotimes (k (array-total-size matrix) t)
    (unless (%whole-number-p (row-major-aref matrix k))
      (return nil))))

(defun %common-denominator (x)
  "The least positive integer that makes the number X whole. Signals an error for a number
that is not exact."
  (etypecase x
    (rational (denominator x))
    ((complex rational)
     (lcm (denominator (realpart x)) (denominator (imagpart x))))))

(defun %whole-rows (matrix)
  "MATRIX with each row times its least common denominator, and the vector of these."
  (declare (type exact-matrix matrix))
  (let* ((rows (array-dimension matrix 0))
         (columns (array-dimension matrix 1))
         (whole (make-array (list rows columns)))
         (denominators (make-array rows)))
    (dotimes (i rows (values whole denominators))
      (let ((d 1))
        (dotimes (j columns)
          (let ((x (aref matrix i j)))
            (unless (integerp x)
              (setf d (lcm d (%common-denominator x))))))
        (setf (svref denominators i) d)
        (dotimes (j columns)
          (let ((x (aref matrix i j)))
            (setf (aref whole i j) (if (or (eql d 1) (eql x 0)) x (* d x)))))))))

(defun %one-denominator (matrix)
  "MATRIX times the least common denominator of all its entries, and that."
  (multiple-value-bind (whole denominators) (%whole-rows matrix)
    (declare (type exact-matrix whole) (type simple-vector denominators))
    (let ((common (reduce #'lcm denominators :initial-value 1)))
      (dotimes (i (array-dimension whole 0) (values whole common))
        (let ((factor (/ common (svref denominators i))))
          (unless (eql factor 1)
            (dotimes (j (array-dimension whole 1))
              (setf (aref whole i j) (* factor (aref whole i j))))))))))

(defun %primitive (matrix)
  "MATRIX times the positive number that makes its entries whole with no common divisor."
  (let* ((whole (%one-denominator matrix))
         (size (array-total-size whole))
         (content (%content (replace (make-array size) (make-array size :displaced-to whole)) 0)))
    (unless (<= content 1)
      (dotimes (k size)
        (setf (row-major-aref whole k) (/ (row-major-aref whole k) content))))
    whole))

;;; Products

(defun %plain-product (a b blocks)
  "%PRODUCT, with no look at denominators."
  (declare (type exact-matrix a b) (type matrix-size blocks))
  (let* ((rows (array-dimension a 0))
         (inner (array-dimension b 0))
         (columns (array-dimension b 1))
         (product (make-array (list rows (* blocks columns)) :initial-element 0)))
    (declare (type matrix-size rows inner columns))
    (dotimes (i rows product)
      (dotimes (block blocks)
        (let ((from (* block inner))
              (to (* block columns)))
          (declare (type matrix-size from to))
          (dotimes (k inner)
            (let ((x (aref a i (+ from k))))
              (unless (eql x 0)
                (dotimes (j columns)
                  (setf (aref product i (+ to j))
                        (%plus-product (aref product i (+ to j)) x (aref b k j))))))))))))

(defun %product (a b &optional (blocks 1))
  "The matrix product A B. With BLOCKS, the columns of A are that many blocks next to each
other, and each block is multiplied by B."
  (let ((a (%exact-matrix a))
        (b (%exact-matrix b)))
    (if (or (= 1 (array-dimension b 0)) ; Nothing is added.
            (and (%whole-matrix-p a) (%whole-matrix-p b)))
        (%plain-product a b blocks)
        (multiple-value-bind (a denominators) (%whole-rows a)
          (declare (type simple-vector denominators))
          (multiple-value-bind (b common) (%one-denominator b)
            (let ((product (%plain-product a b blocks)))
              (declare (type exact-matrix product))
              (dotimes (i (array-dimension product 0) product)
                (let ((d (* common (svref denominators i))))
                  (dotimes (j (array-dimension product 1))
                    (let ((x (aref product i j)))
                      (unless (eql x 0)
                        (setf (aref product i j) (/ x d)))))))))))))

(defun %adjoint (a)
  "The conjugate transpose of A."
  (%matrix (array-dimension a 1) (array-dimension a 0)
           (lambda (i j) (conjugate (aref a j i)))))

(defun %columns (matrix columns)
  "The submatrix of MATRIX on the list COLUMNS."
  (let* ((matrix (%exact-matrix matrix))
         (rows (array-dimension matrix 0))
         (part (make-array (list rows (length columns)))))
    (declare (type exact-matrix matrix))
    (loop for column of-type matrix-size in columns
          for j of-type matrix-size from 0
          do (dotimes (i rows)
               (setf (aref part i j) (aref matrix i column))))
    part))

(defun %zero-matrix-p (matrix)
  "True when every entry of MATRIX is 0."
  (dotimes (k (array-total-size matrix) t)
    (unless (zerop (row-major-aref matrix k))
      (return nil))))

;;; The reduced row echelon form

(defun %echelon-p (matrix)
  "True when MATRIX is in reduced row echelon form without zero rows, and as a second value
the list of its pivot columns."
  (declare (type exact-matrix matrix))
  (let ((rows (array-dimension matrix 0))
        (columns (array-dimension matrix 1))
        (pivots '())
        (next 0))
    (declare (type matrix-size next))
    (dotimes (i rows (values t (nreverse pivots)))
      (let ((pivot (loop for j of-type matrix-size from 0 below columns
                         unless (eql (aref matrix i j) 0) return j)))
        (unless (and pivot
                     (>= pivot next)
                     (eql (aref matrix i pivot) 1)
                     (dotimes (k rows t)
                       (unless (or (= i k) (eql (aref matrix k pivot) 0))
                         (return nil))))
          (return (values nil '())))
        (push pivot pivots)
        (setf next (1+ pivot))))))

(defun %content (row from)
  "The greatest integer that divides the whole numbers of the vector ROW from the place FROM
on, or 0 when all of them are 0."
  (declare (type simple-vector row) (type matrix-size from))
  (let ((content 0))
    (loop for j of-type matrix-size from from below (length row)
          for x = (svref row j)
          until (eql content 1)
          unless (eql x 0)
            do (setf content (gcd content (realpart x) (imagpart x))))
    content))

(defun %nreduce-row (row from)
  "Divide the whole numbers of the vector ROW from the place FROM on by their content."
  (declare (type simple-vector row) (type matrix-size from))
  (let ((content (%content row from)))
    (unless (<= content 1)
      (loop for j of-type matrix-size from from below (length row)
            for x = (svref row j)
            unless (eql x 0)
              do (setf (svref row j)
                       (if (complexp x)
                           (complex (values (truncate (realpart x) content))
                                    (values (truncate (imagpart x) content)))
                           (values (truncate x content))))))
    row))

(defun %nclear-entry (row pivot column from)
  "Make entry COLUMN of the vector ROW 0 with a multiple of the vector PIVOT, whose entry
there is an integer. Both have whole numbers, and 0 in both before the place FROM."
  (declare (type simple-vector row pivot) (type matrix-size column from))
  (let ((factor (svref row column))
        (lead (svref pivot column)))
    (unless (eql factor 0)
      (let* ((common (gcd lead (realpart factor) (imagpart factor)))
             (times (/ lead common))
             (minus (- (/ factor common))))
        (loop for j of-type matrix-size from from below (length row)
              for x = (svref row j)
              do (setf (svref row j)
                       (%plus-product (if (or (eql times 1) (eql x 0)) x (* times x))
                                      minus (svref pivot j))))
        (unless (eql times 1)
          (%nreduce-row row from))))
    row))

(defun %row-vectors (matrix)
  "The rows of MATRIX, each times a number that makes it whole with content 1, as a vector of
vectors."
  (let* ((whole (%whole-rows matrix))
         (width (array-dimension whole 1))
         (rows (make-array (array-dimension whole 0))))
    (declare (type exact-matrix whole))
    (dotimes (i (length rows) rows)
      (let ((row (make-array width)))
        (dotimes (j width)
          (setf (svref row j) (aref whole i j)))
        (setf (svref rows i) (%nreduce-row row 0))))))

(defun %matrix-of-rows (rows pivots width)
  "The matrix with the first of the vectors ROWS, one for each of the list PIVOTS, divided by
their entries at PIVOTS."
  (declare (type simple-vector rows))
  (let ((matrix (make-array (list (length pivots) width))))
    (loop for pivot of-type matrix-size in pivots
          for i of-type matrix-size from 0
          do (let* ((row (svref rows i))
                    (lead (svref row pivot)))
               (declare (type simple-vector row))
               (dotimes (j width)
                 (let ((x (svref row j)))
                   (setf (aref matrix i j)
                         (if (or (eql x 0) (eql lead 1)) x (/ x lead)))))))
    matrix))

(defun %eliminated (matrix)
  "%ECHELON by elimination on whole rows."
  (declare (type exact-matrix matrix))
  (let* ((width (array-dimension matrix 1))
         (rows (%row-vectors matrix))
         (height (length rows))
         (done 0)
         (pivots '()))
    (declare (type simple-vector rows) (type matrix-size width height done))
    (dotimes (column width)
      (when (= done height)
        (return))
      (let ((place (loop for i of-type matrix-size from done below height
                         unless (eql (svref (svref rows i) column) 0) return i)))
        (when place
          (rotatef (svref rows done) (svref rows place))
          (let* ((pivot (svref rows done))
                 (lead (svref pivot column)))
            (declare (type simple-vector pivot))
            (when (complexp lead)
              ;; Make the leading entry an integer.
              (let ((turn (conjugate lead)))
                (loop for j of-type matrix-size from column below width
                      do (setf (svref pivot j) (* turn (svref pivot j)))))
              (%nreduce-row pivot column))
            (dotimes (i height)
              (unless (= i done)
                ;; A row that is done has its own pivot to the left.
                (%nclear-entry (svref rows i) pivot column (if (< i done) 0 column)))))
          (push column pivots)
          (incf done))))
    (let ((pivots (nreverse pivots)))
      (values (%matrix-of-rows rows pivots width) pivots))))

(defun %divided-row (matrix)
  "%ECHELON of MATRIX with one row, where nothing is eliminated."
  (declare (type exact-matrix matrix))
  (let* ((width (array-dimension matrix 1))
         (pivot (loop for j of-type matrix-size from 0 below width
                      unless (eql (aref matrix 0 j) 0) return j)))
    (if pivot
        (let ((lead (aref matrix 0 pivot)))
          (values (%matrix 1 width (lambda (i j)
                                     (let ((x (aref matrix i j)))
                                       (if (eql x 0) 0 (/ x lead)))))
                  (list pivot)))
        (values (make-array (list 0 width)) '()))))

(defun %echelon (matrix)
  "The reduced row echelon form of MATRIX without its zero rows, and the list of
its pivot columns. It depends only on the space that the rows span. The result is MATRIX
itself when it is in this form."
  (let ((matrix (%exact-matrix matrix)))
    (multiple-value-bind (echelon-p pivots) (%echelon-p matrix)
      (cond (echelon-p (values matrix pivots))
            ((= 1 (array-dimension matrix 0)) (%divided-row matrix))
            (t (%eliminated matrix))))))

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
