;;;; quantum-lattice/linear.lisp -- exact linear programs, linear systems and matrices

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; Everything here is exact: rationals, and complex rationals in matrices.
;;;; Nothing here is part of the API.

(in-package #:hyperlattices/quantum-lattice)

;;; Linear programs: the two-phase simplex method on a full tableau, with
;;; Bland's rule, which cannot cycle. A row is a simple vector of the
;;; coefficients of the N unknowns followed by the right-hand side.

(defun %pivot (tableau costs basis row column)
  "Make COLUMN basic in ROW of TABLEAU, a vector of rows, and clear it from
the other rows and from COSTS."
  (let* ((pivot-row (svref tableau row))
         (pivot (svref pivot-row column)))
    (map-into pivot-row (lambda (v) (/ v pivot)) pivot-row)
    (flet ((clear (other)
             (let ((factor (svref other column)))
               (unless (zerop factor)
                 (dotimes (k (length other))
                   (decf (svref other k) (* factor (svref pivot-row k))))))))
      (loop for other across tableau
            unless (eq other pivot-row) do (clear other))
      (clear costs))
    (setf (svref basis row) column)))

(defun %minimize (tableau costs basis columns)
  "Pivot until no cost among the first COLUMNS of COSTS is negative. Signals
an error when the objective has no least value, which no caller asks for."
  (let ((last (1- (length costs))))
    (loop
      (let ((enter (position-if #'minusp costs :end columns))
            (leave nil)
            (best nil))
        (unless enter
          (return))
        (dotimes (i (length tableau))
          (let ((entry (svref (svref tableau i) enter)))
            (when (plusp entry)
              (let ((ratio (/ (svref (svref tableau i) last) entry)))
                (when (or (null best) (< ratio best)
                          (and (= ratio best) (< (svref basis i) (svref basis leave))))
                  (setf best ratio
                        leave i))))))
        (unless leave
          (error "The linear program has no least value."))
        (%pivot tableau costs basis leave enter)))))

(defun %linear-program (rows unknowns objective)
  "Find X >= 0 of length UNKNOWNS that satisfies ROWS and has the least value
of OBJECTIVE, a vector of coefficients. Return X and the value, or, when no
X >= 0 satisfies ROWS, NIL, NIL and a certificate: a vector Y with one
rational for each row such that the sum of Y times the rows has no negative
coefficient and a negative right-hand side."
  (let* ((m (length rows))
         (width (+ unknowns m 1))
         (last (1- width))
         (signs (map 'simple-vector (lambda (row) (if (minusp (svref row unknowns)) -1 1)) rows))
         (basis (make-array m))
         (costs (make-array width :initial-element 0))
         (tableau (make-array m)))
    ;; Phase one: an artificial unknown for each row, and their sum least.
    (loop for row in rows
          for i from 0
          for new = (make-array width :initial-element 0)
          do (dotimes (k unknowns)
               (setf (svref new k) (* (svref signs i) (svref row k))))
             (setf (svref new (+ unknowns i)) 1
                   (svref new last) (* (svref signs i) (svref row unknowns))
                   (svref tableau i) new
                   (svref basis i) (+ unknowns i))
             (dotimes (k width)
               (unless (<= unknowns k (1- last))
                 (decf (svref costs k) (svref new k)))))
    (%minimize tableau costs basis unknowns)
    (unless (zerop (svref costs last))
      (return-from %linear-program
        (values nil nil
                (let ((y (make-array m)))
                  (dotimes (i m y)
                    (setf (svref y i)
                          (* (svref signs i) (1- (svref costs (+ unknowns i))))))))))
    ;; An artificial unknown still basic is 0. Take it out of the basis, or
    ;; leave its row alone when the row says nothing about the unknowns.
    (dotimes (i m)
      (when (>= (svref basis i) unknowns)
        (let ((column (position-if-not #'zerop (svref tableau i) :end unknowns)))
          (when column
            (%pivot tableau costs basis i column)))))
    ;; Phase two: the objective, priced out over the basis.
    (let ((costs (make-array width :initial-element 0)))
      (replace costs objective)
      (dotimes (i m)
        (let ((factor (svref costs (svref basis i))))
          (unless (zerop factor)
            (dotimes (k width)
              (decf (svref costs k) (* factor (svref (svref tableau i) k)))))))
      (%minimize tableau costs basis unknowns)
      (let ((x (make-array unknowns :initial-element 0)))
        (dotimes (i m)
          (when (< (svref basis i) unknowns)
            (setf (svref x (svref basis i)) (svref (svref tableau i) last))))
        (values x (- (svref costs last)))))))

;;; Linear systems

(defun %solve (rows unknowns)
  "Solve ROWS, as in %LINEAR-PROGRAM but with no sign asked of the unknowns.
Return a solution, or NIL when there is none, and the rank of the system."
  (let ((rows (mapcar #'copy-seq rows))
        (pivots '())
        (done '()))
    (dotimes (c (1+ unknowns))
      (let ((pivot (find-if-not (lambda (row) (zerop (svref row c))) rows)))
        (when pivot
          (when (= c unknowns)
            (return-from %solve (values nil (length pivots))))
          (setf rows (remove pivot rows :test #'eq))
          (let ((p (svref pivot c)))
            (map-into pivot (lambda (v) (/ v p)) pivot))
          (dolist (row (append rows done))
            (let ((factor (svref row c)))
              (unless (zerop factor)
                (dotimes (k (1+ unknowns))
                  (decf (svref row k) (* factor (svref pivot k)))))))
          (push pivot done)
          (push c pivots))))
    (let ((x (make-array unknowns :initial-element 0)))
      (loop for row in done
            for c in pivots
            do (setf (svref x c) (svref row unknowns)))
      (values x (length pivots)))))

;;; Matrices: square arrays of rationals and complex rationals

(defun %square-matrix-p (object)
  "True when OBJECT is a square two-dimensional array of rationals and complex
rationals, of size at least 1."
  (and (arrayp object)
       (= 2 (array-rank object))
       (= (array-dimension object 0) (array-dimension object 1))
       (plusp (array-dimension object 0))
       (dotimes (k (array-total-size object) t)
         (unless (typep (row-major-aref object k) '(or rational (complex rational)))
           (return nil)))))

(defun %matrix (size function)
  "The SIZE by SIZE array of the values of FUNCTION on a row and a column."
  (let ((matrix (make-array (list size size))))
    (dotimes (i size matrix)
      (dotimes (j size)
        (setf (aref matrix i j) (funcall function i j))))))

(defun %product (a b)
  "The matrix product A B."
  (let ((size (array-dimension a 0)))
    (%matrix size (lambda (i j)
                    (loop for k below size sum (* (aref a i k) (aref b k j)))))))

(defun %combination (coefficients matrices size)
  "The sum of COEFFICIENTS times MATRICES, all SIZE by SIZE."
  (%matrix size (lambda (i j)
                  (loop for c in coefficients
                        for m in matrices
                        sum (* c (aref m i j))))))

(defun %trace-of-product (a b)
  "The trace of A B."
  (let ((size (array-dimension a 0)))
    (loop for i below size
          sum (loop for k below size sum (* (aref a i k) (aref b k i))))))

(defun %matrix= (a b)
  "True when the matrices A and B, of one size, are equal."
  (dotimes (k (array-total-size a) t)
    (unless (= (row-major-aref a k) (row-major-aref b k))
      (return nil))))

(defun %identity-matrix (size)
  "The SIZE by SIZE identity."
  (%matrix size (lambda (i j) (if (= i j) 1 0))))

(defun %hermitian-p (a)
  "True when A is its own conjugate transpose."
  (let ((size (array-dimension a 0)))
    (dotimes (i size t)
      (loop for j from i below size
            unless (= (aref a i j) (conjugate (aref a j i)))
              do (return-from %hermitian-p nil)))))

(defun %positive-semidefinite-p (a)
  "True when the Hermitian matrix A is positive semidefinite."
  (null (%positive-semidefinite-witness
         (%matrix (array-dimension a 0) (lambda (i j) (aref a i j))))))
