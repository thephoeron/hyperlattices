;;;; tests/projection-hyperlattice/root-two-models.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/projection-hyperlattice-test)

;;; The reference for numbers with the root of 2, written without the library's: polynomials in an
;;; eighth root of unity w. A number is a list of the four rationals x0 to x3 that stand for
;;; x0 + x1 w + x2 w^2 + x3 w^3, with w^4 = -1. So w^2 is i, and the root of 2 is w - w^3.

(defsuite root-two :parent all
  :documentation "The checks of ROADMAP.md, milestone 2.4.0.")

(defun w-number (number)
  "The list of four rationals for NUMBER, a number of the library."
  (let ((p (exact-rational-part number))
        (q (exact-root-part number)))
    (list (realpart p)
          (+ (realpart q) (imagpart q))
          (imagpart p)
          (- (imagpart q) (realpart q)))))

(defun w-plus (x y)
  "The sum of X and Y."
  (mapcar #'+ x y))

(defun w-power (x k)
  "X with W to the K in place of W."
  (let ((result (list 0 0 0 0)))
    (loop for coefficient in x
          for j from 0
          do (multiple-value-bind (turns power) (floor (* j k) 4)
               (incf (nth power result) (if (evenp turns) coefficient (- coefficient)))))
    result))

(defun w-times (x y)
  "The product of X and Y."
  (let ((result (list 0 0 0 0)))
    (loop for a in x
          for j from 0
          do (loop for b in y
                   for k from 0
                   do (multiple-value-bind (turns power) (floor (+ j k) 4)
                        (incf (nth power result) (* (if (evenp turns) 1 -1) a b)))))
    result))

(defun w-conjugate (x)
  "The complex conjugate of X, since that of w is w^7."
  (w-power x 7))

(defun w-zero-p (x)
  "True when X is 0."
  (every #'zerop x))

(defun w-inverse (x)
  "1 / X. The product of X with the images of w to w^3, w^5 and w^7 is rational."
  (let* ((others (reduce #'w-times (loop for k in '(3 5 7) collect (w-power x k))))
         (norm (w-times x others)))
    (mapcar (lambda (coefficient) (/ coefficient (first norm))) others)))

(defun w-matrix (matrix)
  "MATRIX, an array of numbers of the library, as an array of lists."
  (let ((result (make-array (array-dimensions matrix))))
    (dotimes (k (array-total-size matrix) result)
      (setf (row-major-aref result k) (w-number (row-major-aref matrix k))))))

(defun w-product (a b)
  "The matrix product A B."
  (let ((result (make-array (list (array-dimension a 0) (array-dimension b 1)))))
    (dotimes (i (array-dimension a 0) result)
      (dotimes (j (array-dimension b 1))
        (setf (aref result i j)
              (reduce #'w-plus (loop for k below (array-dimension b 0)
                                     collect (w-times (aref a i k) (aref b k j)))))))))

(defun w-adjoint (a)
  "The conjugate transpose of A."
  (let ((result (make-array (reverse (array-dimensions a)))))
    (dotimes (i (array-dimension a 0) result)
      (dotimes (j (array-dimension a 1))
        (setf (aref result j i) (w-conjugate (aref a i j)))))))

(defun w-moved (a density)
  "A DENSITY A*."
  (w-product a (w-product density (w-adjoint a))))

(defun w-entrywise (function &rest matrices)
  "The matrix of the values of FUNCTION on the entries of MATRICES."
  (let ((result (make-array (array-dimensions (first matrices)))))
    (dotimes (k (array-total-size result) result)
      (setf (row-major-aref result k)
            (apply function (loop for m in matrices collect (row-major-aref m k)))))))

(defun w-scaled (a number)
  "A times NUMBER, a list."
  (w-entrywise (lambda (x) (w-times number x)) a))

(defun w-trace (a)
  "The trace of A."
  (reduce #'w-plus (loop for k below (array-dimension a 0) collect (aref a k k))))

(defun w-kronecker (a b)
  "The Kronecker product of A and B."
  (let* ((rows (array-dimension b 0))
         (columns (array-dimension b 1))
         (result (make-array (list (* rows (array-dimension a 0))
                                   (* columns (array-dimension a 1))))))
    (dotimes (i (array-dimension result 0) result)
      (dotimes (j (array-dimension result 1))
        (setf (aref result i j)
              (w-times (aref a (floor i rows) (floor j columns))
                       (aref b (mod i rows) (mod j columns))))))))

(defun w-whole-matrix (factors terms)
  "The matrix of the map with TERMS on the whole space of FACTORS."
  (let ((width (reduce #'* factors)))
    (reduce (lambda (a b) (w-entrywise #'w-plus a b))
            (loop for term in terms
                  collect (reduce #'w-kronecker
                                  (loop for d in factors
                                        for k from 0
                                        collect (w-matrix (or (cdr (assoc k term))
                                                              (unit-matrix d))))))
            :initial-value (w-matrix (make-array (list width width) :initial-element 0)))))

(defun w-partial-trace (density factors positions)
  "The partial trace of DENSITY over the factors not in POSITIONS, one coefficient at a time."
  (let ((parts (loop for k below 4
                     collect (partial-trace (w-entrywise (lambda (x) (nth k x)) density)
                                            factors positions))))
    (apply #'w-entrywise #'list parts)))

(defun w-rank (a)
  "The rank of the matrix A, by elimination."
  (let ((rows (loop for i below (array-dimension a 0)
                    collect (loop for j below (array-dimension a 1) collect (aref a i j))))
        (rank 0))
    (dotimes (j (array-dimension a 1) rank)
      (let ((pivot (find-if-not (lambda (row) (w-zero-p (nth j row))) rows)))
        (when pivot
          (incf rank)
          (let ((inverse (w-inverse (nth j pivot))))
            (setf rows (loop for row in (remove pivot rows :test #'eq)
                             collect (let ((factor (w-times '(-1 0 0 0)
                                                            (w-times (nth j row) inverse))))
                                       (mapcar (lambda (x y) (w-plus x (w-times factor y)))
                                               row pivot))))))))))

(defun w-equal-p (a b)
  "True when the matrices A and B have the same numbers."
  (and (equal (array-dimensions a) (array-dimensions b))
       (dotimes (k (array-total-size a) t)
         (unless (every #'= (row-major-aref a k) (row-major-aref b k))
           (return nil)))))

(defun same-value-p (expected number)
  "True when the list EXPECTED is NUMBER, a number of the library."
  (every #'= expected (w-number number)))

(defun same-density-p (expected state)
  "True when STATE has the density matrix EXPECTED."
  (w-equal-p expected (w-matrix (density-matrix state))))

;;; Drawn numbers, maps and states

(defun drawn-root-two-number (prng size)
  "A number with drawn parts, one of them 0 at times, with small denominators."
  (flet ((part () (if (zerop (prng-below prng 3))
                      0
                      (/ (drawn-number prng size) (1+ (prng-below prng 4))))))
    (make-root-two-number (part) (part))))

(defparameter *phases*
  (let ((half (make-root-two-number 0 1/2)))
    (list 1 -1 #C(0 1)
          (exact-product #C(1 1) half) (exact-product #C(1 -1) half)
          (exact-product #C(-1 1) half) (exact-product #C(-1 -1) half)))
  "Three powers of i and the four odd powers of w.")

(defun drawn-root-two-unitary (prng d)
  "A D by D matrix that is a multiple of a unitary one: a phase in each row and column, or for D = 2
at times a Hadamard matrix with 1/r, for the root r of 2, or one with U* U = 4 + 2 r."
  (let ((choice (prng-below prng 6)))
    (cond ((and (= d 2) (= choice 0))
           (let ((h (make-root-two-number 0 1/2)))
             (matrix (list (list h h) (list h (exact-product -1 h))))))
          ((and (= d 2) (= choice 1))
           (let ((s (make-root-two-number 1 1)))
             (matrix (list (list s 1) (list -1 s)))))
          (t (let ((left (loop for j below d collect j)))
               (matrix (loop repeat d
                             collect (let ((column (nth (prng-below prng (length left)) left)))
                                       (setf left (remove column left))
                                       (loop for j below d
                                             collect (if (= j column)
                                                         (nth (prng-below prng 7) *phases*)
                                                         0))))))))))

(defun drawn-root-two-matrix (prng d)
  "A D by D matrix of drawn numbers."
  (matrix (loop repeat d
                collect (loop repeat d
                              collect (if (zerop (prng-below prng 2))
                                          0
                                          (drawn-root-two-number prng 1))))))

(defun drawn-root-two-gate-terms (prng factors)
  "The terms of a map that is a multiple of a unitary one, most often with the root of 2: matrices
for some factors, or one on a factor for one value of another."
  (let* ((count (length factors))
         (control (prng-below prng count))
         (target (prng-below prng count))
         (d (nth control factors))
         (e (nth target factors)))
    (if (or (= control target) (zerop (prng-below prng 2)))
        (list (loop for d in factors
                    for k from 0
                    unless (zerop (prng-below prng 3))
                      collect (cons k (if (zerop (prng-below prng 3))
                                          (drawn-unitary prng d)
                                          (drawn-root-two-unitary prng d)))))
        (let* ((value (prng-below prng d))
               (left (loop for j below e collect j))
               (gate (loop repeat e
                           collect (let ((column (nth (prng-below prng (length left)) left)))
                                     (setf left (remove column left))
                                     (loop for j below e
                                           collect (if (= j column)
                                                       (nth (prng-below prng 7) *phases*)
                                                       0))))))
          (flet ((unit (i j) (if (= i j) 1 0)))
            (list '()
                  (list (cons target (matrix (loop for row in gate
                                                   for i from 0
                                                   collect (loop for x in row
                                                                 for j from 0
                                                                 collect (exact-difference
                                                                          x (unit i j))))))
                        (cons control (matrix (loop for i below d
                                                    collect (loop for j below d
                                                                  collect (if (= i j value) 1 0))))))))))))

(defun drawn-root-two-terms (prng factors)
  "One to three terms with drawn matrices on some of FACTORS."
  (loop repeat (1+ (prng-below prng 3))
        collect (loop for d in factors
                      for k from 0
                      when (zerop (prng-below prng 2))
                        collect (cons k (drawn-root-two-matrix prng d)))))

(defun drawn-root-two-mixture (prng width)
  "One to three vectors with drawn numbers, and weights that add up to 1, some with the root of 2."
  (let* ((count (1+ (prng-below prng 3)))
         (vectors (loop repeat count
                        collect (loop for v = (loop repeat width
                                                    collect (if (zerop (prng-below prng 3))
                                                                0
                                                                (drawn-root-two-number prng 1)))
                                      unless (every (lambda (x) (exact-equal-p 0 x)) v)
                                        return v)))
         (part (make-root-two-number 0 1/4)))
    (when (and (< 1 count) (zerop (prng-below prng 3)))
      ;; A multiple of another one, by a number that only the root of 2 makes.
      (setf (second vectors)
            (mapcar (lambda (x) (exact-product (make-root-two-number 1 1) x)) (first vectors))))
    (mapcar #'cons
            (ecase count
              (1 (list 1))
              (2 (if (zerop (prng-below prng 2))
                     (list 1/3 2/3)
                     (list part (exact-difference 1 part))))
              (3 (list 1/2 (exact-difference 1/2 part) part)))
            vectors)))

(defun w-mixture-matrix (mixture)
  "The density matrix of MIXTURE, conses of a weight and a list of numbers."
  (reduce (lambda (a b) (w-entrywise #'w-plus a b))
          (loop for (weight . vector) in mixture
                collect (let* ((column (w-matrix (matrix-of-rows (mapcar #'list vector) 1)))
                               (ray (w-product column (w-adjoint column))))
                          (w-scaled ray (w-times (w-number weight) (w-inverse (w-trace ray))))))))

(defun drawn-root-two-state (prng structure width)
  "A state on STRUCTURE, whose space has the dimension WIDTH, in one of three ways: from a mixture,
from the density matrix of one, or from complex rationals moved by a map with the root of 2. The
second value is its density matrix in the reference."
  (ecase (prng-below prng 3)
    (0 (let ((mixture (drawn-root-two-mixture prng width)))
         (values (make-projection-quantum-hyperlattice structure mixture)
                 (w-mixture-matrix mixture))))
    (1 (let* ((mixture (drawn-root-two-mixture prng width))
              (state (make-projection-quantum-hyperlattice structure mixture)))
         (values (make-projection-quantum-hyperlattice structure (density-matrix state))
                 (w-mixture-matrix mixture))))
    (2 (let* ((factors (factor-dimensions structure))
              (mixture (drawn-mixture prng width))
              (terms (drawn-root-two-gate-terms prng factors))
              (whole (w-whole-matrix factors terms))
              (moved (w-moved whole (w-mixture-matrix mixture))))
         (values (transform (make-linear-map factors terms)
                            (make-projection-quantum-hyperlattice structure mixture))
                 (w-scaled moved (w-inverse (w-trace moved))))))))

(defun small-systems (width)
  "Lists of factors with a product of at most WIDTH, that product, and a seed."
  (let ((choices (remove-if (lambda (factors) (< width (reduce #'* factors))) *factorizations*)))
    (make-generator (lambda (prng)
                      (let ((factors (nth (prng-below prng (length choices)) choices)))
                        (list factors (reduce #'* factors) (prng-below prng 1000000000))))
                    "small systems")))

(defun drawn-structure (prng factors encoding)
  "The projections on FACTORS with one of both joins."
  (if (zerop (prng-below prng 2))
      (make-projection-hyperlattice factors :encoding encoding)
      (make-projection-lattice factors :encoding encoding)))
