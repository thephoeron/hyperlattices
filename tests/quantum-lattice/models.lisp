;;;; tests/quantum-lattice/models.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/quantum-lattice-test)

;;; The tests of quantum lattices.  The reference is quantum mechanics
;;; itself, on exact matrices of rationals and complex rationals, written
;;; here without the library's matrix functions.

(defsuite all :parent hyperlattices-test:all
  :documentation "The tests of quantum lattices and their decoherence functionals.")
(defsuite known-answers :parent all
  :documentation "Fixed examples, worked by hand.")
(defsuite roadmap-checks :parent all
  :documentation "The checks of ROADMAP.md, milestone 1.4.0, that concern states.")
(defsuite properties :parent all
  :documentation "Laws on random states of a qubit and random counts.")
(defsuite hardening :parent all
  :documentation "Malformed input and refusals.")

;;; Matrices

(defun matrix (rows)
  "The square matrix with the list of lists ROWS."
  (make-array (list (length rows) (length rows)) :initial-contents rows))

(defun times (&rest matrices)
  "The product of the square MATRICES, in order."
  (reduce (lambda (a b)
            (let* ((n (array-dimension a 0))
                   (product (make-array (list n n))))
              (dotimes (i n product)
                (dotimes (j n)
                  (setf (aref product i j)
                        (loop for k below n sum (* (aref a i k) (aref b k j))))))))
          matrices))

(defun matrix-trace (matrix)
  "The sum of the diagonal of MATRIX."
  (loop for i below (array-dimension matrix 0) sum (aref matrix i i)))

(defun sum-of (matrices)
  "The entrywise sum of the non-empty list MATRICES."
  (let ((sum (make-array (array-dimensions (first matrices)) :initial-element 0)))
    (dolist (matrix matrices sum)
      (dotimes (k (array-total-size sum))
        (incf (row-major-aref sum k) (row-major-aref matrix k))))))

(defun projector-on (vector)
  "The projector on the line of VECTOR, a list of numbers."
  (let ((norm (loop for v in vector sum (* v (conjugate v)))))
    (matrix (loop for v in vector
                  collect (loop for w in vector
                                collect (/ (* v (conjugate w)) norm))))))

;;; A qubit

(defun bloch-matrix (x y z)
  "The matrix (1 + x sigma_x + y sigma_y + z sigma_z) / 2: a projector when
x^2 + y^2 + z^2 = 1, and a density matrix when it is at most 1."
  (matrix (list (list (/ (+ 1 z) 2) (complex (/ x 2) (- (/ y 2))))
                (list (complex (/ x 2) (/ y 2)) (/ (- 1 z) 2)))))

(defun axis-projectors (&rest axes)
  "The projectors for the atoms of (HORIZONTAL-LATTICE k), one block for each
of the k AXES, lists (x y z) of length 1: k is spin up along axis k, and -k
is spin down."
  (loop for (x y z) in axes
        for k from 1
        collect (cons k (bloch-matrix x y z))
        collect (cons (- k) (bloch-matrix (- x) (- y) (- z)))))

(defparameter *z-and-x* (axis-projectors '(0 0 1) '(1 0 0))
  "The projectors of the measurements of sigma_z, block 1, and sigma_x, block 2.")

;;; Two bases of C^3

(defparameter *two-bases* '((e1 1 0 0) (e2 0 1 0) (e3 0 0 1) (f1 1 2 2) (f2 2 1 -2) (f3 2 -2 1))
  "Two orthogonal bases of C^3 of which no vector of one is orthogonal to a
vector of the other.")

(defparameter *bases-that-share-a-vector* '((a 1 0 0) (b 0 1 0) (c 0 0 1) (d 1 1 0) (e 1 -1 0))
  "The orthogonal bases {a, b, c} and {c, d, e} of C^3.")

(defun basis-projectors (vectors)
  "The projectors on VECTORS, a list of (atom . vector)."
  (loop for (atom . vector) in vectors collect (cons atom (projector-on vector))))

;;; Comparing the library with the matrices

(defun atoms-of (lattice)
  "The elements of LATTICE that cover its zero."
  (let ((zero (bottom lattice)))
    (remove-if-not (lambda (x)
                     (and (lt lattice zero x)
                          (notany (lambda (y) (and (lt lattice zero y) (lt lattice y x)))
                                  (elements lattice))))
                   (elements lattice))))

(defun projector-of (lattice projectors x)
  "The projector of the element X of LATTICE, summed over a maximal set of
orthogonal atoms below X."
  (let ((taken '()))
    (dolist (a (atoms-of lattice))
      (when (and (leq lattice a x)
                 (every (lambda (b) (orthogonal-p lattice a b)) taken))
        (push a taken)))
    (if taken
        (sum-of (mapcar (lambda (a) (cdr (assoc a projectors))) taken))
        (let ((n (array-dimension (cdr (first projectors)) 0)))
          (make-array (list n n) :initial-element 0)))))

(defun wrong-pairs (lattice projectors density)
  "The pairs (x y) of elements of the decoherence lattice LATTICE with
D(x, y) other than tr(P_x DENSITY P_y)."
  (loop for x in (elements lattice)
        for p = (projector-of lattice projectors x)
        nconc (loop for y in (elements lattice)
                    unless (= (decoherence lattice x y)
                              (matrix-trace (times p density (projector-of lattice projectors y))))
                      collect (list x y))))

(defun matrix= (a b)
  "True when the matrices A and B have equal entries."
  (and (equal (array-dimensions a) (array-dimensions b))
       (loop for k below (array-total-size a)
             always (= (row-major-aref a k) (row-major-aref b k)))))

(defun state-of-qubit (r axis)
  "The Born probability of spin up along the unit vector AXIS in the state with
Bloch vector R."
  (/ (+ 1 (reduce #'+ (mapcar #'* r axis))) 2))

(defun two-block-state (p q)
  "The state of MO2 with probability P at the atom 1 and Q at the atom 2."
  (list '(:bottom . 0) (cons 1 p) (cons -1 (- 1 p)) (cons 2 q) (cons -2 (- 1 q)) '(:top . 1)))
