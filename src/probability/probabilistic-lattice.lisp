;;;; probability/probabilistic-lattice.lisp -- lattices with an L-probability

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; Sources:
;;;;   L. Narens, Probabilistic Lattices: With Applications to Psychology,
;;;;     World Scientific (2015), section 4.1: Def. 4.6 (extended probability
;;;;     function: P(0) = 0, P(1) = 1, additive on pairs whose meet is 0,
;;;;     strictly monotone), Def. 4.8 (L-probability function: an extended
;;;;     probability function satisfying the valuation law for all pairs),
;;;;     Thm. 4.11 (every L-probabilistic lattice is modular).
;;;;   L. Narens, "Topological and Orthomodular Modeling of Context in
;;;;     Behavioral Science", Frontiers in Physics 5:4 (2017): the monotone,
;;;;     not necessarily strict, probability valuation of a topological algebra.
;;;;
;;;; Narens allows values in a nonstandard extension of [0, 1]. This library
;;;; uses rationals: a finite lattice with at least two elements carries an
;;;; L-probability exactly when it is modular, and its normalized height
;;;; function is then one with rational values (see HEIGHT-PROBABILITY).
;;;; Additivity on pairs whose meet is 0 is the valuation law at such pairs, so
;;;; it is not a separate axiom here.

(in-package #:hyperlattices/probability)

(defclass probabilistic-lattice (lattice)
  ((probabilities :initarg :probabilities :reader probability-vector
                  :documentation "Simple vector of rationals; entry I is the probability of element I."))
  (:documentation "A finite lattice with an L-probability function P (Narens, Def. 4.8):
P(0) = 0, P(1) = 1, x < y implies P(x) < P(y), and
P(x join y) + P(x meet y) = P(x) + P(y). Make instances with
MAKE-PROBABILISTIC-LATTICE or HEIGHT-PROBABILITY."))

(defmethod required-axioms append ((structure probabilistic-lattice))
  '(:probability-normalized :probability-strictly-monotone :probability-valuation))

;;; Axioms. Each reads the probability vector of the structure it checks.

(define-axiom :probability-normalized (s n jt mt)
    "P(0) = 0 and P(1) = 1"
  (let ((p (probability-vector s))
        (zero (%zero s))
        (unit (%unit s)))
    (unless (zerop (svref p zero)) (fail zero))
    (unless (= 1 (svref p unit)) (fail unit))))

(define-axiom :probability-monotone (s n jt mt)
    "x <= y implies P(x) <= P(y)"
  (let ((p (probability-vector s)))
    (dotimes (i n)
      (dotimes (j n)
        (when (and (%leq s i j) (> (svref p i) (svref p j)))
          (fail i j))))))

(define-axiom :probability-strictly-monotone (s n jt mt)
    "x < y implies P(x) < P(y)"
  (let ((p (probability-vector s)))
    (dotimes (i n)
      (dotimes (j n)
        (when (and (%lt s i j) (>= (svref p i) (svref p j)))
          (fail i j))))))

(define-axiom :probability-valuation (s n jt mt)
    "P(x join y) + P(x meet y) = P(x) + P(y)"
  (let ((p (probability-vector s)))
    (dotimes (i n)
      (dotimes (j n)
        (unless (= (+ (svref p (%join s i j)) (svref p (%meet s i j)))
                   (+ (svref p i) (svref p j)))
          (fail i j))))))

;;; Construction

(defun %probability-vector (lattice probability)
  "The probability of each element of LATTICE, in index order. PROBABILITY is a
function of an element or an alist from elements to values; every value must
be a rational."
  (let ((test (carrier-test lattice)))
    (when (listp probability)
      (unless (and (proper-list-p probability) (every #'consp probability))
        (hl-error "A probability alist must be a proper list of conses, not ~S." probability)))
    (map 'simple-vector
         (lambda (x)
           (let ((value (if (listp probability)
                            (let ((entry (assoc x probability :test test)))
                              (unless entry
                                (hl-error "The probability alist gives no value for ~S." x))
                              (cdr entry))
                            (funcall probability x))))
             (unless (rationalp value)
               (hl-error "The probability of ~S must be a rational, not ~S." x value))
             value))
         (elements-vector lattice))))

(defun %probabilistic-lattice (lattice vector)
  (make-instance 'probabilistic-lattice
                 :elements (elements-vector lattice)
                 :index (index-table lattice)
                 :test (carrier-test lattice)
                 :join-table (join-table lattice)
                 :meet-table (meet-table lattice)
                 :extra-axioms (extra-axioms lattice)
                 :probabilities vector))

(defun make-probabilistic-lattice (lattice probability &key (check t))
  "Make a PROBABILISTIC-LATTICE from LATTICE and PROBABILITY, a function of an
element or an alist from elements to values. Every value must be a rational.
With CHECK (the default) the lattice axioms and the three probability axioms
are verified, and an AXIOM-VIOLATION is signalled on failure."
  (check-type lattice lattice)
  (check-type probability (or function list))
  (let ((structure (%probabilistic-lattice lattice (%probability-vector lattice probability))))
    (when check
      (check-axioms structure))
    structure))

(defun probability (structure x)
  "The probability of the element X."
  (check-type structure probabilistic-lattice)
  (svref (probability-vector structure) (element-index structure x)))

(defun probabilities (structure)
  "A fresh alist of (element . probability), in carrier order."
  (check-type structure probabilistic-lattice)
  (map 'list #'cons (elements-vector structure) (probability-vector structure)))

(defun probability-valuation-p (lattice probability)
  "True when PROBABILITY, given as for MAKE-PROBABILISTIC-LATTICE, is a
probability valuation on LATTICE: P(0) = 0, P(1) = 1, monotone (not
necessarily strictly) and satisfying the valuation law. This is the form of
Narens (2017) for topological algebras, where a non-null event may have
probability 0. The second value is (AXIOM . WITNESSES) for the first axiom
that fails."
  (check-type lattice lattice)
  (check-type probability (or function list))
  (let* ((structure (%probabilistic-lattice lattice (%probability-vector lattice probability)))
         (violations (axiom-violations structure
                                       :axioms '(:probability-normalized
                                                 :probability-monotone
                                                 :probability-valuation))))
    (if violations
        (values nil (first violations))
        (values t nil))))

;;; The normalized height function

(defun %ranks (lattice)
  "Vector of the length of a longest chain from the zero to each element."
  (let* ((n (cardinality lattice))
         (below (make-array n))
         (rank (make-array n :initial-element 0)))
    (dotimes (i n)
      (setf (svref below i) (loop for j below n count (%lt lattice j i))))
    ;; Sorting by the number of elements below is a linear extension.
    (let ((order (sort (loop for i below n collect i) #'< :key (lambda (i) (svref below i)))))
      (dolist (i order rank)
        (dolist (j order)
          (when (%lt lattice j i)
            (setf (svref rank i) (max (svref rank i) (1+ (svref rank j))))))))))

(defun height-probability (lattice)
  "The PROBABILISTIC-LATTICE whose probability is the height of each element
(the length of a longest chain from the zero up to it) divided by the height
of the lattice. On a finite modular lattice the height function is a strictly
monotone valuation, so this is an L-probability. Signals a HYPERLATTICE-ERROR
when LATTICE is not modular (Narens, Thm. 4.11) or has only one element."
  (check-type lattice lattice)
  (multiple-value-bind (modular witnesses) (modular-p lattice)
    (unless modular
      (hl-error "~S is not modular (x, y, z = ~{~S~^, ~}), so it carries no ~
                 L-probability (Narens, Thm. 4.11)."
                lattice witnesses)))
  (when (= 1 (cardinality lattice))
    (hl-error "~S has one element, so P(0) = 0 and P(1) = 1 cannot both hold." lattice))
  (let* ((rank (%ranks lattice))
         (total (svref rank (%unit lattice))))
    (make-probabilistic-lattice
     lattice
     (lambda (x) (/ (svref rank (element-index lattice x)) total)))))

(defun l-probabilistic-p (lattice)
  "True when LATTICE carries an L-probability function with rational values.
For a finite lattice this holds exactly when it is modular and has at least
two elements. The second value is the HEIGHT-PROBABILITY of LATTICE when it
does, and otherwise a triple (x y z) on which modularity fails, or NIL for a
one-element lattice."
  (check-type lattice lattice)
  (multiple-value-bind (modular witnesses) (modular-p lattice)
    (cond ((not modular) (values nil witnesses))
          ((= 1 (cardinality lattice)) (values nil nil))
          (t (values t (height-probability lattice))))))
