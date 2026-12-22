;;;; probabilistic-hyperlattice.lisp -- bounded hyperlattices with a probability

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; The postulate of milestone 1.2.0 of ROADMAP.md. A probabilistic
;;;; hyperlattice is a bounded join hyperlattice, ordered by its meet
;;;; (x <= y iff x meet y = x), with a map P into the rationals such that
;;;; P(0) = 0, P(1) = 1, x < y implies P(x) < P(y), and a hyper-valuation
;;;; law. The join is a set, so the law has to say which elements of x join y
;;;; it speaks of. Three readings are offered:
;;;;
;;;;   :LEAST  P(x) + P(y) = P(x meet y) + min{P(z) : z in x join y}
;;;;   :EVERY  P(x) + P(y) = P(x meet y) + P(z) for every z in x join y
;;;;   :BOUND  P(x) + P(y) <= P(x meet y) + P(z) for every z in x join y
;;;;
;;;; On a lattice every join is one element, so :LEAST and :EVERY are the
;;;; valuation law of Narens (Probabilistic Lattices, Def. 4.8), and :BOUND
;;;; is only its inequality, which some non-modular lattices satisfy (N5 with
;;;; its height, for one). Every PROBABILISTIC-LATTICE is a
;;;; PROBABILISTIC-HYPERLATTICE: the class PROBABILISTIC-LATTICE has this
;;;; class as a superclass, and it asks the valuation law whatever its reading.
;;;;
;;;; P(0) = 0, P(1) = 1 and strict monotonicity are the axioms
;;;; :PROBABILITY-NORMALIZED and :PROBABILITY-STRICTLY-MONOTONE, registered
;;;; with the probabilistic lattices; the law is the axiom :HYPER-VALUATION,
;;;; registered below.

(in-package #:hyperlattices/probabilistic-hyperlattice)

(defparameter *readings* '(:least :every :bound)
  "The readings of the hyper-valuation law.")

(defclass probabilistic-hyperlattice (strong-hyperlattice)
  ((reading :initarg :reading :initform :least :reader probability-reading
            :documentation "The reading of the hyper-valuation law: :LEAST, :EVERY or :BOUND."))
  (:documentation "A finite bounded join hyperlattice with a probability P: P(0) = 0,
P(1) = 1, x < y implies P(x) < P(y), and the hyper-valuation law of its
reading. Make instances with MAKE-PROBABILISTIC-HYPERLATTICE."))

(defmethod required-axioms append ((structure probabilistic-hyperlattice))
  "A probabilistic hyperlattice adds a zero and a unit, P(0) = 0 and P(1) = 1,
strict monotonicity and the hyper-valuation law to a hyperlattice's axioms."
  '(:bounded :probability-normalized :probability-strictly-monotone :hyper-valuation))

;;; The hyper-valuation law

(defun %hyper-valuation-witnesses (structure)
  "NIL when STRUCTURE satisfies the hyper-valuation law of its reading, and
otherwise the indices (i j) of a pair on which it fails."
  (let ((p (values-vector structure))
        (reading (probability-reading structure))
        (n (%cardinality structure))
        (joins (join-operation structure)))
    (dotimes (i n nil)
      (dotimes (j n)
        (let ((left (+ (svref p i) (svref p j)))
              (meet (svref p (%meet structure i j)))
              (candidates (loop with set = (operation-set joins i j)
                            for z below n
                            when (logbitp z set) collect (svref p z))))
          (unless (ecase reading
                    (:least (= left (+ meet (reduce #'min candidates))))
                    (:every (every (lambda (v) (= left (+ meet v))) candidates))
                    (:bound (every (lambda (v) (<= left (+ meet v))) candidates)))
            (return-from %hyper-valuation-witnesses (list i j))))))))

(setf (gethash :hyper-valuation *axioms*)
      (cons "P(x) + P(y) = P(x meet y) + P on x join y, as the structure's reading takes it"
            #'%hyper-valuation-witnesses))

;;; Construction

(defun %probability-vector (structure probability)
  "The probability of each element of STRUCTURE, in index order. PROBABILITY
is a function of an element or an alist from elements to values; every value
must be a rational."
  (let ((test (carrier-test structure)))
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
         (elements-vector structure))))

(defun %check-reading (reading)
  "Signal HYPERLATTICE-ERROR unless READING is one of *READINGS*."
  (unless (member reading *readings*)
    (hl-error "The reading must be one of ~{~S~^, ~}, not ~S." *readings* reading)))

(defun %check-bounded (hyperlattice)
  "Signal HYPERLATTICE-ERROR unless HYPERLATTICE has a zero and a unit."
  (unless (bounded-p hyperlattice)
    (hl-error "~S has no ~:[zero~;unit~], so it carries no probability with P(0) = 0 and P(1) = 1."
              hyperlattice (nth-value 1 (bottom hyperlattice)))))

(defun %probabilistic-hyperlattice (hyperlattice vector reading &key check)
  "A PROBABILISTIC-HYPERLATTICE on HYPERLATTICE, with the
probability VECTOR and READING, its axioms checked when CHECK is true."
  (%derive 'probabilistic-hyperlattice hyperlattice (list :values vector)
           :reading reading :check check))

(defmethod make-probabilistic-hyperlattice ((hyperlattice hyperlattice) probability
                                            &key (reading :least) (check t))
  "Check PROBABILITY, READING and that HYPERLATTICE is bounded, then make the
probabilistic hyperlattice. One that was found to satisfy reading :EVERY is a
PROBABILISTIC-LATTICE (P9 of ROADMAP.md)."
  (check-type probability (or function list))
  (%check-reading reading)
  (%check-bounded hyperlattice)
  (let ((structure (%probabilistic-hyperlattice
                    hyperlattice (%probability-vector hyperlattice probability)
                    reading :check check)))
    (if (and check (eq reading :every))
        (%derive 'hyperlattices/probabilistic-lattice:probabilistic-lattice structure
                 (list :values (values-vector structure))
                 :reading reading)
        structure)))

(defmethod make-probabilistic-hyperlattice ((lattice lattice) probability
                                            &key (reading :least) (check t))
  "A lattice makes a PROBABILISTIC-LATTICE, which asks the valuation law of
Narens whatever READING it records. With READING :BOUND and a PROBABILITY for
which that law fails, it makes a PROBABILISTIC-HYPERLATTICE."
  (%check-reading reading)
  (check-type probability (or function list))
  (let ((vector (%probability-vector lattice probability)))
    (if (and (eq reading :bound)
             (%hyper-valuation-witnesses
              (%probabilistic-hyperlattice lattice vector :every)))
        (%probabilistic-hyperlattice lattice vector reading :check check)
        (%derive 'hyperlattices/probabilistic-lattice:probabilistic-lattice lattice
                 (list :values vector)
                 :reading reading :check check))))

(defmethod hyper-valuation-p ((hyperlattice hyperlattice) probability &key (reading :least))
  "Check P(0) = 0, P(1) = 1, monotonicity and the law of READING, on an
unchecked instance, and name the first axiom that fails."
  (check-type probability (or function list))
  (%check-reading reading)
  (%check-bounded hyperlattice)
  (let* ((structure (%probabilistic-hyperlattice
                     hyperlattice (%probability-vector hyperlattice probability) reading))
         (violations (axiom-violations structure
                                       :axioms '(:probability-normalized
                                                 :probability-monotone
                                                 :hyper-valuation))))
    (if violations
        (values nil (first violations))
        (values t nil))))

(defmethod probability ((structure probabilistic-hyperlattice) x)
  "The probability of X, from the probability vector."
  (svref (values-vector structure) (element-index structure x)))

(defmethod probabilities ((structure probabilistic-hyperlattice))
  "A fresh alist of (element . probability), in carrier order."
  (map 'list #'cons (elements-vector structure) (values-vector structure)))
