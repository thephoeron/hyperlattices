;;;; probabilistic-lattice.lisp -- lattices with an L-probability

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

(in-package #:hyperlattices/probabilistic-lattice)

(defclass probabilistic-lattice (lattice probabilistic-hyperlattice)
  ()
  (:documentation "A finite lattice with an L-probability function P (Narens, Def. 4.8):
P(0) = 0, P(1) = 1, x < y implies P(x) < P(y), and
P(x join y) + P(x meet y) = P(x) + P(y). Make instances with
MAKE-PROBABILISTIC-LATTICE or HEIGHT-PROBABILITY. It is also a
PROBABILISTIC-HYPERLATTICE, whose three readings of the hyper-valuation law
are all the valuation law on a lattice; its probabilities and their readers
come from that class."))

(defmethod required-axioms append ((structure probabilistic-lattice))
  '(:probability-normalized :probability-strictly-monotone :probability-valuation))

;;; Axioms. Each reads the probability vector of the structure it checks.

(defun %probability-normalized-witness (s)
  "The zero, if its probability is not 0, or else the unit, if its
probability is not 1, as a one-element list, or NIL."
  (let ((p (probability-vector s))
        (zero (%zero s))
        (unit (%unit s)))
    (cond ((not (zerop (svref p zero))) (list zero))
          ((/= 1 (svref p unit)) (list unit))
          (t nil))))

(defun %probability-pair-witness (s predicate)
  "The first pair (i j) of indices of S for which PREDICATE, called with S's
probability vector, i and j, is false, or NIL."
  (let ((p (probability-vector s))
        (n (%cardinality s)))
    (dotimes (i n nil)
      (dotimes (j n)
        (unless (funcall predicate p i j)
          (return-from %probability-pair-witness (list i j)))))))

(defun %probability-monotone-witness (s)
  "A pair x <= y with P(x) > P(y), or NIL."
  (%probability-pair-witness s (lambda (p i j)
                                 (not (and (%leq s i j) (> (svref p i) (svref p j)))))))

(defun %probability-strictly-monotone-witness (s)
  "A pair x < y with P(x) >= P(y), or NIL."
  (%probability-pair-witness s (lambda (p i j)
                                 (not (and (%lt s i j) (>= (svref p i) (svref p j)))))))

(defun %probability-valuation-witness (s)
  "A pair on which P(x join y) + P(x meet y) /= P(x) + P(y), or NIL."
  (%probability-pair-witness s (lambda (p i j)
                                 (= (+ (svref p (%join s i j)) (svref p (%meet s i j)))
                                    (+ (svref p i) (svref p j))))))

(setf (gethash :probability-normalized *axioms*)
      (cons "P(0) = 0 and P(1) = 1" #'%probability-normalized-witness)
      (gethash :probability-monotone *axioms*)
      (cons "x <= y implies P(x) <= P(y)" #'%probability-monotone-witness)
      (gethash :probability-strictly-monotone *axioms*)
      (cons "x < y implies P(x) < P(y)" #'%probability-strictly-monotone-witness)
      (gethash :probability-valuation *axioms*)
      (cons "P(x join y) + P(x meet y) = P(x) + P(y)" #'%probability-valuation-witness))

;;; Construction

(defun %probabilistic-lattice (lattice vector &key check)
  (make-instance 'probabilistic-lattice
                 :check check
                 :elements (elements-vector lattice)
                 :index (index-table lattice)
                 :test (carrier-test lattice)
                 :join-table (join-table lattice)
                 :meet-table (meet-table lattice)
                 :extra-axioms (extra-axioms lattice)
                 :probabilities vector))

(defmethod make-probabilistic-lattice ((lattice lattice) probability &key (check t))
  (check-type probability (or function list))
  (%probabilistic-lattice lattice (%probability-vector lattice probability) :check check))

(defmethod probability-valuation-p ((lattice lattice) probability)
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
  (let* ((n (%cardinality lattice))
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

(defmethod height-probability ((lattice lattice))
  (multiple-value-bind (modular witnesses) (modular-p lattice)
    (unless modular
      (hl-error "~S is not modular (x, y, z = ~{~S~^, ~}), so it carries no ~
                 L-probability (Narens, Thm. 4.11)."
                lattice witnesses)))
  (when (= 1 (%cardinality lattice))
    (hl-error "~S has one element, so P(0) = 0 and P(1) = 1 cannot both hold." lattice))
  (let* ((rank (%ranks lattice))
         (total (svref rank (%unit lattice))))
    (make-probabilistic-lattice
     lattice
     (lambda (x) (/ (svref rank (element-index lattice x)) total)))))

(defmethod l-probabilistic-p ((lattice lattice))
  (multiple-value-bind (modular witnesses) (modular-p lattice)
    (cond ((not modular) (values nil witnesses))
          ((= 1 (%cardinality lattice)) (values nil nil))
          (t (values t (height-probability lattice))))))
