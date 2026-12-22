;;;; quantum-hyperlattice.lisp -- orthomodular hyperlattices with a state

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; The postulate of milestone 1.5.0 of ROADMAP.md. A quantum hyperlattice is
;;;; an orthomodular hyperlattice with a state s of the lattice L of its meet,
;;;; optionally the diagonal of a decoherence functional D of L. Both are read
;;;; at the join of L, so the states and the functionals of the hyperlattice
;;;; are exactly those of L, and the other elements of a join put no condition
;;;; on them.
;;;;
;;;; So MEET-LATTICE gives a quantum lattice with everything a quantum
;;;; hyperlattice has but its hyperjoin, and most methods here ask it. The
;;;; axioms of a state and of D are those of the quantum lattices, registered
;;;; in quantum-lattice/, where the joins are joins of L.

(in-package #:hyperlattices/quantum-hyperlattice)

;;; The classes

(defclass quantum-hyperlattice (orthomodular-hyperlattice)
  ((state :initarg :state :reader state-vector
          :documentation "Simple vector of rationals; entry I is the probability of element I."))
  (:documentation "A finite orthomodular hyperlattice with a state s of the lattice of its
meet: s >= 0, s(0) = 0, s(1) = 1 and s(x u y) = s(x) + s(y) whenever x <= y',
for the join x u y of that lattice. Make instances with
MAKE-QUANTUM-HYPERLATTICE."))

(defclass decoherence-quantum-hyperlattice (quantum-hyperlattice)
  ((decoherence :initarg :decoherence :reader decoherence-matrix
                :documentation "Simple vector of complex rationals; entry I*N+J is D(i, j)."))
  (:documentation "A quantum hyperlattice whose state is the diagonal of a decoherence
functional D of the lattice of its meet, as in a DECOHERENCE-QUANTUM-LATTICE.
Make instances with MAKE-DECOHERENCE-QUANTUM-HYPERLATTICE."))

(defmethod required-axioms append ((structure quantum-hyperlattice))
  "A quantum hyperlattice adds the axioms of a state to an orthomodular
hyperlattice's."
  '(:state-normalized :state-non-negative :state-additive))

(defmethod required-axioms append ((structure decoherence-quantum-hyperlattice))
  "A decoherence functional adds Hermitian symmetry, D = 0 on orthogonal pairs,
additivity on them and strong positivity to the axioms of its state."
  '(:decoherence-hermitian :decoherence-orthogonal-zero :decoherence-orthogonal-additive
    :decoherence-strongly-positive))

(defmethod meet-lattice ((structure quantum-hyperlattice))
  "The quantum lattice L with the state of STRUCTURE."
  (%rejoin 'hyperlattices/quantum-lattice:quantum-lattice structure
           (lattice-join-table structure)
           :state (state-vector structure)))

(defmethod meet-lattice ((structure decoherence-quantum-hyperlattice))
  "The quantum lattice L with the decoherence functional of STRUCTURE."
  (%rejoin 'hyperlattices/quantum-lattice:decoherence-quantum-lattice structure
           (lattice-join-table structure)
           :state (state-vector structure)
           :decoherence (decoherence-matrix structure)))

;;; Construction: make the quantum lattice, then put the hyperjoin back

(defun %with-joins-of (lattice hyperlattice check)
  "LATTICE with the hyperjoin and the extra axioms of HYPERLATTICE."
  (%with-joins lattice (join-table hyperlattice)
               :extra-axioms (extra-axioms hyperlattice)
               :check check))

(defmethod make-quantum-hyperlattice ((hyperlattice orthomodular-hyperlattice) state
                                      &key (check t))
  "Read STATE, then make the quantum hyperlattice."
  (%with-joins-of (make-quantum-lattice (meet-lattice hyperlattice) state :check nil)
                  hyperlattice check))

(defmethod make-quantum-hyperlattice ((lattice orthomodular-lattice) state &key (check t))
  "A lattice makes a QUANTUM-LATTICE."
  (make-quantum-lattice lattice state :check check))

(defmethod make-decoherence-quantum-hyperlattice ((hyperlattice orthomodular-hyperlattice)
                                                  functional &key (check t))
  "Read FUNCTIONAL, then make the quantum hyperlattice."
  (%with-joins-of (make-decoherence-quantum-lattice (meet-lattice hyperlattice) functional
                                                    :check nil)
                  hyperlattice check))

(defmethod make-decoherence-quantum-hyperlattice ((lattice orthomodular-lattice) functional
                                                  &key (check t))
  "A lattice makes a DECOHERENCE-QUANTUM-LATTICE."
  (make-decoherence-quantum-lattice lattice functional :check check))

(defmethod state-p ((hyperlattice orthomodular-hyperlattice) state)
  "The states are those of the lattice of the meet."
  (state-p (meet-lattice hyperlattice) state))

;;; Readers

(defmethod probability ((structure quantum-hyperlattice) x)
  "The probability of X in the state, from the state vector."
  (svref (state-vector structure) (element-index structure x)))

(defmethod probabilities ((structure quantum-hyperlattice))
  "A fresh alist of (element . probability), in carrier order."
  (map 'list #'cons (elements-vector structure) (state-vector structure)))

(defmethod decoherence ((structure decoherence-quantum-hyperlattice) x y)
  "D(X, Y), from the decoherence matrix."
  (%ref (decoherence-matrix structure) (%cardinality structure)
        (element-index structure x) (element-index structure y)))

(defmethod conditional-quasiprobability ((structure decoherence-quantum-hyperlattice) x given)
  "D(X, GIVEN) / D(GIVEN, GIVEN), from the lattice of the meet."
  (conditional-quasiprobability (meet-lattice structure) x given))

(defmethod strongly-positive-p ((structure decoherence-quantum-hyperlattice))
  "True unless STRUCTURE was made with no check, since it is an axiom here."
  (strongly-positive-p (meet-lattice structure)))

;;; Mixtures and products

(defmethod mix-states ((first quantum-hyperlattice) (second quantum-hyperlattice) weight)
  "Mix the states, or the decoherence functionals, on the lattice of the meet."
  (let ((mixture (mix-states (meet-lattice first) (meet-lattice second) weight)))
    (unless (equalp (join-table first) (join-table second))
      (hl-error "~S and ~S have different joins, so they have no mixture." first second))
    (%with-joins-of mixture first nil)))

(defmethod direct-product ((first quantum-hyperlattice) (second quantum-hyperlattice)
                           &key (check t) weight)
  "With WEIGHT, the product of the quantum lattices of the meets, which has a
state, takes the hyperjoin. Without, there is no state."
  (%hyperproduct first second
                 (direct-product (meet-lattice first) (meet-lattice second)
                                 :check nil :weight weight)
                 check))
