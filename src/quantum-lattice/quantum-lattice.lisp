;;;; quantum-lattice/quantum-lattice.lisp -- orthomodular lattices with a state

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; The postulate of milestone 1.4.0 of ROADMAP.md. A state is the
;;;; orthoprobability of L. Narens, "Topological and Orthomodular Modeling of
;;;; Context in Behavioral Science", Frontiers in Physics 5:4 (2017): a map s
;;;; into the rationals with s >= 0, s(0) = 0, s(1) = 1 and
;;;; s(x join y) = s(x) + s(y) whenever x <= y'. It may be 0 on elements other
;;;; than the zero, and it need not satisfy the valuation law, so a quantum
;;;; lattice is not a probabilistic lattice.
;;;;
;;;; A state is fixed by its values on the atoms, and a map on the atoms
;;;; extends to a state exactly when it is non-negative and sums to 1 over
;;;; every maximal set of orthogonal atoms: if A and B are orthogonal sets of
;;;; atoms with the same join x, then one set of atoms below x' completes
;;;; each of them to a maximal set, so their sums agree. So finding a state, or
;;;; the state nearest to measured frequencies, is a linear program over the
;;;; atoms, which is solved exactly.

(in-package #:hyperlattices/quantum-lattice)

;;; The class and its axioms

(defclass quantum-lattice (orthomodular-lattice quantum-hyperlattice)
  ((state :initarg :state :reader state-vector
          :documentation "Simple vector of rationals; entry I is the probability of element I."))
  (:documentation "A finite orthomodular lattice with a state s: s >= 0, s(0) = 0, s(1) = 1 and
s(x join y) = s(x) + s(y) whenever x <= y'. It is also a QUANTUM-HYPERLATTICE,
whose join is single-valued. Make instances with MAKE-QUANTUM-LATTICE,
FIND-STATE or ESTIMATE-STATE."))

(defmethod required-axioms append ((structure quantum-lattice))
  "A quantum lattice adds the axioms of a state to an orthomodular lattice's."
  '(:state-normalized :state-non-negative :state-additive))

;;; These axioms are a quantum hyperlattice's too, so the joins in them are
;;; those of the lattice of the meet: in a lattice, its own.

(defun %state-normalized-witness (s)
  "The zero, if its probability is not 0, or else the unit, if its
probability is not 1, as a one-element list, or NIL."
  (let ((state (state-vector s))
        (zero (%zero s))
        (unit (%unit s)))
    (cond ((/= 0 (svref state zero)) (list zero))
          ((/= 1 (svref state unit)) (list unit))
          (t nil))))

(defun %state-non-negative-witness (s)
  "An element whose probability is negative, as a one-element list, or NIL."
  (let ((i (position-if #'minusp (state-vector s))))
    (and i (list i))))

(defun %state-additive-witness (s)
  "An orthogonal pair on which the state does not add, or NIL."
  (let ((state (state-vector s)))
    (%pair-witness s (lambda (i j)
                       (or (not (%orthogonal s i j))
                           (= (svref state (%lattice-join s i j))
                              (+ (svref state i) (svref state j))))))))

(setf (gethash :state-normalized *axioms*)
      (cons "s(0) = 0 and s(1) = 1" #'%state-normalized-witness)
      (gethash :state-non-negative *axioms*)
      (cons "s(x) >= 0" #'%state-non-negative-witness)
      (gethash :state-additive *axioms*)
      (cons "s(x join y) = s(x) + s(y) when x <= y'" #'%state-additive-witness))

;;; Construction

(defun %state-vector (lattice state)
  "The probability of each element of LATTICE, in index order. STATE is a
function of an element or an alist from elements to rationals."
  (check-type state (or function list))
  (let ((vector (%element-values lattice state :element "state")))
    (loop for value across vector
          for x across (elements-vector lattice)
          unless (rationalp value)
            do (hl-error "The probability of ~S must be a rational, not ~S." x value))
    vector))

(defun %quantum-lattice (lattice vector &key check)
  "A QUANTUM-LATTICE on the orthomodular LATTICE with the state VECTOR."
  (%refine 'quantum-lattice lattice
           :orthocomplements (orthocomplement-vector lattice)
           :state vector
           :check check))

(defmethod make-quantum-lattice ((lattice orthomodular-lattice) state &key (check t))
  "Read STATE, then make the quantum lattice."
  (%quantum-lattice lattice (%state-vector lattice state) :check check))

(defmethod state-p ((lattice orthomodular-lattice) state)
  "Check the axioms of a state on an unchecked instance, and name the first
that fails."
  (let ((violations (axiom-violations (%quantum-lattice lattice (%state-vector lattice state))
                                      :axioms '(:state-normalized :state-non-negative
                                                :state-additive))))
    (if violations
        (values nil (first violations))
        (values t nil))))

(defmethod %with-joins ((lattice quantum-lattice) joins &key extra-axioms check)
  "With a state, a QUANTUM-HYPERLATTICE."
  (%rejoin 'quantum-hyperlattice lattice joins
           :state (state-vector lattice) :extra-axioms extra-axioms :check check))

;;; Readers

(defmethod probability ((structure quantum-lattice) x)
  "The probability of X in the state, from the state vector."
  (svref (state-vector structure) (element-index structure x)))

(defmethod probabilities ((structure quantum-lattice))
  "A fresh alist of (element . probability), in carrier order."
  (map 'list #'cons (elements-vector structure) (state-vector structure)))

;;; States from their values on the atoms

(defun %atoms-of (structure i atoms)
  "Pairwise orthogonal members of ATOMS whose join is the element with index
I. In a finite orthomodular lattice taking each atom below I that is
orthogonal to those taken so far gives such a set."
  (let ((taken '())
        (join (%zero structure)))
    (dolist (a atoms (nreverse taken))
      (when (and (%leq structure a i) (%orthogonal structure a join))
        (push a taken)
        (setf join (%join structure join a))))))

(defun %extend-from-atoms (structure atoms values)
  "The vector on every element of STRUCTURE that adds VALUES, one for each of
ATOMS, over orthogonal atoms."
  (let ((value (make-hash-table)))
    (loop for a in atoms
          for v across values
          do (setf (gethash a value) v))
    (let ((vector (make-array (%cardinality structure))))
      (dotimes (i (length vector) vector)
        (setf (svref vector i)
              (loop for a in (%atoms-of structure i atoms) sum (gethash a value)))))))

(defun %sum-row (width positions coefficient right-hand-side)
  "A row of WIDTH unknowns with COEFFICIENT at each of POSITIONS."
  (let ((row (make-array (1+ width) :initial-element 0)))
    (dolist (k positions)
      (setf (svref row k) coefficient))
    (setf (svref row width) right-hand-side)
    row))

(defun %block-rows (structure atoms width)
  "A row for each maximal set of orthogonal atoms of STRUCTURE, saying that
its values sum to 1, and the list of those sets."
  (let ((sets (%maximal-orthogonal-sets structure)))
    (values (mapcar (lambda (set)
                      (%sum-row width (mapcar (lambda (a) (position a atoms)) set) 1 1))
                    sets)
            sets)))

(defun %integral (vector)
  "The rationals in VECTOR times their least common denominator, as a list."
  (let ((scale (reduce #'lcm vector :key #'denominator)))
    (map 'list (lambda (v) (* scale v)) vector)))

(defun %certificate (structure sets multipliers)
  "The alist of (atoms . integer) for the SETS of atoms with a non-zero
multiplier."
  (loop for set in sets
        for y in (%integral multipliers)
        unless (zerop y)
          collect (cons (mapcar (lambda (a) (index-element structure a)) set) y)))

(defmethod find-state ((lattice orthomodular-lattice))
  "Solve the linear program over the atoms, with nothing to minimize."
  (let* ((atoms (%atoms lattice))
         (width (length atoms)))
    (multiple-value-bind (rows sets) (%block-rows lattice atoms width)
      (multiple-value-bind (values least multipliers)
          (%linear-program rows width (make-array width :initial-element 0))
        (declare (ignore least))
        (if values
            (values (%quantum-lattice lattice (%extend-from-atoms lattice atoms values)) nil)
            (values nil (%certificate lattice sets multipliers)))))))

;;; Mixtures

(defun %check-same-lattice (first second)
  "Signal HYPERLATTICE-ERROR unless FIRST and SECOND are one orthomodular
lattice: the same elements in the same order, with the same join, which fixes
the meet, and the same orthocomplement."
  (unless (and (= (%cardinality first) (%cardinality second))
               (every (carrier-test first) (elements-vector first) (elements-vector second))
               (equalp (join-table first) (join-table second))
               (equalp (orthocomplement-vector first) (orthocomplement-vector second)))
    (hl-error "~S and ~S are not states of one lattice, so they have no mixture." first second)))

(defun %check-weight (weight)
  "Signal HYPERLATTICE-ERROR unless WEIGHT is a rational from 0 to 1."
  (unless (typep weight '(rational 0 1))
    (hl-error "The weight of a mixture must be a rational from 0 to 1, not ~S." weight)))

(defun %mixture (first second weight)
  "The vector WEIGHT FIRST + (1 - WEIGHT) SECOND."
  (map 'simple-vector (lambda (a b) (+ (* weight a) (* (- 1 weight) b))) first second))

(defmethod mix-states ((first quantum-lattice) (second quantum-lattice) weight)
  "States form a convex set, so the mixture needs no check."
  (%check-same-lattice first second)
  (%check-weight weight)
  (%quantum-lattice first (%mixture (state-vector first) (state-vector second) weight)))

;;; Products

(defmethod direct-product ((first quantum-lattice) (second quantum-lattice)
                           &key (check t) weight)
  "With WEIGHT, the quantum lattice with the state WEIGHT s1(x) + (1 - WEIGHT)
s2(y) at (x . y). Without, an orthomodular lattice with no state."
  (if weight
      (progn
        (%check-weight weight)
        (make-quantum-lattice (call-next-method first second :check nil)
                              (lambda (pair)
                                (+ (* weight (probability first (car pair)))
                                   (* (- 1 weight) (probability second (cdr pair)))))
                              :check check))
      (call-next-method first second :check check)))

;;; States from samples

(defun %context-frequencies (lattice context)
  "The relative frequency of each outcome in CONTEXT, an alist from the
outcomes of one measurement, as elements of LATTICE, to counts. Returns a
list of (index . frequency). The outcomes must be non-zero, pairwise
orthogonal and join to the unit."
  (unless (and (consp context) (proper-list-p context)
               (every (lambda (entry)
                        (and (consp entry) (typep (cdr entry) '(integer 0))))
                      context))
    (hl-error "A context must be an alist from outcomes to non-negative integer counts, not ~S." context))
  (let* ((indices (mapcar (lambda (entry) (element-index lattice (car entry))) context))
         (total (reduce #'+ context :key #'cdr)))
    (when (member (%zero lattice) indices)
      (hl-error "The zero can't be an outcome, in the context ~S." context))
    (loop for (i . others) on indices
          do (dolist (j others)
               (unless (%orthogonal lattice i j)
                 (hl-error "The outcomes ~S and ~S are not orthogonal, so they are not of one context."
                           (index-element lattice i) (index-element lattice j)))))
    (unless (= (%unit lattice) (%join-of lattice indices))
      (hl-error "The outcomes of the context ~S do not join to the unit, so some outcome is missing." context))
    (when (zerop total)
      (hl-error "The context ~S has no counts." context))
    (loop for i in indices
          for entry in context
          collect (cons i (/ (cdr entry) total)))))

(defmethod estimate-state ((lattice orthomodular-lattice) contexts)
  "Minimize t over states s with |s(x) - f| <= t for each outcome x of
relative frequency f. The unknowns are s on the atoms, t, and two slacks for
each frequency."
  (unless (and (consp contexts) (proper-list-p contexts))
    (hl-error "The contexts must be a non-empty list of alists, not ~S." contexts))
  (let* ((observed (loop for context in contexts
                         nconc (%context-frequencies lattice context)))
         (atoms (%atoms lattice))
         (difference (length atoms))
         (width (+ 1 difference (* 2 (length observed))))
         (objective (make-array width :initial-element 0)))
    (setf (svref objective difference) 1)
    (multiple-value-bind (rows sets) (%block-rows lattice atoms width)
      (loop for (i . frequency) in observed
            for slack from (1+ difference) by 2
            for below = (mapcar (lambda (a) (position a atoms)) (%atoms-of lattice i atoms))
            for upper = (%sum-row width below 1 frequency)
            for lower = (%sum-row width below 1 frequency)
            do (setf (svref upper difference) -1
                     (svref upper slack) 1
                     (svref lower difference) 1
                     (svref lower (1+ slack)) -1)
               (setf rows (list* upper lower rows)))
      (multiple-value-bind (values least) (%linear-program rows width objective)
        (unless values
          (hl-error "~S has no state, so no frequencies can be estimated on its ~D blocks."
                    lattice (length sets)))
        (values (%quantum-lattice lattice
                                  (%extend-from-atoms lattice atoms (subseq values 0 difference)))
                least)))))
