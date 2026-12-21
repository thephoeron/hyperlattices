;;;; quantum-measure.lisp -- bounded hyperlattices with a quantum measure

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; The postulate of milestone 1.3.0 of ROADMAP.md, after
;;;;   R. D. Sorkin, "Quantum Mechanics as Quantum Measure Theory",
;;;;     Mod. Phys. Lett. A 9 (1994) 3119-3128, arXiv gr-qc/9401003v2:
;;;;     eq. (1) (the interference terms I_n), the lemma after it, and p. 8
;;;;     (the measure is half the diagonal of a real bi-additive I with
;;;;     non-negative diagonal; I is twice the real part of the decoherence
;;;;     functional).
;;;;   J. Martin, D. O'Connor, R. D. Sorkin, "The Random Walk in Generalized
;;;;     Quantum Theory", Phys. Rev. D 71 (2005) 024029, arXiv
;;;;     gr-qc/0403085v2, Definition 1 (strong positivity).
;;;;
;;;; A quantum measure on a bounded hyperlattice is a map mu into the
;;;; rationals with mu(0) = 0, mu(1) = 1, mu >= 0, and I3(a, b, c) = 0 for
;;;; every triple of non-zero elements with pairwise meets 0, the join
;;;; standing for Sorkin's disjoint union. It has no upper bound and need not
;;;; be monotone, so it is not a probability of 1.1.0 or 1.2.0. A join is a
;;;; set, so mu of a join is read as in 1.2.0:
;;;;
;;;;   :LEAST  mu of a join is the least value of mu on it
;;;;   :EVERY  the law holds for every choice of an element from each join
;;;;
;;;; The bound reading of 1.2.0 is an inequality and cannot state I3 = 0.
;;;;
;;;; A decoherence functional D is Hermitian, additive in each argument on
;;;; disjoint pairs, and gives the quantum measure mu(x) = D(x, x), so it
;;;; also satisfies mu(0) = 0, mu(1) = 1, mu >= 0 (weak positivity) and
;;;; I3 = 0. On a lattice that is not distributive, additivity alone does not
;;;; give I3 = 0 (check 2 of the roadmap, tests/tools/sum-rules.lisp), so
;;;; I3 = 0 is an axiom here, not a consequence. D is complex, so a join
;;;; that is a set has no least value of D: D is additive for every element
;;;; of the join, and a decoherence structure always takes reading :EVERY.
;;;; Additivity is asked of non-zero disjoint pairs, with D(0, z) = 0 for
;;;; every z; on a lattice that is additivity on every disjoint pair.

(in-package #:hyperlattices/quantum-measure)

(defparameter *measure-readings* '(:least :every)
  "The readings of the third sum rule on a join that is a set.")

;;; Classes

(defclass quantum-measure-hyperlattice (hyperlattice)
  ((measures :initarg :measures :reader measure-vector
             :documentation "Simple vector of rationals; entry I is the quantum measure of element I.")
   (reading :initarg :reading :initform :least :reader measure-reading
            :documentation "The reading of the third sum rule on joins: :LEAST or :EVERY."))
  (:documentation "A finite bounded join hyperlattice with a quantum measure mu (Sorkin 1994):
mu(0) = 0, mu(1) = 1, mu >= 0 and I3 = 0 on every triple of non-zero elements
with pairwise meets 0, under its reading. Make instances with
MAKE-QUANTUM-MEASURE-HYPERLATTICE."))

(defclass quantum-measure-lattice (lattice quantum-measure-hyperlattice)
  ()
  (:documentation "A finite lattice with a quantum measure. Every join is one element, so
the two readings agree. Make instances with MAKE-QUANTUM-MEASURE-HYPERLATTICE
on a LATTICE."))

(defclass decoherence-hyperlattice (quantum-measure-hyperlattice)
  ((decoherence :initarg :decoherence :reader decoherence-matrix
                :documentation "Simple vector of complex rationals; entry I*N+J is D(i, j)."))
  (:default-initargs :reading :every)
  (:documentation "A finite bounded join hyperlattice with a decoherence functional D:
Hermitian, additive in each argument on disjoint pairs for every element of
their join, D(0, z) = 0, and giving the quantum measure mu(x) = D(x, x), which
must satisfy the axioms of a QUANTUM-MEASURE-HYPERLATTICE under reading
:EVERY. Make instances with MAKE-DECOHERENCE-HYPERLATTICE."))

(defclass decoherence-lattice (quantum-measure-lattice decoherence-hyperlattice)
  ()
  (:documentation "A finite lattice with a decoherence functional. Make instances with
MAKE-DECOHERENCE-HYPERLATTICE on a LATTICE."))

(defmethod required-axioms append ((structure quantum-measure-hyperlattice))
  "A quantum measure adds mu(0) = 0 and mu(1) = 1, mu >= 0 and the third sum
rule to a hyperlattice's axioms."
  '(:measure-normalized :measure-non-negative :third-sum-rule))

(defmethod required-axioms append ((structure decoherence-hyperlattice))
  "A decoherence functional adds Hermitian symmetry and additivity in each
argument to the axioms of the quantum measure on its diagonal."
  '(:decoherence-hermitian :decoherence-additive))

;;; Joins of several elements

(defun %join-bitset (structure indices)
  "The bitset of the join of the elements with INDICES, a non-empty list:
the union of w join c over w in the join of the others."
  (let ((table (join-table structure))
        (n (%cardinality structure)))
    (reduce (lambda (set i) (%extend table n set (bit-singleton i)))
            (rest indices)
            :initial-value (bit-singleton (first indices)))))

(defun %measures-on (structure set)
  "The measures of the members of the bitset SET, as a list."
  (let ((mu (measure-vector structure)))
    (mapcar (lambda (i) (svref mu i)) (bitset-indices set))))

(defun %sums (sets)
  "The distinct sums of one number from each list in SETS."
  (reduce (lambda (sums values)
            (remove-duplicates (loop for s in sums nconc (mapcar (lambda (v) (+ s v)) values))))
          sets
          :initial-value '(0)))

(defun %interference (structure indices)
  "Sorkin's I_n of the elements with INDICES (eq. (1)): the sum over the
non-empty subsets S of (-1)^(n - |S|) times mu of the join of S. Returns the
value with mu of each join read as its least value, and the sorted list of
the values over every choice of an element from each join."
  (let* ((n (length indices))
         (least 0)
         (choices '()))
    (loop for mask from 1 below (ash 1 n)
          for subset = (loop for i in indices
                             for k from 0
                             when (logbitp k mask) collect i)
          for sign = (if (evenp (- n (length subset))) 1 -1)
          for values = (mapcar (lambda (v) (* sign v))
                               (%measures-on structure (%join-bitset structure subset)))
          do (incf least (if (= sign 1) (reduce #'min values) (reduce #'max values)))
             (push values choices))
    (values least (sort (%sums choices) #'<))))

;;; Axioms. Each reads the measure vector of the structure it checks.

(defun %measure-normalized-witness (structure)
  "The zero, if its measure is not 0, or else the unit, if its measure is
not 1, as a one-element list, or NIL."
  (let ((mu (measure-vector structure))
        (zero (%zero structure))
        (unit (%unit structure)))
    (cond ((/= 0 (svref mu zero)) (list zero))
          ((/= 1 (svref mu unit)) (list unit))
          (t nil))))

(defun %measure-non-negative-witness (structure)
  "An element whose measure is negative, as a one-element list, or NIL."
  (let ((mu (measure-vector structure)))
    (dotimes (i (%cardinality structure) nil)
      (when (minusp (svref mu i))
        (return (list i))))))

(defun %disjoint-triples (structure)
  "Every triple (a b c), a < b < c as indices, of non-zero elements of
STRUCTURE whose pairwise meets are the zero."
  (let* ((n (%cardinality structure))
         (zero (%zero structure))
         (disjoint (lambda (i j) (= zero (%meet structure i j)))))
    (loop for a below n
          unless (= a zero)
            nconc (loop for b from (1+ a) below n
                        when (and (/= b zero) (funcall disjoint a b))
                          nconc (loop for c from (1+ b) below n
                                      when (and (/= c zero)
                                                (funcall disjoint a c)
                                                (funcall disjoint b c))
                                        collect (list a b c))))))

(defun %third-sum-rule-witness (structure)
  "A triple of non-zero elements with pairwise meets 0 on which I3 is not 0
under the structure's reading, or NIL."
  (dolist (triple (%disjoint-triples structure) nil)
    (multiple-value-bind (least every) (%interference structure triple)
      (unless (ecase (measure-reading structure)
                (:least (zerop least))
                (:every (equal every '(0))))
        (return triple)))))

(defun %decoherence-hermitian-witness (structure)
  "A pair (i j) with D(j, i) not the conjugate of D(i, j), or NIL."
  (let ((d (decoherence-matrix structure))
        (n (%cardinality structure)))
    (dotimes (i n nil)
      (loop for j from i below n
            unless (= (%ref d n j i) (conjugate (%ref d n i j)))
              do (return-from %decoherence-hermitian-witness (list i j))))))

(defun %decoherence-additive-witness (structure)
  "A pair (0 z) with D(0, z) /= 0, or a list (x y w z) of a non-zero
disjoint pair x, y, an element w of their join and an element z with
D(w, z) /= D(x, z) + D(y, z), or NIL."
  (let* ((d (decoherence-matrix structure))
         (n (%cardinality structure))
         (zero (%zero structure)))
    (dotimes (z n)
      (unless (zerop (%ref d n zero z))
        (return-from %decoherence-additive-witness (list zero z))))
    (dotimes (x n nil)
      (loop for y from (1+ x) below n
            when (and (/= x zero) (/= y zero) (= zero (%meet structure x y)))
              do (dolist (w (bitset-indices (%ref (join-table structure) n x y)))
                   (dotimes (z n)
                     (unless (= (%ref d n w z) (+ (%ref d n x z) (%ref d n y z)))
                       (return-from %decoherence-additive-witness (list x y w z)))))))))

(setf (gethash :measure-normalized *axioms*)
      (cons "mu(0) = 0 and mu(1) = 1" #'%measure-normalized-witness)
      (gethash :measure-non-negative *axioms*)
      (cons "mu(x) >= 0" #'%measure-non-negative-witness)
      (gethash :third-sum-rule *axioms*)
      (cons "I3(a, b, c) = 0 on non-zero a, b, c with pairwise meets 0, as the structure's reading takes it"
            #'%third-sum-rule-witness)
      (gethash :decoherence-hermitian *axioms*)
      (cons "D(y, x) is the conjugate of D(x, y)" #'%decoherence-hermitian-witness)
      (gethash :decoherence-additive *axioms*)
      (cons "D(0, z) = 0, and D(w, z) = D(x, z) + D(y, z) for w in x join y when x meet y = 0"
            #'%decoherence-additive-witness))

;;; Construction

(defun %check-measure-reading (reading)
  "Signal HYPERLATTICE-ERROR unless READING is one of *MEASURE-READINGS*."
  (unless (member reading *measure-readings*)
    (hl-error "The reading of a quantum measure must be one of ~{~S~^, ~}, not ~S."
              *measure-readings* reading)))

(defun %check-bounded-structure (hyperlattice)
  "Signal HYPERLATTICE-ERROR unless HYPERLATTICE has a zero and a unit."
  (unless (bounded-p hyperlattice)
    (hl-error "~S has no ~:[zero~;unit~], so it carries no quantum measure with mu(0) = 0 and mu(1) = 1."
              hyperlattice (nth-value 1 (bottom hyperlattice)))))

(defun %element-values (structure function alist-key name)
  "The value of FUNCTION (a function or an alist) for each element of
STRUCTURE, or for each pair of elements when ALIST-KEY is :PAIR, in index
order, as a simple vector. NAME is used in error messages."
  (let* ((test (carrier-test structure))
         (carrier (elements-vector structure))
         (arguments (if (eq alist-key :pair)
                        (loop for x across carrier nconc (loop for y across carrier collect (list x y)))
                        (map 'list #'list carrier))))
    (when (listp function)
      (unless (and (proper-list-p function) (every #'consp function))
        (hl-error "A ~A alist must be a proper list of conses, not ~S." name function)))
    (map 'simple-vector
         (lambda (args)
           (if (listp function)
               (let ((entry (assoc (if (eq alist-key :pair) (cons (first args) (second args)) (first args))
                                   function
                                   :test (if (eq alist-key :pair)
                                             (lambda (a b) (and (consp b)
                                                                (funcall test (car a) (car b))
                                                                (funcall test (cdr a) (cdr b))))
                                             test))))
                 (unless entry
                   (hl-error "The ~A alist gives no value for ~{~S~^ and ~}." name args))
                 (cdr entry))
               (apply function args)))
         arguments)))

(defun %measure-vector (structure measure)
  "The quantum measure of each element of STRUCTURE, in index order. MEASURE
is a function of an element or an alist from elements to rationals."
  (let ((vector (%element-values structure measure :element "quantum measure")))
    (loop for value across vector
          for x across (elements-vector structure)
          unless (rationalp value)
            do (hl-error "The quantum measure of ~S must be a rational, not ~S." x value))
    vector))

(defun %decoherence-vector (structure functional)
  "D(x, y) for each pair of elements of STRUCTURE, row by row. FUNCTIONAL is
a function of two elements or an alist from conses (x . y) to rationals or
complex rationals."
  (let ((vector (%element-values structure functional :pair "decoherence functional"))
        (carrier (elements-vector structure))
        (n (%cardinality structure)))
    (dotimes (k (length vector) vector)
      (unless (typep (svref vector k) '(or rational (complex rational)))
        (hl-error "D(~S, ~S) must be a rational or a complex rational, not ~S."
                  (svref carrier (floor k n)) (svref carrier (mod k n)) (svref vector k))))))

(defun %quantum-measure-structure (class hyperlattice &rest initargs)
  "An instance of CLASS on the tables of HYPERLATTICE, with INITARGS."
  (apply #'make-instance class
         :elements (elements-vector hyperlattice)
         :index (index-table hyperlattice)
         :test (carrier-test hyperlattice)
         :join-table (join-table hyperlattice)
         :meet-table (meet-table hyperlattice)
         :extra-axioms (extra-axioms hyperlattice)
         initargs))

(defun %measure-class (hyperlattice)
  "QUANTUM-MEASURE-LATTICE for a lattice, QUANTUM-MEASURE-HYPERLATTICE otherwise."
  (if (typep hyperlattice 'lattice) 'quantum-measure-lattice 'quantum-measure-hyperlattice))

(defun %decoherence-class (hyperlattice)
  "DECOHERENCE-LATTICE for a lattice, DECOHERENCE-HYPERLATTICE otherwise."
  (if (typep hyperlattice 'lattice) 'decoherence-lattice 'decoherence-hyperlattice))

(defun %unchecked-measure-structure (hyperlattice measure reading)
  "An unchecked quantum measure structure of MEASURE on HYPERLATTICE."
  (check-type measure (or function list))
  (%check-measure-reading reading)
  (%check-bounded-structure hyperlattice)
  (%quantum-measure-structure (%measure-class hyperlattice) hyperlattice
                              :measures (%measure-vector hyperlattice measure)
                              :reading reading))

(defmethod make-quantum-measure-hyperlattice ((hyperlattice hyperlattice) measure
                                              &key (reading :least) (check t))
  "Check MEASURE, READING and that HYPERLATTICE is bounded, then make the
quantum measure structure, a QUANTUM-MEASURE-LATTICE when HYPERLATTICE is a
lattice."
  (let ((structure (%unchecked-measure-structure hyperlattice measure reading)))
    (when check
      (check-axioms structure))
    structure))

(defmethod quantum-measure-p ((hyperlattice hyperlattice) measure &key (reading :least))
  "Check mu(0) = 0, mu(1) = 1, mu >= 0 and the third sum rule under READING,
on an unchecked instance, and name the first axiom that fails."
  (let ((violations (axiom-violations (%unchecked-measure-structure hyperlattice measure reading)
                                      :axioms '(:measure-normalized :measure-non-negative
                                                :third-sum-rule))))
    (if violations
        (values nil (first violations))
        (values t nil))))

(defun %unchecked-decoherence-structure (hyperlattice functional)
  "An unchecked decoherence structure of FUNCTIONAL on HYPERLATTICE, whose
measures are the real parts of the diagonal of D."
  (check-type functional (or function list))
  (%check-bounded-structure hyperlattice)
  (let* ((d (%decoherence-vector hyperlattice functional))
         (n (%cardinality hyperlattice))
         (mu (make-array n)))
    (dotimes (i n)
      (setf (svref mu i) (realpart (%ref d n i i))))
    (%quantum-measure-structure (%decoherence-class hyperlattice) hyperlattice
                                :decoherence d :measures mu :reading :every)))

(defmethod make-decoherence-hyperlattice ((hyperlattice hyperlattice) functional &key (check t))
  "Check FUNCTIONAL and that HYPERLATTICE is bounded, then make the decoherence
structure, a DECOHERENCE-LATTICE when HYPERLATTICE is a lattice."
  (let ((structure (%unchecked-decoherence-structure hyperlattice functional)))
    (when check
      (check-axioms structure))
    structure))

(defmethod decoherence-functional-p ((hyperlattice hyperlattice) functional)
  "Check Hermitian symmetry, additivity and the quantum measure on the diagonal,
on an unchecked instance, and name the first axiom that fails."
  (let ((violations (axiom-violations (%unchecked-decoherence-structure hyperlattice functional)
                                      :axioms '(:decoherence-hermitian :decoherence-additive
                                                :measure-normalized :measure-non-negative
                                                :third-sum-rule))))
    (if violations
        (values nil (first violations))
        (values t nil))))

;;; Readers

(defmethod quantum-measure ((structure quantum-measure-hyperlattice) x)
  "The quantum measure of X, from the measure vector."
  (svref (measure-vector structure) (element-index structure x)))

(defmethod quantum-measures ((structure quantum-measure-hyperlattice))
  "A fresh alist of (element . quantum measure), in carrier order."
  (map 'list #'cons (elements-vector structure) (measure-vector structure)))

(defmethod interference ((structure quantum-measure-hyperlattice) &rest elements)
  "Check that ELEMENTS are non-zero with pairwise meets 0, then compute I_n."
  (when (null elements)
    (hl-error "INTERFERENCE needs at least one element."))
  (let ((indices (mapcar (lambda (x) (element-index structure x)) elements))
        (zero (%zero structure)))
    (loop for (i . rest) on indices
          do (when (= i zero)
               (hl-error "~S is the zero of ~S; Sorkin's I_n takes non-zero elements."
                         (index-element structure i) structure))
             (dolist (j rest)
               (unless (= zero (%meet structure i j))
                 (hl-error "~S and ~S meet in ~S, not in the zero, so they are not disjoint."
                           (index-element structure i) (index-element structure j)
                           (index-element structure (%meet structure i j))))))
    (multiple-value-bind (least every) (%interference structure indices)
      (values least every))))

(defmethod decoherence ((structure decoherence-hyperlattice) x y)
  "D(X, Y), from the decoherence matrix."
  (%ref (decoherence-matrix structure) (%cardinality structure)
        (element-index structure x) (element-index structure y)))

;;; Strong positivity (Martin, O'Connor and Sorkin 2005, Definition 1)

(defun %copy-matrix (structure)
  "A fresh N x N array of D(i, j) for STRUCTURE."
  (let* ((n (%cardinality structure))
         (d (decoherence-matrix structure))
         (a (make-array (list n n))))
    (dotimes (i n a)
      (dotimes (j n)
        (setf (aref a i j) (%ref d n i j))))))

(defun %positive-semidefinite-witness (a)
  "NIL when the Hermitian matrix A is positive semidefinite, and otherwise
a list of indices whose principal submatrix has a negative determinant.
Gaussian elimination on the diagonal, in exact arithmetic: a negative pivot,
or a zero pivot with a non-zero entry in its row, fails. A is modified."
  (let ((n (array-dimension a 0))
        (pivots '()))
    (dotimes (k n nil)
      (let ((pivot (realpart (aref a k k))))
        (cond ((minusp pivot)
               (return (sort (cons k pivots) #'<)))
              ((zerop pivot)
               (loop for j from (1+ k) below n
                     unless (zerop (aref a k j))
                       do (return-from %positive-semidefinite-witness
                            (sort (list* k j pivots) #'<))))
              (t
               (loop for i from (1+ k) below n
                     for factor = (/ (aref a i k) pivot)
                     unless (zerop factor)
                       do (loop for j from k below n
                                do (decf (aref a i j) (* factor (aref a k j)))))
               (loop for j from (1+ k) below n
                     do (setf (aref a k j) 0))
               (push k pivots)))))))

(defmethod strongly-positive-p ((structure decoherence-hyperlattice))
  "Check that the matrix of D over every element is positive semidefinite,
which holds exactly when every matrix [D(x_i, x_j)] over finitely many
elements is."
  (let ((witness (%positive-semidefinite-witness (%copy-matrix structure))))
    (if witness
        (values nil (mapcar (lambda (i) (index-element structure i)) witness))
        (values t nil))))
