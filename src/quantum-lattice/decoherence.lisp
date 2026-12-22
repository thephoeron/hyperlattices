;;;; quantum-lattice/decoherence.lisp -- decoherence functionals on a quantum lattice

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; Sources:
;;;;   C. J. Isham, "Quantum Logic and the Histories Approach to Quantum
;;;;     Theory", J. Math. Phys. 35 (1994) 2157-2185, arXiv gr-qc/9308006v1,
;;;;     axiom H4 (pp. 26-27) and footnote 17 (p. 10): a decoherence
;;;;     functional is Hermitian, non-negative on the diagonal, normalized, and
;;;;     additive on x and y with x <= y'.
;;;;   J. Martin, D. O'Connor, R. D. Sorkin, "The Random Walk in Generalized
;;;;     Quantum Theory", Phys. Rev. D 71 (2005) 024029, arXiv
;;;;     gr-qc/0403085v2, Definition 1 (strong positivity).
;;;;   D. R. M. Arvidsson-Shukur et al., "Properties and Applications of the
;;;;     Kirkwood-Dirac Distribution", New J. Phys. 26 (2024) 121201, arXiv
;;;;     2403.18899v2: eq. (8), p. 5 (the distribution), and eq. (25), p. 7
;;;;     (its conditional form).
;;;;
;;;; This is not the decoherence functional of 1.3.0, which is additive on
;;;; every pair with meet 0. On MO2 that functional exists only with
;;;; D(1, x) = 1/2 on each atom, and its diagonal is not a state; see
;;;; ROADMAP.md. Here D is additive on orthogonal pairs only. It is also 0 on
;;;; them, so probabilities add inside a context and the diagonal is a state;
;;;; what D adds to the state is its values between elements of different
;;;; contexts, which carry the phase.

(in-package #:hyperlattices/quantum-lattice)

;;; The class and its axioms

(defclass decoherence-quantum-lattice (quantum-lattice decoherence-quantum-hyperlattice)
  ((decoherence :initarg :decoherence :reader decoherence-matrix
                :documentation "Simple vector of complex rationals; entry I*N+J is D(i, j)."))
  (:documentation "A quantum lattice whose state is the diagonal of a decoherence functional D:
Hermitian, additive in each argument on orthogonal pairs, 0 on orthogonal
pairs, and strongly positive, with s(x) = D(x, x). It is also a
DECOHERENCE-QUANTUM-HYPERLATTICE, whose join is single-valued. Make instances
with MAKE-DECOHERENCE-QUANTUM-LATTICE or BORN-LATTICE."))

(defmethod required-axioms append ((structure decoherence-quantum-lattice))
  "A decoherence functional adds Hermitian symmetry, D = 0 on orthogonal pairs,
additivity on them and strong positivity to the axioms of its state."
  '(:decoherence-hermitian :decoherence-orthogonal-zero :decoherence-orthogonal-additive
    :decoherence-strongly-positive))

(defun %orthogonal-zero-witness (s)
  "An orthogonal pair on which D is not 0, or NIL."
  (let ((d (decoherence-matrix s))
        (n (%cardinality s)))
    (%pair-witness s (lambda (i j)
                       (or (not (%orthogonal s i j))
                           (zerop (%ref d n i j)))))))

(defun %orthogonal-additive-witness (s)
  "A list (x y z) with x <= y' and D(x join y, z) /= D(x, z) + D(y, z), or NIL."
  (let ((d (decoherence-matrix s))
        (n (%cardinality s)))
    (dotimes (i n nil)
      (loop for j from i below n
            when (%orthogonal s i j)
              do (let ((k (%lattice-join s i j)))
                   (dotimes (z n)
                     (unless (= (%ref d n k z) (+ (%ref d n i z) (%ref d n j z)))
                       (return-from %orthogonal-additive-witness (list i j z)))))))))

(defun %strongly-positive-witness (s)
  "Indices whose matrix of D has a negative determinant, or NIL."
  (let ((d (decoherence-matrix s))
        (n (%cardinality s)))
    (%positive-semidefinite-witness (%matrix n (lambda (i j) (%ref d n i j))))))

(setf (gethash :decoherence-orthogonal-zero *axioms*)
      (cons "D(x, y) = 0 when x <= y'" #'%orthogonal-zero-witness)
      (gethash :decoherence-orthogonal-additive *axioms*)
      (cons "D(x join y, z) = D(x, z) + D(y, z) when x <= y'" #'%orthogonal-additive-witness)
      (gethash :decoherence-strongly-positive *axioms*)
      (cons "the matrix of D is positive semidefinite" #'%strongly-positive-witness))

;;; Construction

(defun %decoherence-quantum-lattice (lattice vector &key check)
  "A DECOHERENCE-QUANTUM-LATTICE on the orthomodular LATTICE with the row by
row VECTOR of D, whose state is the real part of the diagonal."
  (let* ((n (%cardinality lattice))
         (state (make-array n)))
    (dotimes (i n)
      (setf (svref state i) (realpart (%ref vector n i i))))
    (%refine 'decoherence-quantum-lattice lattice
             :orthocomplements (orthocomplement-vector lattice)
             :state state
             :decoherence vector
             :check check)))

(defmethod make-decoherence-quantum-lattice ((lattice orthomodular-lattice) functional
                                             &key (check t))
  "Read FUNCTIONAL, then make the quantum lattice."
  (check-type functional (or function list))
  (%decoherence-quantum-lattice lattice (%decoherence-vector lattice functional) :check check))

(defmethod %with-joins ((lattice decoherence-quantum-lattice) joins &key extra-axioms check)
  "With a decoherence functional, a DECOHERENCE-QUANTUM-HYPERLATTICE."
  (%rejoin 'decoherence-quantum-hyperlattice lattice joins
           :state (state-vector lattice) :decoherence (decoherence-matrix lattice)
           :extra-axioms extra-axioms :check check))

(defmethod direct-product ((first decoherence-quantum-lattice)
                           (second decoherence-quantum-lattice) &key (check t) weight)
  "With WEIGHT, the functional is WEIGHT D1(x, z) + (1 - WEIGHT) D2(y, w) at
(x . y) and (z . w), whose diagonal is the state of the product."
  (if weight
      (progn
        (%check-weight weight)
        (make-decoherence-quantum-lattice
         (call-next-method first second :check nil)
         (lambda (p q)
           (+ (* weight (decoherence first (car p) (car q)))
              (* (- 1 weight) (decoherence second (cdr p) (cdr q)))))
         :check check))
      (call-next-method first second :check check)))

(defmethod mix-states ((first decoherence-quantum-lattice) (second decoherence-quantum-lattice)
                       weight)
  "Every axiom of D is linear or holds on a convex set, so the mixture of two
decoherence functionals is one, and its state is the mixture of theirs."
  (%check-same-lattice first second)
  (%check-weight weight)
  (%decoherence-quantum-lattice first (%mixture (decoherence-matrix first)
                                                (decoherence-matrix second)
                                                weight)))

;;; Readers

(defmethod decoherence ((structure decoherence-quantum-lattice) x y)
  "D(X, Y), from the decoherence matrix."
  (%ref (decoherence-matrix structure) (%cardinality structure)
        (element-index structure x) (element-index structure y)))

(defmethod strongly-positive-p ((structure decoherence-quantum-lattice))
  "True unless STRUCTURE was made with no check, since it is an axiom here."
  (let ((witness (%strongly-positive-witness structure)))
    (if witness
        (values nil (apply #'%index-elements structure witness))
        (values t nil))))

(defmethod conditional-quasiprobability ((structure decoherence-quantum-lattice) x given)
  "D(X, GIVEN) / D(GIVEN, GIVEN)."
  (let ((weight (probability structure given)))
    (when (zerop weight)
      (hl-error "~S has probability 0, so nothing can be conditioned on it." given))
    (/ (decoherence structure x given) weight)))

;;; Density matrices

(defun %check-projector (atom matrix size)
  "Signal HYPERLATTICE-ERROR unless MATRIX, given for ATOM, is a non-zero
projector of SIZE."
  (unless (%square-matrix-p matrix)
    (hl-error "The projector of ~S must be a square array of rationals or complex rationals, not ~S."
              atom matrix))
  (unless (= size (array-dimension matrix 0))
    (hl-error "The projector of ~S has size ~D where another has size ~D."
              atom (array-dimension matrix 0) size))
  (unless (and (%hermitian-p matrix)
               (%matrix= matrix (%product matrix matrix))
               (plusp (%trace-of-product matrix matrix)))
    (hl-error "The matrix ~S of ~S is not a non-zero projector." matrix atom)))

(defun %projectors (lattice projectors)
  "The projector of each element of LATTICE, in index order, as a simple
vector, and their size. PROJECTORS is a function of an atom or an alist from
atoms to matrices. Orthogonal atoms must have orthogonal projectors, and
each maximal set of them must sum to the identity; the projector of any
other element is the sum over orthogonal atoms that join to it. Signals
HYPERLATTICE-ERROR when that fails, or when two elements get projectors
whose order is not theirs."
  (check-type projectors (or function list))
  (let* ((atoms (%atoms lattice))
         (matrices (make-hash-table))
         (size nil))
    (dolist (a atoms)
      (let* ((atom (index-element lattice a))
             (matrix (if (functionp projectors)
                         (funcall projectors atom)
                         (let ((entry (assoc atom projectors :test (carrier-test lattice))))
                           (unless entry
                             (hl-error "No projector is given for the atom ~S." atom))
                           (cdr entry)))))
        (unless size
          (setf size (if (%square-matrix-p matrix) (array-dimension matrix 0) 0)))
        (%check-projector atom matrix size)
        (setf (gethash a matrices) matrix)))
    (unless size
      (hl-error "~S has no atoms, so it has no projectors." lattice))
    (flet ((sum (indices)
             (%combination (mapcar (constantly 1) indices)
                           (mapcar (lambda (a) (gethash a matrices)) indices)
                           size)))
      ;; Projectors that sum to the identity are orthogonal to one another.
      (dolist (set (%maximal-orthogonal-sets lattice))
        (unless (%matrix= (sum set) (%identity-matrix size))
          (hl-error "The projectors of the orthogonal atoms ~{~S~^, ~} do not sum to the identity."
                    (apply #'%index-elements lattice set))))
      (let ((vector (make-array (%cardinality lattice))))
        (dotimes (i (length vector))
          (setf (svref vector i) (sum (%atoms-of lattice i atoms))))
        (dotimes (i (length vector))
          (dolist (a atoms)
            (unless (eq (%leq lattice a i)
                        (%matrix= (svref vector a) (%product (svref vector i) (svref vector a))))
              (hl-error "The projectors of ~S and ~S are not ordered as the elements are."
                        (index-element lattice a) (index-element lattice i)))))
        (values vector size)))))

(defun %check-density-matrix (matrix size)
  "Signal HYPERLATTICE-ERROR unless MATRIX is a density matrix of SIZE."
  (unless (and (%square-matrix-p matrix)
               (= size (array-dimension matrix 0))
               (%hermitian-p matrix)
               (= 1 (%trace-of-product matrix (%identity-matrix size)))
               (%positive-semidefinite-p matrix))
    (hl-error "~S is not a density matrix of size ~D: Hermitian, positive semidefinite, with trace 1."
              matrix size)))

(defmethod born-lattice ((lattice orthomodular-lattice) projectors density &key (check t))
  "D(x, y) = tr(P_x DENSITY P_y) = tr(P_y P_x DENSITY)."
  (multiple-value-bind (matrices size) (%projectors lattice projectors)
    (%check-density-matrix density size)
    (let* ((n (%cardinality lattice))
           (vector (make-array (* n n)))
           (right (map 'simple-vector (lambda (p) (%product density p)) matrices)))
      (dotimes (i n)
        (dotimes (j n)
          (setf (svref vector (+ (* i n) j))
                (%trace-of-product (svref matrices i) (svref right j)))))
      (%decoherence-quantum-lattice lattice vector :check check))))

;;; From a state back to a density matrix. The Hermitian matrices of size d
;;; are a real inner product space of dimension d^2 under (A, B) -> tr(A B).
;;; What is known about the density matrix R is the value of tr(A R) for some
;;; Hermitian A, so the shortest R is a combination of the A, found from their
;;; Gram matrix. When R is fixed by what is known, it is that one. When it is
;;; not, that one is still the only candidate of size 2, where the density
;;; matrices are the Hermitian matrices of trace 1 up to a fixed length, but a
;;; larger one that is not positive settles nothing.

(defun %shortest-solution (operators values size)
  "The shortest Hermitian matrix R with tr(A R) equal to each of VALUES, for A
the Hermitian OPERATORS of SIZE, and true when it is the only one; or NIL."
  (let ((count (length operators)))
    (multiple-value-bind (coefficients rank)
        (%solve (loop for a in operators
                      for value in values
                      collect (let ((row (make-array (1+ count))))
                                (loop for b in operators
                                      for k from 0
                                      do (setf (svref row k) (%trace-of-product a b)))
                                (setf (svref row count) value)
                                row))
                count)
      (and coefficients
           (values (%combination (coerce coefficients 'list) operators size)
                   (= rank (* size size)))))))

(defun %density-matrix (operators values size)
  "The values of REPRESENTING-DENSITY-MATRIX for a density matrix R of SIZE with
tr(A R) equal to each of VALUES, for A the Hermitian OPERATORS."
  (multiple-value-bind (matrix only) (%shortest-solution operators values size)
    (cond ((null matrix) (values nil :none))
          ((%positive-semidefinite-p matrix) (values matrix (if only :unique :found)))
          ((or only (<= size 2)) (values nil :none))
          (t (values nil :unknown)))))

(defmethod representing-density-matrix ((lattice quantum-lattice) projectors)
  "What is known is tr(P_x R) = s(x) for each atom x."
  (multiple-value-bind (matrices size) (%projectors lattice projectors)
    (let ((atoms (%atoms lattice)))
      (%density-matrix (mapcar (lambda (a) (svref matrices a)) atoms)
                       (mapcar (lambda (a) (svref (state-vector lattice) a)) atoms)
                       size))))

(defmethod representing-density-matrix ((lattice decoherence-quantum-lattice) projectors)
  "What is known is tr(P_y P_x R) = D(x, y) for each pair of atoms: the real
and the imaginary part of D are the values for the Hermitian matrices
(P_y P_x + P_x P_y)/2 and (P_y P_x - P_x P_y)/2i."
  (multiple-value-bind (matrices size) (%projectors lattice projectors)
    (let ((d (decoherence-matrix lattice))
          (n (%cardinality lattice))
          (operators '())
          (values '()))
      (loop for (x . others) on (%atoms lattice)
            do (dolist (y (cons x others))
                 (let* ((p (svref matrices x))
                        (q (svref matrices y))
                        (products (list (%product q p) (%product p q)))
                        (value (%ref d n x y)))
                   (push (%combination '(1/2 1/2) products size) operators)
                   (push (realpart value) values)
                   (unless (= x y)
                     (push (%combination '(#C(0 -1/2) #C(0 1/2)) products size) operators)
                     (push (imagpart value) values)))))
      (%density-matrix operators values size))))
