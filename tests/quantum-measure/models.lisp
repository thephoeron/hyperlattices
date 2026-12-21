;;;; tests/quantum-measure/models.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/quantum-measure-test)

;;; The tests of quantum measures: the postulate of milestone 1.3.0 of
;;; ROADMAP.md and its four brute-force checks.  The reference models below
;;; work on the lattice models of the 1.1.0 tests (elements 0..N-1, with
;;; join and meet tables), written from Sorkin's definitions, without the
;;; library's tables.
;;;
;;; Source: R. D. Sorkin, "Quantum Mechanics as Quantum Measure Theory",
;;; Mod. Phys. Lett. A 9 (1994) 3119-3128, arXiv gr-qc/9401003v2: eq. (1)
;;; defines I1, I2, I3 for mutually disjoint sets, and the lemma after it
;;; gives I3(a, b, c) = I2(a v b, c) - I2(a, c) - I2(b, c).  Here the sets
;;; are elements of a finite lattice, "disjoint" means a meet of 0, and the
;;; disjoint union is the join.

(defsuite all :parent hyperlattices-test:all
  :documentation "The tests of quantum measures and decoherence functionals.")
(defsuite known-answers :parent all
  :documentation "Fixed examples, worked by hand.")
(defsuite roadmap-checks :parent all
  :documentation "The brute-force checks of ROADMAP.md, milestone 1.3.0.")
(defsuite hardening :parent all
  :documentation "Malformed input and refusals.")

;;; Disjoint pairs and triples

(defun disjoint-pairs (m)
  "Every pair (x y), x < y as integers, of non-zero elements of the model M
whose meet is the zero."
  (let ((zero (model-zero m)) (n (model-n m)))
    (loop for x below n
          nconc (loop for y from (1+ x) below n
                      when (and (/= x zero) (/= y zero) (= (model-meet m x y) zero))
                        collect (list x y)))))

(defun disjoint-triples (m)
  "Every triple (a b c), a < b < c as integers, of non-zero elements of the
model M whose pairwise meets are the zero."
  (let ((pairs (disjoint-pairs m)))
    (loop for (a b) in pairs
          nconc (loop for c from (1+ b) below (model-n m)
                      when (and (member (list a c) pairs :test #'equal)
                                (member (list b c) pairs :test #'equal))
                        collect (list a b c)))))

(defun hypothesis-fails-p (m)
  "True when some disjoint triple (a b c) of the model M, in some order, has
(a v b) ^ c /= 0, so that Sorkin's lemma does not apply to it."
  (let ((zero (model-zero m)))
    (loop for (a b c) in (disjoint-triples m)
          thereis (or (/= zero (model-meet m (model-join m a b) c))
                      (/= zero (model-meet m (model-join m a c) b))
                      (/= zero (model-meet m (model-join m b c) a))))))

;;; Sorkin's interference terms on a lattice model

(defun model-i2 (m mu x y)
  "Sorkin's I2(x, y) = mu(x v y) - mu(x) - mu(y), for the vector MU."
  (- (svref mu (model-join m x y)) (svref mu x) (svref mu y)))

(defun model-i3 (m mu a b c)
  "Sorkin's I3(a, b, c) = mu(a v b v c) - mu(a v b) - mu(b v c) - mu(a v c)
+ mu(a) + mu(b) + mu(c), for the vector MU."
  (+ (svref mu (model-join m a (model-join m b c)))
     (- (svref mu (model-join m a b)))
     (- (svref mu (model-join m b c)))
     (- (svref mu (model-join m a c)))
     (svref mu a) (svref mu b) (svref mu c)))

;;; (M): measures with I2 = 0 on every disjoint pair

(defun unit-row (n k)
  "A list of N zeros with a 1 at K."
  (let ((row (make-list n :initial-element 0)))
    (setf (nth k row) 1)
    row))

(defun additive-measures (m)
  "A basis of the maps mu with mu(0) = 0 and I2 = 0 on every disjoint pair
of the model M, as simple vectors indexed by element."
  (let ((n (model-n m)))
    (null-space (cons (unit-row n (model-zero m))
                      (loop for (x y) in (disjoint-pairs m)
                            collect (let ((row (make-list n :initial-element 0)))
                                      (incf (nth (model-join m x y) row))
                                      (decf (nth x row))
                                      (decf (nth y row))
                                      row)))
                n)))

;;; (D): real parts of decoherence functionals, as symmetric matrices.  A
;;; form is a simple vector of the N(N+1)/2 entries B(i, j), i <= j.

(defun pair-index (n i j)
  "The position of B(i, j) = B(j, i) among the N(N+1)/2 entries of a form."
  (let ((lo (min i j)) (hi (max i j)))
    (+ (- (* lo n) (/ (* lo (1- lo)) 2)) (- hi lo))))

(defun form-entry (n form i j)
  "B(i, j) of the symmetric FORM on N elements."
  (svref form (pair-index n i j)))

(defun form-diagonal (m form)
  "The vector of B(x, x) for the FORM on the model M."
  (let* ((n (model-n m)) (diagonal (make-array n)))
    (dotimes (x n diagonal)
      (setf (svref diagonal x) (form-entry n form x x)))))

(defun additivity-row (m size x y z)
  "The row of B(x v y, z) - B(x, z) - B(y, z) = 0 over the SIZE entries of a
form on the model M."
  (let ((n (model-n m))
        (row (make-list size :initial-element 0)))
    (incf (nth (pair-index n (model-join m x y) z) row))
    (decf (nth (pair-index n x z) row))
    (decf (nth (pair-index n y z) row))
    row))

(defun additive-forms (m)
  "A basis of the symmetric B with B(x v y, z) = B(x, z) + B(y, z) whenever
x ^ y = 0 in the model M, the zero included, as forms."
  (let* ((n (model-n m))
         (size (/ (* n (1+ n)) 2))
         (zero (model-zero m)))
    (null-space (loop for x below n
                      nconc (loop for y from x below n
                                  when (= (model-meet m x y) zero)
                                    nconc (loop for z below n
                                                collect (additivity-row m size x y z))))
                size)))

;;; The entailment and its witnesses

(defun failing-triple (m measures)
  "A disjoint triple of the model M on which I3 does not vanish for some
vector in MEASURES, as (TRIPLE VECTOR), or NIL when I3 vanishes on them all,
and so on their span."
  (dolist (triple (disjoint-triples m) nil)
    (dolist (mu measures)
      (unless (zerop (apply #'model-i3 m mu triple))
        (return-from failing-triple (list triple mu))))))

(defun subsets-up-to (items k)
  "Every non-empty subset of ITEMS with at most K elements, as lists."
  (if (or (null items) (zerop k))
      '()
      (let ((rest (subsets-up-to (rest items) k)))
        (append (list (list (first items)))
                (mapcar (lambda (s) (cons (first items) s))
                        (remove-if (lambda (s) (>= (length s) k)) rest))
                rest))))

(defun combinations (k)
  "Every list of K integers from -3 to 3."
  (if (zerop k)
      (list '())
      (loop for rest in (combinations (1- k))
            nconc (loop for c from -3 to 3 collect (cons c rest)))))

(defun normalized-witness (m basis test &key (diagonal #'identity))
  "A vector v in the span of BASIS whose measure mu = (DIAGONAL v) has
mu >= 0 and mu(1) = 1 and satisfies TEST, a function of mu, or NIL.  The
search tries every combination of at most three basis vectors with integer
coefficients from -3 to 3, so NIL does not show that none exists."
  (let ((unit (model-unit m)))
    (dolist (vectors (subsets-up-to basis 3) nil)
      (dolist (coefficients (combinations (length vectors)))
        (let ((v (make-array (length (first vectors)) :initial-element 0)))
          (loop for c in coefficients
                for u in vectors
                do (dotimes (k (length v)) (incf (svref v k) (* c (svref u k)))))
          (let ((mu (funcall diagonal v)))
            (when (and (plusp (svref mu unit)) (every (lambda (x) (>= x 0)) mu))
              (let ((scale (svref mu unit)))
                (dotimes (k (length v)) (setf (svref v k) (/ (svref v k) scale)))
                (when (funcall test (funcall diagonal v))
                  (return-from normalized-witness v))))))))))

(defun covering-pairs (m)
  "The covering pairs (x y), x covered by y, of the model M."
  (let ((n (model-n m)))
    (loop for x below n
          nconc (loop for y below n
                      when (and (model-lt m x y)
                                (loop for z below n
                                      never (and (model-lt m x z) (model-lt m z y))))
                        collect (list x y)))))

(defstruct (sum-rule-result (:conc-name result-))
  "What check 2 found on one lattice."
  model lattice distributive modular triples hypothesis-fails
  measures forms measure-failure form-failure)

(defun sum-rule-search (&key (low 1) (high 8))
  "A SUM-RULE-RESULT for every lattice of LOW to HIGH elements."
  (loop for (m . lattice) in (lattices-up-to-8)
        when (<= low (model-n m) high)
          collect (let ((measures (additive-measures m))
                        (forms (additive-forms m)))
                    (make-sum-rule-result
                     :model m :lattice lattice
                     :distributive (model-distributive-p m) :modular (model-modular-p m)
                     :triples (disjoint-triples m) :hypothesis-fails (hypothesis-fails-p m)
                     :measures measures :forms forms
                     :measure-failure (failing-triple m measures)
                     :form-failure (failing-triple m (mapcar (lambda (f) (form-diagonal m f))
                                                             forms))))))

;;; Histories of a qubit, for checks 3 and 4.  A vector of C^2 is a list of
;;; two complex rationals, a projector a function on such lists.  A
;;; fine-grained history is a pair (A B): the projector A at the first time
;;; and B at the second.  A set of histories is a bit mask over a list of
;;; fine-grained histories, so the sets form the Boolean lattice of
;;; BOOLEAN-LATTICE, and its class operator is the sum of B A over its
;;; members.  The decoherence functional of a state given as a list of
;;; (WEIGHT . PSI), the density matrix the sum of WEIGHT |psi><psi|, is
;;;   D(S, T) = Tr(C_S rho C_T^dagger) = sum of WEIGHT <C_T psi, C_S psi>,
;;; the inner product conjugate-linear in its first argument.

(defun ket-0 (psi) (list (first psi) 0))
(defun ket-1 (psi) (list 0 (second psi)))
(defun ket-plus (psi)
  (let ((s (/ (+ (first psi) (second psi)) 2))) (list s s)))
(defun ket-minus (psi)
  (let ((d (/ (- (first psi) (second psi)) 2))) (list d (- d))))

(defparameter *histories*
  (list (list #'ket-0 #'ket-plus) (list #'ket-1 #'ket-plus)
        (list #'ket-0 #'ket-minus) (list #'ket-1 #'ket-minus))
  "The four fine-grained histories: |0> or |1> at the first time, then |+>
or |-> at the second.  Bit K of a set is history K.")

(defun vector+ (u v) (mapcar #'+ u v))

(defun class-vector (set psi)
  "C_SET psi: the sum over the histories in SET of B (A psi)."
  (let ((result (list 0 0)))
    (loop for (a b) in *histories*
          for k from 0
          when (logbitp k set)
            do (setf result (vector+ result (funcall b (funcall a psi)))))
    result))

(defun inner (u v)
  "<u, v>, conjugate-linear in U."
  (+ (* (conjugate (first u)) (first v)) (* (conjugate (second u)) (second v))))

(defun history-functional (state)
  "The decoherence functional of STATE, a list of (WEIGHT . PSI), as a
function of two sets of histories."
  (lambda (s tt)
    (loop for (weight . psi) in state
          sum (* weight (inner (class-vector tt psi) (class-vector s psi))))))

(defun history-algebra ()
  "The Boolean lattice of the sets of the four histories."
  (boolean-lattice (length *histories*)))
