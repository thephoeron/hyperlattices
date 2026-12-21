;;;; tests/quantum-lattice/known-answers.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/quantum-lattice-test)

;;; Fixed examples, each worked by hand in its comment.

(deftest a-state-on-mo2 (:suite known-answers :claim "On MO2 any two probabilities give a state, it is not a probabilistic lattice, and its values read back")
  (let ((s (make-quantum-lattice (horizontal-lattice 2) (two-block-state 1/3 1))))
    (expect (typep s 'quantum-lattice))
    (expect (not (typep s 'probabilistic-lattice)))
    (expect-equal 1/3 (probability s 1))
    (expect-equal 0 (probability s -2))
    (expect-equal (two-block-state 1/3 1) (probabilities s))
    (expect (valid-p s))
    ;; s(1 v 2) + s(1 ^ 2) = 1, but s(1) + s(2) = 4/3.
    (expect (not (probability-valuation-p (horizontal-lattice 2) (two-block-state 1/3 1)))
            "a state need not satisfy the valuation law")))

(deftest axioms-of-a-state (:suite known-answers :claim "STATE-P names the first axiom that fails, with its witness: normalization, then the sign, then additivity on orthogonal pairs")
  (let ((mo2 (horizontal-lattice 2)))
    (flet ((state (&rest values) (mapcar #'cons (elements mo2) values)))
      (expect-values '(t nil) (state-p mo2 (state 0 1/2 1/2 0 1 1)))
      (expect-equal '(:state-normalized :bottom) (nth-value 1 (state-p mo2 (state 1/2 1/2 1/2 0 1 1))))
      (expect-equal '(:state-normalized :top) (nth-value 1 (state-p mo2 (state 0 1/2 1/2 0 1 1/2))))
      (expect-equal '(:state-non-negative -1) (nth-value 1 (state-p mo2 (state 0 3/2 -1/2 0 1 1))))
      (expect-equal '(:state-additive 2 -2) (nth-value 1 (state-p mo2 (state 0 1/2 1/2 0 1/2 1))))
      (expect-signals axiom-violation (make-quantum-lattice mo2 (state 0 1/2 1/2 0 1/2 1))))))

(deftest born-values-of-a-qubit (:suite known-answers :claim "For the state 3/5 |0> + 4i/5 |1>, measured along z and x: s(1) = 9/25, s(2) = 1/2, D(1, 2) = 9/50 - 6i/25 and Q(1 | 2) = 9/25 - 12i/25")
  ;; rho = ((9/25, -12i/25), (12i/25, 16/25)), and
  ;; D(1, 2) = tr(P_1 rho P_2) = (rho_11 + rho_12) / 2.
  (let ((l (born-lattice (horizontal-lattice 2) *z-and-x*
                         (matrix '((9/25 #C(0 -12/25)) (#C(0 12/25) 16/25))))))
    (expect (typep l 'decoherence-quantum-lattice))
    (expect-equal 9/25 (probability l 1))
    (expect-equal 1/2 (probability l 2))
    (expect-equal #C(9/50 -6/25) (decoherence l 1 2))
    (expect-equal #C(9/50 6/25) (decoherence l 2 1))
    (expect-equal 0 (decoherence l 1 -1))
    (expect-equal 9/25 (decoherence l 1 :top))
    (expect-equal #C(9/25 -12/25) (conditional-quasiprobability l 1 2))
    (expect-values '(t nil) (strongly-positive-p l))))

(deftest conditional-values-outside-0-and-1 (:suite known-answers :claim "For the state 3/5 |0> + 4/5 |1>, measured along z and x: Q(1 | 2) = 3/7 and Q(-1 | 2) = 4/7, but Q(1 | -2) = -3 and Q(-1 | -2) = 4")
  ;; <+|psi> = 7/5 sqrt(2) and <-|psi> = -1/5 sqrt(2); Q(1 | -2) is
  ;; <-|0><0|psi> / <-|psi> = 3 / (3 - 4).
  (let ((l (born-lattice (horizontal-lattice 2) *z-and-x* (projector-on '(3 4)))))
    (expect-equal '(3/7 4/7 -3 4)
                  (list (conditional-quasiprobability l 1 2) (conditional-quasiprobability l -1 2)
                        (conditional-quasiprobability l 1 -2) (conditional-quasiprobability l -1 -2)))))

(deftest the-postulate-of-1-3-0-on-mo2 (:suite known-answers :claim "On MO2 the postulate of 1.3.0, over pairs with meet 0, refuses the functional of a qubit, which is not additive on 1 and 2, and the only one that is additive on them, D = 1/4 between any two atoms, whose I3 is -5/4; the latter is refused here too, as its diagonal is no state")
  (let* ((mo2 (horizontal-lattice 2))
         (qubit (born-lattice mo2 *z-and-x* (projector-on '(3 4))))
         ;; Additive in each argument over pairs with meet 0, of any blocks.
         (only (lambda (x y)
                 (flet ((share (z) (case z (:bottom 0) (:top 1) (t 1/2))))
                   (* (share x) (share y))))))
    (expect-equal :decoherence-additive
                  (first (nth-value 1 (decoherence-functional-p
                                       mo2 (lambda (x y) (decoherence qubit x y))))))
    (expect-equal '(:third-sum-rule 1 -1 2) (nth-value 1 (decoherence-functional-p mo2 only)))
    ;; I3(x, y, z) = mu(1) - 3 mu(1) + 3 mu(x)
    (expect-equal -5/4 (+ 1 (* -3 1) (* 3 (funcall only 1 1))))
    (expect-equal '(:state-additive 1 -1)
                  (nth-value 1 (state-p mo2 (lambda (x) (funcall only x x)))))
    (expect-signals axiom-violation (make-decoherence-quantum-lattice mo2 only))))

(deftest axioms-of-a-decoherence-functional (:suite known-answers :claim "Each axiom of D is named when it is the one that fails: Hermitian symmetry, additivity on orthogonal pairs and strong positivity")
  (let ((mo2 (horizontal-lattice 2)))
    (flet ((violation (table)
             ;; TABLE holds D between the atoms 1, -1, 2, -2.
             (let ((atoms '(1 -1 2 -2)))
               (handler-case
                   (progn (make-decoherence-quantum-lattice
                           mo2 (lambda (x y)
                                 (loop for a in (case x (:bottom '()) (:top '(1 -1)) (t (list x)))
                                       sum (loop for b in (case y (:bottom '()) (:top '(1 -1)) (t (list y)))
                                                 sum (nth (position b atoms) (nth (position a atoms) table))))))
                          nil)
                 (axiom-violation (c) (axiom-violation-axiom c))))))
      ;; The maximally mixed state: D = 1/4 between the blocks.
      (expect-equal nil (violation '((1/2 0 1/4 1/4) (0 1/2 1/4 1/4) (1/4 1/4 1/2 0) (1/4 1/4 0 1/2))))
      (expect-equal :decoherence-hermitian
                    (violation '((1/2 0 #C(1/4 1/8) 1/4) (0 1/2 1/4 1/4) (1/4 1/4 1/2 0) (1/4 1/4 0 1/2))))
      (expect-equal :decoherence-orthogonal-additive
                    (violation '((1/2 0 1/8 1/4) (0 1/2 1/4 1/4) (1/8 1/4 1/2 0) (1/4 1/4 0 1/2))))
      ;; D(1, 2) = 1 while D(1, 1) = D(2, 2) = 1/2: the determinant of the
      ;; two is 1/4 - 1.
      (expect-equal :decoherence-strongly-positive
                    (violation '((1/2 0 1 -1/2) (0 1/2 -1/2 1) (1 -1/2 1/2 0) (-1/2 1 0 1/2)))))))

(deftest a-pooled-estimate (:suite known-answers :claim "Two experiments that share the outcome c, with frequencies 2/5 and 1/2 for it, fit no state; the nearest has s(c) = 9/20, 1/20 away from both")
  (let ((l (pasted-lattice '((a b c) (c d e)))))
    (multiple-value-bind (s difference)
        (estimate-state l '(((a . 30) (b . 30) (c . 40)) ((c . 50) (d . 25) (e . 25))))
      (expect-equal 1/20 difference)
      (expect-equal 9/20 (probability s 'c))
      (expect (valid-p s)))
    (multiple-value-bind (s difference)
        (estimate-state l '(((a . 1) (b . 2) (c . 1)) ((c . 100) (d . 300) (e . 0))))
      (expect-equal 0 difference :description "consistent counts are fitted exactly")
      (expect-equal '(1/4 1/2 1/4 3/4 0) (mapcar (lambda (x) (probability s x)) '(a b c d e))))
    ;; An outcome may be any element, here "not c".
    (multiple-value-bind (s difference) (estimate-state l '(((c . 1) ((:not c) . 3))))
      (expect-equal 0 difference)
      (expect-equal 1/4 (probability s 'c)))))

(deftest answers-of-representing-density-matrix (:suite known-answers :claim "A state sure of both z and x has no density matrix; the state of a pure qubit has one, found but not unique; with D it is unique; and where the shortest candidate on C^3 is not positive the answer is :UNKNOWN")
  (let ((mo2 (horizontal-lattice 2))
        (three (pasted-lattice '((e1 e2 e3) (f1 f2 f3))))
        (density (matrix '((9/25 #C(0 -12/25)) (#C(0 12/25) 16/25)))))
    (expect-values '(nil :none)
                   (representing-density-matrix (make-quantum-lattice mo2 (two-block-state 1 1)) *z-and-x*))
    ;; z and x don't measure the phase: the shortest solution has y = 0.
    (multiple-value-bind (matrix status)
        (representing-density-matrix (make-quantum-lattice mo2 (two-block-state 9/25 1/2)) *z-and-x*)
      (expect-equal :found status)
      (expect (matrix= matrix (bloch-matrix 0 0 -7/25))))
    (multiple-value-bind (matrix status)
        (representing-density-matrix (born-lattice mo2 *z-and-x* density) *z-and-x*)
      (expect-equal :unique status)
      (expect (matrix= matrix density)))
    ;; D for axes at right angles, asked with the projectors of closer axes:
    ;; the values between the blocks fit no Hermitian matrix.
    (expect-values '(nil :none)
                   (representing-density-matrix (born-lattice mo2 *z-and-x* density)
                                                (axis-projectors '(0 0 1) '(4/5 0 3/5))))
    ;; The projectors may be given by a function.
    (expect-equal :unique
                  (nth-value 1 (representing-density-matrix
                                (born-lattice mo2 *z-and-x* density)
                                (lambda (atom) (cdr (assoc atom *z-and-x*))))))
    ;; Sure of e1 and of f1: no density matrix does that either, but this
    ;; method can't show it.
    (let ((sure (estimate-state three '(((e1 . 1) (e2 . 0) (e3 . 0)) ((f1 . 1) (f2 . 0) (f3 . 0))))))
      (expect-values '(nil :unknown)
                     (representing-density-matrix sure (basis-projectors *two-bases*))))))

(deftest mixtures (:suite known-answers :claim "A mixture of decoherence functionals is the functional of the mixed density matrix, and one with a plain state keeps the state only")
  (let* ((mo2 (horizontal-lattice 2))
         (up (born-lattice mo2 *z-and-x* (bloch-matrix 0 1 0)))
         (down (born-lattice mo2 *z-and-x* (bloch-matrix 0 -1 0)))
         (half (mix-states up down 1/2))
         (third (mix-states up (make-quantum-lattice mo2 (two-block-state 1 1/2)) 1/3)))
    (expect-equal 'decoherence-quantum-lattice (class-name (class-of half)))
    (expect-equal '() (wrong-pairs half *z-and-x* (bloch-matrix 0 0 0)))
    (expect-equal 'quantum-lattice (class-name (class-of third)))
    (expect-equal 5/6 (probability third 1) :description "1/3 of 1/2 and 2/3 of 1")
    (expect (valid-p half))))
