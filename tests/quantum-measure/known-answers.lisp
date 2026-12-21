;;;; tests/quantum-measure/known-answers.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/quantum-measure-test)

;;; Fixed examples, each worked by hand in its comment.  The Boolean
;;; lattice of BOOLEAN-LATTICE encodes a subset as an integer, so on two
;;; atoms the elements are 0, 1, 2 and 3 = 1 v 2.

(defparameter *m3-halves* '((:bottom . 0) (:a . 1/2) (:b . 1/2) (:c . 1/2) (:top . 1))
  "The only probability valuation of M3 (each pair of atoms joins to the top,
so P(x) + P(y) = 1 for atoms x and y).")

(deftest m3-breaks-the-third-sum-rule (:suite known-answers :claim "On M3 with every atom at 1/2, I2 = 0 on every pair of atoms but I3(a, b, c) = 1 - 3 + 3/2 = -1/2, so the probability valuation is not a quantum measure")
  (let ((m3 (diamond-lattice)))
    (expect-values '(nil (:third-sum-rule :a :b :c)) (quantum-measure-p m3 *m3-halves*))
    (handler-case (progn (make-quantum-measure-hyperlattice m3 *m3-halves*)
                         (expect nil "the valuation is refused"))
      (axiom-violation (c)
        (expect-equal :third-sum-rule (axiom-violation-axiom c))
        (expect-equal '(:a :b :c) (axiom-violation-witnesses c))))
    (let ((unchecked (make-quantum-measure-hyperlattice m3 *m3-halves* :check nil)))
      (expect-values '(0 (0)) (interference unchecked :a :b))
      (expect-values '(-1/2 (-1/2)) (interference unchecked :a :b :c))
      (expect-values '(1/2 (1/2)) (interference unchecked :c) :description "I1 is the measure"))
    (expect (probability-valuation-p m3 *m3-halves*) "it is a probability valuation of 1.1.0")))

(deftest a-part-can-measure-more-than-the-whole (:suite known-answers :claim "Amplitudes 1 and -1/2 on two disjoint histories give, scaled so that the whole measures 1, the quantum measure 4, 1 and 1: accepted, with I2 = 1 - 4 - 1 = -4, and not monotone")
  (let* ((b2 (boolean-lattice 2))
         (measure '((0 . 0) (1 . 4) (2 . 1) (3 . 1)))
         (q (make-quantum-measure-hyperlattice b2 measure)))
    (expect (typep q 'quantum-measure-lattice))
    (expect (typep q 'quantum-measure-hyperlattice))
    (expect (typep q 'lattice))
    (expect (not (typep q 'probabilistic-hyperlattice)) "a quantum measure is not a probability")
    (expect-equal :least (measure-reading q) :description "reading (A) is the default")
    (expect-equal 4 (quantum-measure q 1))
    (expect-equal measure (quantum-measures q))
    (expect-values '(-4 (-4)) (interference q 1 2))
    (expect (subsetp '(:join-single-valued :measure-normalized :measure-non-negative :third-sum-rule)
                     (structure-axioms q)))
    (expect (not (probability-valuation-p b2 measure)) "it is not a probability valuation")))

(defun amplitude-functional (psi scale)
  "D(x, y) = SCALE psi(x) conj(psi(y)) for the amplitude PSI on the subsets
of two atoms: the decoherence functional of a pure state whose histories
have the amplitudes PSI(1) and PSI(2)."
  (lambda (x y) (* scale (funcall psi x) (conjugate (funcall psi y)))))

(defun two-amplitudes (one two)
  "The amplitude of each subset of two atoms: ONE on atom 1, TWO on atom 2."
  (lambda (x) (+ (if (logbitp 0 x) one 0) (if (logbitp 1 x) two 0))))

(deftest decoherence-of-two-amplitudes (:suite known-answers :claim "D(x, y) = 4 psi(x) conj(psi(y)) with psi 1 and -1/2 on the atoms is a strongly positive decoherence functional whose diagonal is the measure 4, 1, 1, and Sorkin's I2(1, 2) = -4 is twice the real part of D(1, 2) = -2")
  (let ((d (make-decoherence-hyperlattice (boolean-lattice 2)
                                          (amplitude-functional (two-amplitudes 1 -1/2) 4))))
    (expect (typep d 'decoherence-lattice))
    (expect (typep d 'quantum-measure-lattice) "a decoherence structure is a quantum measure structure")
    (expect-equal :every (measure-reading d))
    (expect-equal '((0 . 0) (1 . 4) (2 . 1) (3 . 1)) (quantum-measures d))
    (expect-equal -2 (decoherence d 1 2))
    (expect-values '(-4 (-4)) (interference d 1 2))
    (expect (= (interference d 1 2) (* 2 (realpart (decoherence d 1 2)))) "Sorkin, p. 8 of v2")
    (expect-values '(t nil) (strongly-positive-p d))
    (expect (subsetp '(:third-sum-rule :decoherence-hermitian :decoherence-additive)
                     (structure-axioms d)))))

(defun atom-functional (d11 d12 d22)
  "The functional on the subsets of two atoms that is additive in each
argument with D(1, 1) = D11, D(1, 2) = D12, D(2, 1) = conj(D12) and
D(2, 2) = D22."
  (lambda (x y)
    (loop for (i j value) in (list (list 0 0 d11) (list 0 1 d12)
                                   (list 1 0 (conjugate d12)) (list 1 1 d22))
          when (and (logbitp i x) (logbitp j y)) sum value)))

(deftest weakly-but-not-strongly-positive (:suite known-answers :claim "D(1, 1) = D(2, 2) = 1/2 and D(1, 2) = i, and D(1, 1) = 0, D(2, 2) = 1 and D(1, 2) = i/2, are decoherence functionals (their measures are non-negative) but not strongly positive: the matrices on 1 and 2 have determinants 1/4 - 1 and -1/4")
  (let ((d (make-decoherence-hyperlattice (boolean-lattice 2) (atom-functional 1/2 #C(0 1) 1/2))))
    (expect-equal '((0 . 0) (1 . 1/2) (2 . 1/2) (3 . 1)) (quantum-measures d))
    (expect-equal #C(0 1) (decoherence d 1 2))
    (expect-equal #C(0 -1) (decoherence d 2 1))
    (expect-values '(nil (1 2)) (strongly-positive-p d)))
  ;; With D(1, 1) = 0, D(2, 2) = 1 and D(1, 2) = i/2, the measure is 0, 1, 1
  ;; and the matrix on 1 and 2 has a zero diagonal entry beside a non-zero
  ;; one: determinant -1/4.
  (let ((d (make-decoherence-hyperlattice (boolean-lattice 2) (atom-functional 0 #C(0 1/2) 1))))
    (expect-equal '((0 . 0) (1 . 0) (2 . 1) (3 . 1)) (quantum-measures d))
    (expect-values '(nil (1 2)) (strongly-positive-p d))))

(deftest refusals-of-decoherence-functionals (:suite known-answers :claim "DECOHERENCE-FUNCTIONAL-P names Hermitian symmetry, additivity and the measure axioms when they fail, with witnesses")
  (let ((b2 (boolean-lattice 2)))
    (expect-values '(nil (:decoherence-hermitian 1 2))
                   (decoherence-functional-p b2 (lambda (x y) (if (and (= x 1) (= y 2)) #C(0 1) (if (= x y 3) 1 0)))))
    (expect-values '(nil (:decoherence-additive 0 1))
                   (decoherence-functional-p b2 (lambda (x y) (if (or (= x y 3) (and (= x 0) (= y 1)) (and (= x 1) (= y 0))) 1 0))))
    (expect-values '(nil (:measure-non-negative 1))
                   (decoherence-functional-p b2 (atom-functional -1 1 0)))
    (expect-values '(nil (:measure-normalized 3))
                   (decoherence-functional-p b2 (atom-functional 1 0 1)))
    (expect-values '(t nil) (decoherence-functional-p b2 (atom-functional 1/4 1/4 1/4)))
    (expect-values '(nil (:measure-normalized 0))
                   (quantum-measure-p b2 '((0 . 1/2) (1 . 1/2) (2 . 1/2) (3 . 1))))
    (let ((unchecked (make-decoherence-hyperlattice b2 (atom-functional 1 0 1) :check nil)))
      (expect (not (valid-p unchecked)) "an unchecked structure keeps the functional it was given")
      (expect-equal 2 (quantum-measure unchecked 3)))))

(deftest decoherence-on-a-hyperlattice (:suite known-answers :claim "On the upset hyperlattice of the Boolean lattice of two atoms, whose only non-zero disjoint pair 1, 2 joins to the unit alone, the functional of the amplitudes 1 and -1/2 is a decoherence functional, of a structure that is not a lattice")
  (let ((d (make-decoherence-hyperlattice (upset-hyperlattice (boolean-lattice 2))
                                          (amplitude-functional (two-amplitudes 1 -1/2) 4))))
    (expect (typep d 'decoherence-hyperlattice))
    (expect (not (typep d 'lattice)))
    (expect (not (typep d 'quantum-measure-lattice)))
    (expect-equal '((0 . 0) (1 . 4) (2 . 1) (3 . 1)) (quantum-measures d))
    (expect-values '(-4 (-4)) (interference d 1 2))))

;;; On the upset hyperlattice of the Boolean lattice of three atoms, x join y
;;; is every element at or above the lattice join.  The classical measure
;;; mu(S) = |S|/3 is monotone, so the least value on each join is mu at the
;;; lattice join, and reading (A) is the lattice's sum rule, which holds.
;;; Reading (B) asks I3 = 0 for every choice: choosing 7 for 1 join 2,
;;; where mu(3) = 2/3 and mu(7) = 1, gives I3(1, 2, 4) = 1 - 1 - 2/3 - 2/3
;;; + 1 = -1/3, among other values, so it fails.

(defun upset-b3 ()
  "The upset hyperlattice of the Boolean lattice of three atoms."
  (upset-hyperlattice (boolean-lattice 3)))

(defun counting-measure (x)
  "mu(S) = |S|/3 on the subsets of three atoms."
  (/ (logcount x) 3))

(deftest readings-on-an-upset-hyperlattice (:suite known-answers :claim "On the upset hyperlattice of the Boolean lattice of three atoms, the counting measure |S|/3 satisfies the third sum rule under reading (A), with I3(1, 2, 4) = 0, and fails it under reading (B)")
  (let ((least (make-quantum-measure-hyperlattice (upset-b3) #'counting-measure)))
    (expect (typep least 'quantum-measure-hyperlattice))
    (expect (not (typep least 'lattice)) "an upset hyperlattice is not a lattice")
    (expect-equal :least (measure-reading least))
    (multiple-value-bind (value every) (interference least 1 2 4)
      (expect-equal 0 value)
      (expect (member -1/3 every) "choosing 7 for 1 join 2 gives -1/3")
      (expect (> (length every) 1) "the choices give several values"))
    (expect-values '(nil (:third-sum-rule 1 2 4))
                   (quantum-measure-p (upset-b3) #'counting-measure :reading :every))
    (expect-signals axiom-violation
      (make-quantum-measure-hyperlattice (upset-b3) #'counting-measure :reading :every))))
