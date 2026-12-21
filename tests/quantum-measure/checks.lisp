;;;; tests/quantum-measure/checks.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/quantum-measure-test)

;;; The four brute-force checks of ROADMAP.md, milestone 1.3.0.

(defun element-alist (vector)
  "The alist (i . (svref VECTOR i)) over the indices of VECTOR, the form in
which the library takes a measure on a lattice model's elements 0..N-1."
  (loop for x below (length vector) collect (cons x (svref vector x))))

(defun form-functional (m form)
  "The functional (x y) -> B(x, y) of the symmetric FORM on the model M."
  (lambda (x y) (form-entry (model-n m) form x y)))

(deftest check-1-probabilistic-lattices-on-distributive-lattices
    (:suite roadmap-checks
     :claim "On each of the 36 distributive lattices of 1 to 8 elements, every valuation with P(0) = 0, so every probabilistic lattice of 1.1.0, has I2 = 0 on every disjoint pair and I3 = 0 on every disjoint triple, and the library accepts the height probability as a quantum measure with no interference")
  (let ((distributive (remove-if-not (lambda (e) (model-distributive-p (car e))) (lattices-up-to-8)))
        (model-wrong '())
        (library-wrong '()))
    (expect-equal 36 (length distributive) :description "1, 1, 1, 2, 3, 5, 8 and 15 of 1 to 8 elements")
    (loop for (m . lattice) in distributive
          do (dolist (v (valuation-space m))
               ;; The conditions are linear, so a basis of the valuations
               ;; decides them for every valuation.
               (unless (and (every (lambda (pair) (zerop (apply #'model-i2 m v pair))) (disjoint-pairs m))
                            (every (lambda (triple) (zerop (apply #'model-i3 m v triple)))
                                   (disjoint-triples m)))
                 (push (covering-pairs m) model-wrong)))
             (when (> (model-n m) 1)
               (let ((q (make-quantum-measure-hyperlattice lattice (probabilities (height-probability lattice)))))
                 (unless (and (typep q 'quantum-measure-lattice)
                              (every (lambda (pair) (equal '(0 (0)) (multiple-value-list (apply #'interference q pair))))
                                     (disjoint-pairs m)))
                   (push (covering-pairs m) library-wrong)))))
    (expect-equal '() model-wrong :description "valuations on distributive lattices obey both sum rules")
    (expect-equal '() library-wrong :description "the library agrees on the height probability")))

(deftest check-1-modular-lattices-that-are-not-distributive
    (:suite roadmap-checks
     :claim "On the 31 modular lattices of up to 8 elements that are not distributive, the height probability, a probabilistic lattice of 1.1.0, is a quantum measure exactly on the 16 that have no disjoint triple, where the third sum rule asks nothing, and fails it on the 15 that have one: distributivity is needed, as M3 shows")
  (let ((modular (remove-if (lambda (e) (or (not (model-modular-p (car e))) (model-distributive-p (car e))))
                            (lattices-up-to-8)))
        (wrong '())
        (with-triple 0))
    (expect-equal 31 (length modular))
    (loop for (m . lattice) in modular
          for triples = (disjoint-triples m)
          do (when triples (incf with-triple))
             (unless (eq (not triples)
                         (not (not (quantum-measure-p lattice (probabilities (height-probability lattice))))))
               (push (covering-pairs m) wrong)))
    (expect-equal 15 with-triple :description "modular, not distributive, with a disjoint triple")
    (expect-equal '() wrong :description "the height probability is a quantum measure exactly where there is no disjoint triple")))

(defun counts-by-size (results key)
  "The number of RESULTS of each size 1 to 8 for which KEY is true, as a list."
  (loop for n from 1 to 8
        collect (count-if (lambda (r) (and (= n (model-n (result-model r))) (funcall key r))) results)))

(deftest check-2-where-the-second-sum-rule-misses-the-third
    (:suite roadmap-checks
     :claim "Over every lattice of 1 to 8 elements, I2 = 0 fails to entail I3 = 0 on 1, 3, 9 and 32 lattices of 5 to 8 elements, none distributive; additivity of the real part of a decoherence functional fails on the same lattices; Sorkin's lemma's hypothesis fails on 1, 4, 17 and 82; and the library refuses every witness and accepts a normalized additive measure wherever the entailment holds and one is found")
  (let* ((results (sum-rule-search))
         (measure-failures (remove-if-not #'result-measure-failure results))
         (refused-wrongly '())
         (accepted-wrongly '())
         (accepted 0))
    (expect-equal '(1 1 1 2 5 15 53 222) (counts-by-size results (constantly t))
                  :description "the lattices of 1 to 8 elements (OEIS A006966)")
    (expect-equal '(0 0 0 0 1 4 17 83) (counts-by-size results #'result-triples)
                  :description "lattices with a disjoint triple")
    (expect-equal '(0 0 0 0 1 4 17 82) (counts-by-size results #'result-hypothesis-fails)
                  :description "lattices where (a v b) ^ c /= 0 on some disjoint triple")
    (expect-equal '(0 0 0 0 1 3 9 32) (counts-by-size results #'result-measure-failure)
                  :description "lattices where I2 = 0 does not give I3 = 0")
    (expect-equal '(0 0 0 0 1 3 9 32) (counts-by-size results #'result-form-failure)
                  :description "lattices where a bi-additive form does not give I3 = 0")
    (expect (every (lambda (r) (eq (not (result-measure-failure r)) (not (result-form-failure r)))) results)
            "the two searches fail on the same lattices")
    (expect (notany #'result-distributive measure-failures) "no failure is distributive")
    (expect (every #'result-hypothesis-fails measure-failures) "every failure breaks the lemma's hypothesis")
    (dolist (r results)
      (let* ((m (result-model r))
             (lattice (result-lattice r))
             (breaks (lambda (mu) (some (lambda (triple) (/= 0 (apply #'model-i3 m mu triple)))
                                        (disjoint-triples m)))))
        (if (result-measure-failure r)
            (let ((mu (normalized-witness m (result-measures r) breaks))
                  (form (normalized-witness m (result-forms r) breaks
                                            :diagonal (lambda (f) (form-diagonal m f)))))
              (unless (and mu form
                           (eq :third-sum-rule (first (nth-value 1 (quantum-measure-p lattice (element-alist mu)))))
                           (eq :third-sum-rule
                               (first (nth-value 1 (decoherence-functional-p lattice (form-functional m form))))))
                (push (covering-pairs m) refused-wrongly)))
            (let ((mu (normalized-witness m (result-measures r) (constantly t))))
              (when mu
                (incf accepted)
                (unless (quantum-measure-p lattice (element-alist mu))
                  (push (covering-pairs m) accepted-wrongly)))))))
    (expect-equal '() refused-wrongly
                  :description "every failure has a witness with mu >= 0 and mu(1) = 1 that the library refuses for the third sum rule, as a measure and as a decoherence functional")
    (expect-equal '() accepted-wrongly :description "the library accepts additive measures where the entailment holds")
    (expect-equal 235 accepted :description "lattices where the entailment holds and a normalized additive measure was found, as measured")))

;;; Checks 3 and 4: histories of a qubit (see the models).

(defparameter *psi-real* '(3/5 4/5) "The state 3/5 |0> + 4/5 |1>.")
(defparameter *psi-phase* '(3/5 #C(0 4/5)) "The state 3/5 |0> + 4i/5 |1>: the same probabilities, another phase.")
(defparameter *psi-other* '(4/5 -3/5) "The state 4/5 |0> - 3/5 |1>, orthogonal to *PSI-REAL*.")

(defun history-structure (state)
  "The decoherence structure of STATE on the sets of the four histories."
  (make-decoherence-hyperlattice (history-algebra) (history-functional state)))

(deftest check-3-two-time-histories-of-a-qubit
    (:suite roadmap-checks
     :claim "On the Boolean lattice of the sets of four two-time histories of a qubit (|0> or |1>, then |+> or |->), the decoherence functional of a pure and of a mixed rational state is Hermitian, additive, gives a quantum measure with I3 = 0 and is strongly positive, I2 = 2 Re D on every disjoint pair, and I2 of the histories |0>|+> and |1>|+> is 12/25 for 3/5 |0> + 4/5 |1>")
  (dolist (state (list (list (cons 1 *psi-real*))
                       (list (cons 1 *psi-phase*))
                       (list (cons 1/2 *psi-real*) (cons 1/2 *psi-other*))))
    (let ((d (history-structure state)))
      (expect (typep d 'decoherence-lattice))
      (expect (valid-p d))
      (expect-values '(t nil) (strongly-positive-p d))
      (expect (every (lambda (pair)
                       (= (apply #'interference d pair) (* 2 (realpart (apply #'decoherence d pair)))))
                     (loop for x from 1 below 16
                           nconc (loop for y from (1+ x) below 16
                                       when (zerop (logand x y)) collect (list x y))))
              "Sorkin's I2 is twice the real part of D, on every disjoint pair")))
  ;; |0>|+> is history 0 (bit 1) and |1>|+> history 1 (bit 2).  B A psi is
  ;; (3/10, 3/10) and (2/5, 2/5), so mu is 9/50 and 16/50, mu of both is
  ;; |(7/10, 7/10)|^2 = 49/50, and I2 = 49/50 - 25/50 = 12/25.
  (let ((d (history-structure (list (cons 1 *psi-real*)))))
    (expect-equal 9/50 (quantum-measure d 1))
    (expect-equal 8/25 (quantum-measure d 2))
    (expect-equal 49/50 (quantum-measure d 3))
    (expect-values '(12/25 (12/25)) (interference d 1 2))
    (expect-equal 6/25 (decoherence d 1 2))))

(deftest check-4-phases-that-probabilities-miss
    (:suite roadmap-checks
     :claim "3/5 |0> + 4/5 |1> and 3/5 |0> + 4i/5 |1> give the same probabilities 9/25 and 16/25 to |0> and |1> at the first time, but different decoherence functionals, D(|0>|+>, |1>|+>) = 6/25 against -6i/25, and different quantum measures of |+> at the second time, 49/50 against 1/2")
  (let ((real (history-structure (list (cons 1 *psi-real*))))
        (phase (history-structure (list (cons 1 *psi-phase*)))))
    ;; |0> at the first time is histories 0 and 2 (the set 5), |1> is 1 and
    ;; 3 (the set 10).  These sets form a Boolean algebra of their own, on
    ;; which mu is additive: a probabilistic lattice, the same for both.
    (dolist (d (list real phase))
      (expect-equal '(0 9/25 16/25 1) (mapcar (lambda (x) (quantum-measure d x)) '(0 5 10 15)))
      (expect-values '(0 (0)) (interference d 5 10)))
    (expect-equal 6/25 (decoherence real 1 2))
    (expect-equal #C(0 -6/25) (decoherence phase 1 2))
    (expect-equal 49/50 (quantum-measure real 3))
    (expect-equal 1/2 (quantum-measure phase 3))
    (expect (notevery (lambda (x)
                        (every (lambda (y) (= (decoherence real x y) (decoherence phase x y))) (iota 16)))
                      (iota 16))
            "the decoherence functionals differ")))
