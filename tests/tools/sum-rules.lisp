;;;; tests/tools/sum-rules.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

;;;; Prints what check 2 of ROADMAP.md, milestone 1.3.0, finds: on which
;;;; lattices does Sorkin's second sum rule (I2 = 0) fail to entail his third
;;;; (I3 = 0)?  From the repository root:
;;;;   sbcl --non-interactive --no-userinit --load tests/tools/sum-rules.lisp
;;;; prints a table by size, then every lattice on which the entailment
;;;; fails, with its covering pairs, one failing triple and a witness, then
;;;; every lattice on which Sorkin's lemma does not apply but the entailment
;;;; holds.  The search itself is SUM-RULE-SEARCH in
;;;; tests/quantum-measure/models.lisp, which the test suite checks.
;;;;
;;;; Source: R. D. Sorkin, "Quantum Mechanics as Quantum Measure Theory",
;;;; Mod. Phys. Lett. A 9 (1994) 3119-3128, arXiv gr-qc/9401003v2, eq. (1)
;;;; for I1, I2, I3 and the lemma after it.  Sorkin states them for mutually
;;;; disjoint sets; here the sets are elements of a finite lattice, "disjoint"
;;;; means a meet of 0, and the disjoint union is the join.
;;;;
;;;; For each lattice L with zero 0 and unit 1, both questions are linear,
;;;; so they are settled by exact linear algebra over the rationals, not by
;;;; sampling:
;;;;
;;;;   (M) Every map mu: L -> Q with mu(0) = 0 and mu(x v y) = mu(x) + mu(y)
;;;;       whenever x ^ y = 0 (I2 = 0 on every disjoint pair) forms a vector
;;;;       space V.  I2 = 0 entails I3 = 0 on L exactly when I3(a, b, c)
;;;;       vanishes on a basis of V for every disjoint triple (a, b, c).
;;;;
;;;;   (D) A decoherence functional is Hermitian and additive in each
;;;;       argument on disjoint pairs, and mu(x) = D(x, x).  Its real part B
;;;;       is symmetric and additive in the same way, and mu(x) = B(x, x),
;;;;       so only B decides I3 (Sorkin, p. 8 of v2: his I is twice the real
;;;;       part of the decoherence functional).  The symmetric B with
;;;;       B(x v y, z) = B(x, z) + B(y, z) whenever x ^ y = 0 form a vector
;;;;       space W, and the question is the same as in (M), for B(x, x).
;;;;
;;;; Where the entailment fails, the tool also looks for a witness with
;;;; mu >= 0 and mu(1) = 1, among combinations of at most three basis vectors
;;;; with integer coefficients from -3 to 3.  Finding none there would not
;;;; show that none exists, and the report says so.
;;;;
;;;; Sorkin's lemma, I3(a, b, c) = I2(a v b, c) - I2(a, c) - I2(b, c), needs
;;;; a v b to be disjoint from c.  The table also counts the lattices with a
;;;; disjoint triple on which that fails, (a v b) ^ c /= 0 for some order of
;;;; the triple: the entailment can only fail on those.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(push (uiop:getcwd) asdf:*central-registry*)
(ql:quickload "hyperlattices/test" :silent t)

(defpackage #:hyperlattices/sum-rules
  (:use #:common-lisp #:hyperlattices/quantum-measure-test)
  (:import-from #:hyperlattices/probabilistic-lattice-test
                #:model-n #:model-unit))

(in-package #:hyperlattices/sum-rules)

(defun i3-breaks (m triple)
  "A test of a measure vector: true when I3 of TRIPLE is not 0 on the model M."
  (lambda (mu) (/= 0 (apply #'model-i3 m mu triple))))

(defun describe-failure (m label failure basis &optional (diagonal #'identity))
  "Print the failing triple and basis vector of FAILURE, a list (TRIPLE MU),
for the model M, and a normalized witness from the span of BASIS, whose
measure is (DIAGONAL v)."
  (destructuring-bind ((a b c) mu) failure
    (let* ((witness (normalized-witness m basis (i3-breaks m (list a b c)) :diagonal diagonal))
           (measure (and witness (funcall diagonal witness))))
      (format t "    (~A) triple ~A: basis vector mu = ~A, I3 = ~A~%"
              label (list a b c) (coerce mu 'list) (model-i3 m mu a b c))
      (if measure
          (format t "        witness with mu >= 0, mu(1) = 1: mu = ~A~%~8@Tits I2 on disjoint pairs: ~A; I3~A = ~A~%"
                  (coerce measure 'list)
                  (remove-duplicates (loop for (x y) in (disjoint-pairs m)
                                           collect (model-i2 m measure x y)))
                  (list a b c) (model-i3 m measure a b c))
          (format t "        no witness with mu >= 0, mu(1) = 1 among the searched combinations~%")))))

(defun print-table (results)
  "Print the counts of RESULTS by size as a Markdown table."
  (format t "| Size | Lattices | Distributive | Modular | With a disjoint triple | Lemma's hypothesis fails | (M) I2 = 0 does not give I3 = 0 | (D) bi-additive D does not give I3 = 0 | Failures on distributive |~%")
  (format t "| ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |~%")
  (loop for n from 1 to 8
        for row = (remove n results :key (lambda (r) (model-n (result-model r))) :test #'/=)
        do (format t "|~{ ~A |~}~%"
                   (list n (length row)
                         (count-if #'result-distributive row)
                         (count-if #'result-modular row)
                         (count-if #'result-triples row)
                         (count-if #'result-hypothesis-fails row)
                         (count-if #'result-measure-failure row)
                         (count-if #'result-form-failure row)
                         (count-if (lambda (r) (and (result-distributive r)
                                                    (or (result-measure-failure r)
                                                        (result-form-failure r))))
                                   row)))))

(defun print-failures (results)
  "Print every result of RESULTS on which an entailment fails."
  (format t "~%Every lattice on which an entailment fails (elements 0..n-1, 0 the zero):~%")
  (dolist (r results)
    (let ((m (result-model r)))
      (when (or (result-measure-failure r) (result-form-failure r))
        (format t "~%  ~A elements, ~:[not distributive~;distributive~], ~:[not modular~;modular~]; covering pairs ~A~%"
                (model-n m) (result-distributive r) (result-modular r) (covering-pairs m))
        (when (result-measure-failure r)
          (describe-failure m "M" (result-measure-failure r) (result-measures r)))
        (when (result-form-failure r)
          (describe-failure m "D" (result-form-failure r) (result-forms r)
                            (lambda (f) (form-diagonal m f))))))))

(defun print-holds (results)
  "Print every result of RESULTS on which the lemma's hypothesis fails but
both entailments hold."
  (format t "~%Every lattice on which the lemma's hypothesis fails but both entailments hold:~%")
  (dolist (r results)
    (let ((m (result-model r)))
      (when (and (result-hypothesis-fails r)
                 (not (or (result-measure-failure r) (result-form-failure r))))
        (format t "~%  ~A elements, ~:[not distributive~;distributive~], ~:[not modular~;modular~]; covering pairs ~A~%    additive measures (M), a basis: ~A; ~:[none~;some~] with mu(1) = 1~%"
                (model-n m) (result-distributive r) (result-modular r) (covering-pairs m)
                (mapcar (lambda (v) (coerce v 'list)) (result-measures r))
                (some (lambda (v) (/= 0 (svref v (model-unit m)))) (result-measures r)))))))

(defun run ()
  "Run the search over every lattice up to 8 elements and print the results."
  (let ((results (sum-rule-search)))
    (format t "~&Sorkin's sum rules on every lattice up to 8 elements (~A ~A)~%~%"
            (lisp-implementation-type) (lisp-implementation-version))
    (print-table results)
    (print-failures results)
    (print-holds results)))

(run)
(uiop:quit 0)
