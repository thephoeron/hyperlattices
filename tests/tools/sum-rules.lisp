;;;; tests/tools/sum-rules.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

;;;; Brute-force check 2 of ROADMAP.md, milestone 1.3.0: on which lattices
;;;; does Sorkin's second sum rule (I2 = 0) fail to entail his third
;;;; (I3 = 0)?  From the repository root:
;;;;   sbcl --non-interactive --no-userinit --load tests/tools/sum-rules.lisp
;;;; prints a table by size, then every lattice on which the entailment
;;;; fails, with its covering pairs, one failing triple and a witness.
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
  (:use #:common-lisp)
  (:import-from #:hyperlattices/probabilistic-lattice-test
                #:lattices-up-to-8 #:model-n #:model-leq #:model-lt #:model-join
                #:model-meet #:model-zero #:model-unit #:model-modular-p
                #:model-distributive-p #:null-space))

(in-package #:hyperlattices/sum-rules)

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

;;; Sorkin's interference terms on a lattice

(defun i2 (m mu x y)
  "Sorkin's I2(x, y) = mu(x v y) - mu(x) - mu(y), for the vector MU."
  (- (svref mu (model-join m x y)) (svref mu x) (svref mu y)))

(defun i3 (m mu a b c)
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

;;; (D): real parts of decoherence functionals, as symmetric matrices

(defun pair-index (n i j)
  "The position of the unknown B(i, j) = B(j, i) among the N(N+1)/2
unknowns of a symmetric N x N matrix."
  (let ((lo (min i j)) (hi (max i j)))
    (+ (- (* lo n) (/ (* lo (1- lo)) 2)) (- hi lo))))

(defun additivity-row (m size x y z)
  "The row of B(x v y, z) - B(x, z) - B(y, z) = 0 over the SIZE unknowns of
a symmetric matrix on the model M."
  (let ((n (model-n m))
        (row (make-list size :initial-element 0)))
    (incf (nth (pair-index n (model-join m x y) z) row))
    (decf (nth (pair-index n x z) row))
    (decf (nth (pair-index n y z) row))
    row))

(defun additive-forms (m)
  "A basis of the symmetric B with B(x v y, z) = B(x, z) + B(y, z) whenever
x ^ y = 0 in the model M, each as the vector of its diagonal B(x, x)."
  (let* ((n (model-n m))
         (size (/ (* n (1+ n)) 2))
         (zero (model-zero m))
         (rows (loop for x below n
                     nconc (loop for y from x below n
                                 when (= (model-meet m x y) zero)
                                   nconc (loop for z below n
                                               collect (additivity-row m size x y z))))))
    (mapcar (lambda (form)
              (let ((diagonal (make-array n)))
                (dotimes (x n diagonal)
                  (setf (svref diagonal x) (svref form (pair-index n x x))))))
            (null-space rows size))))

;;; The entailment and its witnesses

(defun failing-triple (m basis)
  "A disjoint triple of the model M on which I3 does not vanish for some
vector in BASIS, as (TRIPLE VECTOR), or NIL when I3 vanishes on the whole
span."
  (dolist (triple (disjoint-triples m) nil)
    (dolist (mu basis)
      (unless (zerop (apply #'i3 m mu triple))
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

(defun normalized-witness (m basis triple)
  "A vector mu in the span of BASIS with mu >= 0, mu(1) = 1 and I3 of TRIPLE
non-zero, or NIL.  The search tries every combination of at most three
basis vectors with integer coefficients from -3 to 3."
  (let ((n (model-n m)) (unit (model-unit m)))
    (dolist (vectors (subsets-up-to basis 3) nil)
      (dolist (coefficients (combinations (length vectors)))
        (let ((mu (make-array n :initial-element 0)))
          (loop for c in coefficients
                for v in vectors
                do (dotimes (x n) (incf (svref mu x) (* c (svref v x)))))
          (when (and (plusp (svref mu unit)) (every (lambda (v) (>= v 0)) mu))
            (let ((scale (svref mu unit)))
              (dotimes (x n) (setf (svref mu x) (/ (svref mu x) scale)))
              (unless (zerop (apply #'i3 m mu triple))
                (return-from normalized-witness mu)))))))))

;;; Report

(defun covering-pairs (m)
  "The covering pairs (x y), x covered by y, of the model M."
  (let ((n (model-n m)))
    (loop for x below n
          nconc (loop for y below n
                      when (and (model-lt m x y)
                                (loop for z below n
                                      never (and (model-lt m x z) (model-lt m z y))))
                        collect (list x y)))))

(defun describe-failure (m label basis found)
  "Print the failing triple and witnesses that FOUND holds for the model M,
searching the span of BASIS for a normalized witness."
  (destructuring-bind ((a b c) mu) found
    (let ((witness (normalized-witness m basis (list a b c))))
      (format t "    (~A) triple ~A: basis vector mu = ~A, I3 = ~A~%"
              label (list a b c) (coerce mu 'list) (i3 m mu a b c))
      (if witness
          (format t "        witness with mu >= 0, mu(1) = 1: mu = ~A~%~8@Tits I2 on disjoint pairs: ~A; I3~A = ~A~%"
                  (coerce witness 'list)
                  (remove-duplicates (loop for (x y) in (disjoint-pairs m)
                                           collect (i2 m witness x y)))
                  (list a b c) (i3 m witness a b c))
          (format t "        no witness with mu >= 0, mu(1) = 1 among the searched combinations~%")))))

(defun run ()
  "Check the entailment on every lattice up to 8 elements and print the
results."
  (let ((rows (make-hash-table)) (failures '()) (holds '()))
    (dolist (entry (lattices-up-to-8))
      (let* ((m (car entry))
             (n (model-n m))
             (distributive (model-distributive-p m))
             (modular (model-modular-p m))
             (triples (disjoint-triples m))
             (hypothesis-fails (hypothesis-fails-p m))
             (fail-m (failing-triple m (additive-measures m)))
             (fail-d (failing-triple m (additive-forms m)))
             (row (or (gethash n rows) (setf (gethash n rows) (make-list 8 :initial-element 0)))))
        (incf (first row))
        (when distributive (incf (second row)))
        (when modular (incf (third row)))
        (when triples (incf (fourth row)))
        (when hypothesis-fails (incf (fifth row)))
        (when fail-m (incf (sixth row)))
        (when fail-d (incf (seventh row)))
        (when (and (or fail-m fail-d) distributive) (incf (eighth row)))
        (cond ((or fail-m fail-d)
               (push (list m distributive modular fail-m fail-d) failures))
              (hypothesis-fails
               (push m holds)))))
    (format t "~&Sorkin's sum rules on every lattice up to 8 elements (~A ~A)~%~%"
            (lisp-implementation-type) (lisp-implementation-version))
    (format t "| Size | Lattices | Distributive | Modular | With a disjoint triple | Lemma's hypothesis fails | (M) I2 = 0 does not give I3 = 0 | (D) bi-additive D does not give I3 = 0 | Failures on distributive |~%")
    (format t "| ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |~%")
    (loop for n from 1 to 8
          do (format t "|~{ ~A |~}~%" (cons n (gethash n rows))))
    (format t "~%Every lattice on which an entailment fails (elements 0..n-1, 0 the zero):~%")
    (dolist (failure (nreverse failures))
      (destructuring-bind (m distributive modular fail-m fail-d) failure
        (format t "~%  ~A elements, ~:[not distributive~;distributive~], ~:[not modular~;modular~]; covering pairs ~A~%"
                (model-n m) distributive modular (covering-pairs m))
        (when fail-m (describe-failure m "M" (additive-measures m) fail-m))
        (when fail-d (describe-failure m "D" (additive-forms m) fail-d))))
    (format t "~%Every lattice on which the lemma's hypothesis fails but both entailments hold:~%")
    (dolist (m (nreverse holds))
      (format t "~%  ~A elements, ~:[not distributive~;distributive~], ~:[not modular~;modular~]; covering pairs ~A~%    additive measures (M), a basis: ~A; ~:[none~;some~] with mu(1) = 1~%"
              (model-n m) (model-distributive-p m) (model-modular-p m) (covering-pairs m)
              (mapcar (lambda (v) (coerce v 'list)) (additive-measures m))
              (some (lambda (v) (/= 0 (svref v (model-unit m)))) (additive-measures m))))))

(run)
(uiop:quit 0)
