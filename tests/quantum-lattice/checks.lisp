;;;; tests/quantum-lattice/checks.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/quantum-lattice-test)

;;; The checks of ROADMAP.md, milestone 1.4.0, that concern states.  Those
;;; about the lattices alone are in tests/ortholattice/.

(defun additive-dimension (n pairs)
  "The dimension of the space of the functions F on 0..N-1 with F(0) = 0 and
F(z) = F(x) + F(y) for each (x y z) of PAIRS."
  (length (null-space
           (cons (let ((row (make-list n :initial-element 0)))
                   (setf (nth 0 row) 1)
                   row)
                 (loop for (x y z) in pairs
                       collect (let ((row (make-list n :initial-element 0)))
                                 (incf (nth z row))
                                 (decf (nth x row))
                                 (decf (nth y row))
                                 row)))
           n)))

(deftest check-1-states-of-boolean-lattices
    (:suite roadmap-checks
     :claim "On 2^1 to 2^4 the states are exactly the probability measures: additivity on orthogonal pairs leaves one free value for each atom, every distribution on the atoms gives a state, and each state satisfies the valuation law")
  (loop for n from 1 to 4
        for full = (1- (ash 1 n))
        for l = (make-orthomodular-lattice (boolean-lattice n) (lambda (x) (logxor x full)))
        do (expect-equal n (additive-dimension
                            (1+ full)
                            (loop for x to full
                                  nconc (loop for y from x to full
                                              when (zerop (logand x y))
                                                collect (list x y (logior x y))))))
           ;; Every distribution with probabilities k/4 on the atoms.
           (let ((wrong 0)
                 (count 0))
             (labels ((choose (k left weights)
                        (if (= k 1)
                            (check (cons left weights))
                            (loop for w to left do (choose (1- k) (- left w) (cons w weights)))))
                      (check (weights)
                        (incf count)
                        (flet ((s (x) (loop for w in weights
                                            for i from 0
                                            when (logbitp i x) sum (/ w 4))))
                          (unless (and (state-p l #'s)
                                       (loop for x to full
                                             always (loop for y to full
                                                          always (= (+ (s x) (s y))
                                                                    (+ (s (logior x y)) (s (logand x y)))))))
                            (incf wrong)))))
               (choose n 4 '()))
             (expect-equal 0 wrong)
             (expect-equal (nth n '(nil 1 5 15 35)) count :description "distributions of 4 quarters on n atoms"))))

(deftest check-2-states-of-mo2-and-density-matrices
    (:suite roadmap-checks
     :claim "On MO2 the 21 x 21 states with probabilities k/20 have a density matrix, for the projectors along two axes, exactly when the shortest Bloch vector that gives them has length at most 1, and the library finds it: for axes at right angles, 317 of 441")
  (let ((mo2 (horizontal-lattice 2))
        (represented '()))
    (dolist (axis '((1 0 0) (4/5 0 3/5) (24/25 0 7/25) (20/101 0 99/101)))
      (let ((projectors (axis-projectors '(0 0 1) axis))
            (cosine (third axis))
            (wrong '())
            (count 0))
        (loop for i to 20
              do (loop for j to 20
                       for p = (/ i 20)
                       for q = (/ j 20)
                       ;; r . n = u and r . m = v, with r = a n + b m
                       for u = (1- (* 2 p))
                       for v = (1- (* 2 q))
                       for length = (/ (+ (* u u) (* v v) (* -2 u v cosine))
                                       (- 1 (* cosine cosine)))
                       do (multiple-value-bind (matrix status)
                              (representing-density-matrix
                               (make-quantum-lattice mo2 (two-block-state p q)) projectors)
                            (when matrix (incf count))
                            (unless (if (<= length 1)
                                        (and (eq status :found)
                                             (= 1 (matrix-trace matrix))
                                             (= p (matrix-trace (times matrix (cdr (assoc 1 projectors)))))
                                             (= q (matrix-trace (times matrix (cdr (assoc 2 projectors)))))
                                             ;; tr(R^2) = (1 + |r|^2) / 2
                                             (= (/ (1+ length) 2) (matrix-trace (times matrix matrix))))
                                        (and (null matrix) (eq status :none)))
                              (push (list p q) wrong)))))
        (expect-equal '() wrong)
        (push count represented)))
    (expect-equal 317 (car (last represented)) :description "the lattice points of a circle of radius 10")
    (expect (every (lambda (count) (< 0 count 441)) represented)
            "for each pair of axes some states are quantum and some are not")))

(deftest check-3-existence-of-states
    (:suite roadmap-checks
     :claim "Every orthomodular lattice of 2 to 12 elements has a state, and the pasting of the 21 blocks of the affine plane of order 3 has none: adding its 9 point blocks and subtracting its 12 line blocks leaves 0 at every atom, but 9 - 12 at the sums")
  (let ((without '())
        (models (remove-if-not #'model-orthomodular-p (small-ortholattices 12))))
    (expect-equal 10 (length models))
    (dolist (m models)
      (let ((s (find-state (orthomodular-lattice-of m))))
        ;; The state checked against the model, not the library's axioms.
        (unless (and s
                     (= 0 (probability s 0))
                     (= 1 (probability s 1))
                     (every (lambda (x) (<= 0 (probability s x))) (iota (model-n m)))
                     (loop for (x y) in (orthogonal-pairs m)
                           always (= (probability s (model-join m x y))
                                     (+ (probability s x) (probability s y)))))
          (push m without))))
    (expect-equal '() without))
  (multiple-value-bind (points lines) (affine-plane-blocks)
    (let ((l (pasted-lattice (append points lines) :check nil)))
      (expect-equal 128 (cardinality l))
      (expect (valid-p l :axioms '(:orthocomplement-involution :orthocomplement-order-reversing
                                   :orthocomplement-complement :orthomodular)))
      (expect-equal 21 (length (blocks l)))
      (multiple-value-bind (state certificate) (find-state l)
        (expect-equal nil state)
        (expect (subsetp (mapcar #'car certificate) (append points lines) :test #'equal)
                "the certificate is a combination of blocks")
        (expect (every (lambda (atom)
                         (zerop (loop for (block . weight) in certificate
                                      when (member atom block) sum weight)))
                       (iota 36))
                "in which every atom cancels")
        (expect (/= 0 (reduce #'+ certificate :key #'cdr)) "but the sums do not")
        (expect-equal '(9 12)
                      (sort (list (count 1 certificate :key #'cdr) (count -1 certificate :key #'cdr)) #'<))))))

(deftest check-6-decoherence-functionals-from-matrices
    (:suite roadmap-checks
     :claim "D(x, y) = tr(P_x rho P_y) satisfies every axiom and has the Born probabilities on its diagonal, for five states of a qubit on MO2 and MO3 and three states of C^3 on two bases, disjoint or sharing a vector; the density matrix comes back from D alone, uniquely, when no vector of one basis is orthogonal to one of the other")
  (flet ((check (lattice projectors density status)
           (let ((l (born-lattice lattice projectors density)))
             (expect-equal '() (wrong-pairs l projectors density))
             (expect (every (lambda (x)
                              (= (probability l x)
                                 (matrix-trace (times density (projector-of lattice projectors x)))))
                            (elements l)))
             (multiple-value-bind (matrix found) (representing-density-matrix l projectors)
               (expect-equal status found)
               (when (eq status :unique)
                 (expect (matrix= density matrix)))))))
    (dolist (r '((0 0 0) (0 0 1) (0 1 0) (3/5 0 4/5) (2/7 3/7 -6/7)))
      (check (horizontal-lattice 2) *z-and-x* (apply #'bloch-matrix r) :unique)
      (check (horizontal-lattice 3) (axis-projectors '(0 0 1) '(1 0 0) '(3/5 4/5 0))
             (apply #'bloch-matrix r) :unique))
    (dolist (density (list (projector-on '(1 1 1)) (projector-on '(1 #C(0 1) 2))
                           (matrix '((1/2 #C(0 1/8) 0) (#C(0 -1/8) 1/4 1/16) (0 1/16 1/4)))))
      (check (pasted-lattice '((e1 e2 e3) (f1 f2 f3))) (basis-projectors *two-bases*) density :unique)
      (check (pasted-lattice '((a b c) (c d e))) (basis-projectors *bases-that-share-a-vector*)
             density :found))))

(deftest check-7-two-states-that-only-d-tells-apart
    (:suite roadmap-checks
     :claim "The density matrices (1 + sigma_y)/2 and (1 - sigma_y)/2 give the same state on the measurements of sigma_z and sigma_x, 1/2 at each atom, but D(1, 2) = (1 - i)/4 and (1 + i)/4; so do all matrices with the same x and z")
  (let* ((mo2 (horizontal-lattice 2))
         (up (born-lattice mo2 *z-and-x* (bloch-matrix 0 1 0)))
         (down (born-lattice mo2 *z-and-x* (bloch-matrix 0 -1 0))))
    (expect-equal (two-block-state 1/2 1/2) (probabilities up))
    (expect-equal (probabilities up) (probabilities down))
    (expect-equal #C(1/4 -1/4) (decoherence up 1 2))
    (expect-equal #C(1/4 1/4) (decoherence down 1 2))
    (expect (matrix= (bloch-matrix 0 1 0) (representing-density-matrix up *z-and-x*)))
    (expect (matrix= (bloch-matrix 0 -1 0) (representing-density-matrix down *z-and-x*)))))

(deftest check-8-the-conditional-form
    (:suite roadmap-checks
     :claim "For 20 pure states of a qubit measured along 3 axes, Q(x | y) = D(x, y) / D(y, y) is the weak value <y|P_x|psi> / <y|psi>, sums to 1 over a context, is 1 for x >= y and 0 for x <= y', satisfies s(y) Q(x | y) = s(x) conj(Q(y | x)), and in one context is s(x ^ y) / s(y)")
  (let* ((axes '((0 0 1) (1 0 0) (3/5 4/5 0)))
         ;; A vector for each atom: up along z is |0>, along x is |0> + |1>,
         ;; along (3/5, 4/5, 0) is |0> + (3/5 + 4i/5)|1>.
         (vectors '((1 1 0) (-1 0 1) (2 1 1) (-2 1 -1) (3 1 #C(3/5 4/5)) (-3 1 #C(-3/5 -4/5))))
         (projectors (apply #'axis-projectors axes))
         (mo3 (horizontal-lattice 3))
         (compared 0)
         (outside 0)
         (wrong '()))
    (flet ((inner (v w) (loop for a in v for b in w sum (* (conjugate a) b))))
      (loop for (atom . vector) in vectors
            do (expect (matrix= (projector-on vector) (cdr (assoc atom projectors)))
                       "each vector spans its projector"))
      (dolist (psi (loop for a in '(1 2 3 #C(0 1) #C(2 -1))
                         nconc (loop for b in '(1 -2 #C(1 1) #C(0 3)) collect (list a b))))
        (let ((l (born-lattice mo3 projectors (projector-on psi))))
          (loop for (y . w) in vectors
                unless (zerop (probability l y))
                  do (loop for (x . v) in vectors
                           for q = (conditional-quasiprobability l x y)
                           ;; <w|v><v|psi> / <v|v><w|psi>
                           for weak = (/ (* (inner w v) (inner v psi))
                                         (* (inner v v) (inner w psi)))
                           do (incf compared)
                              (unless (and (realp q) (<= 0 q 1)) (incf outside))
                              (unless (and (= q weak)
                                           (= 1 (+ q (conditional-quasiprobability l (- x) y)))
                                           (= (* (probability l y) q)
                                              (if (zerop (probability l x))
                                                  0
                                                  (* (probability l x)
                                                     (conjugate (conditional-quasiprobability l y x)))))
                                           (or (/= (abs x) (abs y))
                                               (= q (/ (probability l (meet l x y)) (probability l y)))))
                                (push (list psi x y) wrong)))
                     (unless (and (= 1 (conditional-quasiprobability l :top y))
                                  (= 0 (conditional-quasiprobability l :bottom y)))
                       (push (list psi y) wrong)))
          (unless (loop for x in (elements l)
                        always (= (probability l x) (conditional-quasiprobability l x :top)))
            (push psi wrong)))))
    (expect-equal '() wrong)
    (expect (< 500 compared) "conditional values compared with weak values")
    (expect (plusp outside) "and some of them are not probabilities")))
