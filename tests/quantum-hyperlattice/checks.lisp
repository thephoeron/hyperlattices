;;;; tests/quantum-hyperlattice/checks.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/quantum-hyperlattice-test)

;;; The checks of ROADMAP.md, milestone 1.5.0, that concern states.  Those
;;; about the hyperlattices alone are in tests/orthomodular-hyperlattice/.

(deftest check-1-quantum-lattices
    (:suite roadmap-checks
     :claim "On each of the 10 orthomodular lattices of 2 to 12 elements a state makes a quantum lattice that is a quantum hyperlattice, satisfies its axioms, and is its own lattice of the meet")
  (let ((count 0))
    (dolist (m (orthomodular-models))
      (let ((s (find-state (orthomodular-lattice-of m))))
        (incf count)
        (expect (typep s 'quantum-hyperlattice))
        (expect (valid-p s :axioms (structure-axioms (upset-hyperlattice s)))
                "the axioms of its upset hyperlattice hold in it too")
        (expect (eq s (meet-lattice s)))))
    (expect-equal 10 count)))

(deftest check-2-the-states-of-a-hyperlattice
    (:suite roadmap-checks
     :claim "A map is a state on the upset hyperlattice or on the superposition join exactly when it adds over the orthogonal pairs of the model: on every orthomodular lattice of 2 to 8 elements, for the state the library finds and every map that differs from it by 1/4 at one element, and on MO2 for all 625 maps in quarters on the atoms")
  (let ((wrong '()))
    (flet ((state-in-model-p (m values)
             (and (= 0 (svref values 0))
                  (= 1 (svref values 1))
                  (notany #'minusp values)
                  (loop for (x y) in (orthogonal-pairs m)
                        always (= (svref values (model-join m x y))
                                  (+ (svref values x) (svref values y))))))
           (hyperlattices-on (m)
             (let ((l (orthomodular-lattice-of m)))
               (list (upset-hyperlattice l) (superposition-hyperlattice l)))))
      (flet ((compare (m hyperlattices values)
               (dolist (h hyperlattices)
                 (unless (eq (state-in-model-p m values)
                             (nth-value 0 (state-p h (lambda (x) (svref values x)))))
                   (push (list (model-n m) values) wrong)))))
        (dolist (m (orthomodular-models 8))
          (let* ((hyperlattices (hyperlattices-on m))
                 (s (find-state (orthomodular-lattice-of m)))
                 (values (map 'simple-vector (lambda (x) (probability s x)) (iota (model-n m)))))
            (compare m hyperlattices values)
            (dotimes (x (model-n m))
              (dolist (change '(1/4 -1/4))
                (let ((changed (copy-seq values)))
                  (incf (svref changed x) change)
                  (compare m hyperlattices changed))))
            (when (= 6 (model-n m))
              (dotimes (code 625)
                (compare m hyperlattices
                         (concatenate 'simple-vector '(0 1)
                                      (loop for k below 4
                                            collect (/ (mod (floor code (expt 5 k)) 5) 4))))))))))
    (expect-equal '() wrong)))

(deftest check-4-the-probability-of-a-superposition
    (:suite roadmap-checks
     :claim "On the superposition join, D(z, z) = D(z, x) + D(z, y) for orthogonal x and y and every z in x v y: for 123 states of a qubit on MO2 and for five density matrices of C^3 on two bases that share a vector; on the upset join it fails")
  (let ((failures '()))
    (flet ((check (lattice)
             (multiple-value-bind (wrong count)
                 (orthogonal-join-excess (superposition-hyperlattice lattice))
               (when wrong (push wrong failures))
               count)))
      (let ((grid (qubit-grid 3)))
        (expect-equal 123 (length grid))
        (dolist (r grid)
          (check (born-lattice (horizontal-lattice 2) *z-and-x* (apply #'bloch-matrix r)))))
      (let* ((atoms (mapcar #'first *bases-that-share-a-vector*))
             (l (pasted-lattice (list (subseq atoms 0 3) (subseq atoms 2))))
             (projectors (basis-projectors *bases-that-share-a-vector*)))
        (dolist (vector '((1 1 1) (1 #C(0 1) 2) (2 #C(1 -1) 0) (0 0 1) (#C(1 2) 3 #C(0 -1))))
          (check (born-lattice l projectors (projector-on vector)))))
      (expect-equal '() failures))
    (expect (orthogonal-join-excess
             (upset-hyperlattice (born-lattice (horizontal-lattice 2) *z-and-x* (bloch-matrix 0 0 0))))
            "1 is in 0 v 1 of the upset join, but D(1, 1) is not D(1, 0) + D(1, 1)")))

(deftest check-5-the-direct-product-is-no-composite
    (:suite roadmap-checks
     :claim "For each weight in quarters, the product of two quantum hyperlattices is one, its state on (x . 0) is the weight times the first state, and (1 . 0) and (0 . 1), which are orthogonal, have total probability 1; so has every state of the product")
  (let* ((mo2 (horizontal-lattice 2))
         (first (superposition-hyperlattice (make-quantum-lattice mo2 (two-block-state 1/3 1/2))))
         (second (upset-hyperlattice (make-quantum-lattice (horizontal-lattice 1)
                                                           '((:bottom . 0) (1 . 1/5) (-1 . 4/5) (:top . 1)))))
         (left '(:top . :bottom))
         (right '(:bottom . :top)))
    (dolist (weight '(0 1/4 1/2 3/4 1))
      (let ((p (direct-product first second :weight weight)))
        (expect-equal 'quantum-hyperlattice (class-name-of p))
        (expect (valid-p p))
        (expect (loop for x in (elements first)
                      always (= (* weight (probability first x)) (probability p (cons x :bottom)))))
        (expect (orthogonal-p p left right))
        (expect-equal 1 (+ (probability p left) (probability p right)))))
    ;; Additivity alone forces it: 1 is their join in the lattice of the meet.
    (expect-equal '(:top . :top) (join (meet-lattice (direct-product first second)) left right))))

(deftest what-additivity-cannot-tell-apart
    (:suite roadmap-checks
     :claim "On each of the 74 ortholattices of 2 to 12 elements that are not orthomodular, every map that adds over orthogonal pairs has one value on x and y whenever x < y and x' ^ y = 0, and there are such x and y; on the 10 orthomodular ones there are none")
  (let ((lattices 0)
        (pairs 0)
        (wrong '()))
    (dolist (m (small-ortholattices 12))
      (let* ((n (model-n m))
             (merged (loop for x below n
                           nconc (loop for y below n
                                       when (and (/= x y) (model-leq m x y)
                                                 (= 0 (model-meet m (model-perp x) y)))
                                         collect (list x y)))))
        (if (model-orthomodular-p m)
            (when merged (push m wrong))
            ;; A row for each orthogonal pair: f(x u y) - f(x) - f(y) = 0.
            (let ((maps (null-space
                         (loop for x below n
                               nconc (loop for y from x below n
                                           when (model-orthogonal-p m x y)
                                             collect (let ((row (make-list n :initial-element 0)))
                                                       (incf (nth (model-join m x y) row))
                                                       (decf (nth x row))
                                                       (decf (nth y row))
                                                       row)))
                         n)))
              (incf lattices)
              (incf pairs (length merged))
              (unless (and merged
                           (loop for (x y) in merged
                                 always (loop for map in maps
                                              always (= (elt map x) (elt map y)))))
                (push m wrong))))))
    (expect-equal '(74 570) (list lattices pairs))
    (expect-equal '() wrong)))

(deftest the-readings-of-1-2-0-do-not-suit-states
    (:suite roadmap-checks
     :claim "Read at the least value on a join, the map that is 0 on both atoms of 2^2 passes on a strong hyperjoin with a v a' = {0, 1}, and it is no state; asked of every element, or as a bound, additivity fails for all 121 states of MO2 with probabilities in tenths on its superposition join")
  (let ((h (make-orthomodular-hyperlattice
            (make-hyperlattice '(0 1 2 3)
                               (lambda (x y)
                                 (cond ((= x 0) (list y))
                                       ((= y 0) (list x))
                                       ((= x y 3) '(0 1 2 3))
                                       ((= x 3) (remove y '(0 1 2 3)))
                                       ((= y 3) (remove x '(0 1 2 3)))
                                       ((= x y) (list 0 3 x))
                                       (t '(0 3))))
                               #'logand :test 'eql)
            (lambda (x) (logxor x 3))))
        (s (lambda (x) (if (= x 3) 1 0))))
    (expect (loop for x in (elements h)
                  always (loop for y in (elements h)
                               always (or (not (orthogonal-p h x y))
                                          (= (+ (funcall s x) (funcall s y))
                                             (reduce #'min (mapcar s (join-set h x y)))))))
            "additive at the least value")
    (expect-equal '(:state-additive 1 2) (nth-value 1 (state-p h s))))
  (let ((h (superposition-hyperlattice (horizontal-lattice 2)))
        (passing 0))
    (dotimes (i 11)
      (dotimes (j 11)
        (let ((s (make-quantum-hyperlattice h (two-block-state (/ i 10) (/ j 10)))))
          ;; 2 and -2 are in 1 v -1, and 1 = s(1) + s(-1) <= s(2), s(-2)
          ;; can't hold, since s(2) + s(-2) = 1.
          (when (every (lambda (z) (<= 1 (probability s z))) (join-set s 1 -1))
            (incf passing)))))
    (expect-equal 0 passing)))
