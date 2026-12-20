;;;; tests/probabilistic-lattice/checks.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/probabilistic-lattice-test)

;;; The six brute-force checks of ROADMAP.md for milestone 1.1.0, plus the
;;; checks of the enumeration they rest on.  Each test runs once over every
;;; structure of the stated sizes, collects the structures where a claim
;;; fails, and expects that collection to be empty, so a failure names its
;;; counterexamples.

(defun failures (list predicate)
  "The elements of LIST for which PREDICATE is false."
  (remove-if predicate list))

(defun eq3 (a b c)
  "True when A, B and C are the same object."
  (and (eq a b) (eq b c)))

(defun describe-model (m)
  "A readable form of a failing model: its size and its up-set masks."
  (list :n (model-n m) :up (coerce (model-up m) 'list)))

(deftest enumeration (:suite roadmap-checks
                      :claim "The enumeration finds every lattice up to 8 elements exactly once up to isomorphism")
  ;; Unlabeled lattices with 1 to 8 elements: 1, 1, 1, 2, 5, 15, 53, 222
  ;; (OEIS A006966).  Unlabeled modular lattices: 1, 1, 1, 2, 4, 8, 16, 34
  ;; (OEIS A006981, and Table 1 of J. Kohonen, "Generating modular lattices
  ;; of up to 30 elements", arXiv:1708.03750v3, DOI 10.1007/s11083-018-9475-2).
  ;; Both OEIS entries were checked on 2026-12-20.
  (let ((lattices (lattices-up-to-8)))
    (expect-equal '(1 1 1 2 5 15 53 222)
                  (loop for n from 1 to 8
                        collect (count n lattices :key (lambda (e) (model-n (car e))))))
    (expect-equal '(1 1 1 2 4 8 16 34)
                  (loop for n from 1 to 8
                        collect (count-if (lambda (e) (and (= n (model-n (car e)))
                                                           (model-modular-p (car e))))
                                          lattices)))
    (expect (every (lambda (e) (valid-p (cdr e))) lattices)
            "each model's library lattice is valid")))

(deftest check-1-boolean-valuations
    (:suite roadmap-checks
     :claim "On every Boolean lattice up to 16 elements the probability valuations are exactly the measures given by weights on the atoms")
  (loop for k from 0 to 4
        do (let* ((m (make-model (ash 1 k) (lambda (i j) (= i (logand i j)))))
                  (lattice (boolean-lattice k))
                  (space (valuation-space m))
                  (atoms (loop for a below k collect (ash 1 a))))
             (expect (boolean-p lattice) (format nil "2^~D is Boolean" k))
             ;; The valuations with P(0) = 0 form a space of dimension k ...
             (expect-equal k (length space) :description (format nil "dimension on 2^~D" k))
             ;; ... and the k point measures at the atoms are valuations,
             ;; independent because each is 1 at its own atom and 0 at the
             ;; others, so they span it.
             (dolist (a atoms)
               (let ((p (coerce (loop for x below (ash 1 k) collect (if (logtest a x) 1 0)) 'simple-vector)))
                 (expect (model-probability-p m p)
                         (format nil "the point measure at atom ~D of 2^~D" a k))
                 (expect (probability-valuation-p lattice (lambda (x) (svref p x)))))))))

(deftest check-1-boolean-weights
    (:suite roadmap-checks :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "On a Boolean lattice, weights on the atoms give a probability valuation, strict exactly when every weight is positive")
  (with-factors ((k (integers 1 4))
                 (seed (integers 0 1000000)))
    (let* ((prng (make-prng seed))
           (weights (loop repeat k collect (prng-below prng 4)))
           (total (reduce #'+ weights)))
      (when (zerop total) (setf (first weights) 1 total 1))
      (let* ((lattice (boolean-lattice k))
             (probability (lambda (x) (/ (loop for w in weights for a from 0
                                                when (logbitp a x) sum w)
                                         total))))
        (expect (probability-valuation-p lattice probability))
        (expect-equal (notany #'zerop weights)
                      (handler-case (and (make-probabilistic-lattice lattice probability) t)
                        (axiom-violation () nil)))))))

(deftest check-2-modular-iff-l-probabilistic
    (:suite roadmap-checks
     :claim "Narens' Thm. 4.11 and its finite converse: a lattice of 2 to 8 elements carries a strictly monotone probability valuation exactly when it is modular")
  (let ((lattices (remove 1 (lattices-up-to-8) :key (lambda (e) (model-n (car e))))))
    ;; The library agrees with the model on modularity.
    (expect-equal '()
                  (mapcar (lambda (e) (describe-model (car e)))
                          (failures lattices
                                    (lambda (e)
                                      (eq (model-modular-p (car e)) (and (modular-p (cdr e)) t)))))
                  :description "MODULAR-P agrees with the reference model")
    ;; Modular: the height probability is an L-probability by the model's
    ;; independent check, and no comparable pair is forced to be equal.
    (let ((modular (remove-if-not (lambda (e) (model-modular-p (car e))) lattices)))
      (expect-equal '()
                    (mapcar (lambda (e) (describe-model (car e)))
                            (failures modular
                                      (lambda (e)
                                        (let ((p (map 'simple-vector #'cdr
                                                      (probabilities (height-probability (cdr e))))))
                                          (and (model-probability-p (car e) p :strict t)
                                               (null (forced-pair (car e) (valuation-space (car e))))
                                               (l-probabilistic-p (cdr e)))))))
                    :description "a strictly monotone valuation exists on every modular lattice"))
    ;; Not modular: exact linear algebra finds a pair x < y on which every
    ;; valuation agrees, so no strictly monotone valuation exists at all.
    (let ((other (remove-if (lambda (e) (model-modular-p (car e))) lattices)))
      (expect (plusp (length other)) "non-modular lattices occur")
      (expect-equal '()
                    (mapcar (lambda (e) (describe-model (car e)))
                            (failures other
                                      (lambda (e)
                                        (and (forced-pair (car e) (valuation-space (car e)))
                                             (not (l-probabilistic-p (cdr e)))))))
                    :description "no strictly monotone valuation exists on a non-modular lattice")))
  (expect (not (l-probabilistic-p (chain-lattice 1)))
          "the one-element lattice is modular but has no L-probability"))

(defun random-distributive-probability (m prng)
  "A probability valuation of the distributive model M from random weights
0 to 3 on its join-irreducible elements, as a simple vector, or NIL when
M has none."
  (let* ((irreducibles (join-irreducibles m))
         (weights (mapcar (lambda (j) (cons j (prng-below prng 4))) irreducibles))
         (total (reduce #'+ weights :key #'cdr)))
    (when irreducibles
      (when (zerop total)
        (setf (cdr (first weights)) 1 total 1))
      (coerce (loop for x below (model-n m)
                    collect (/ (loop for (j . w) in weights when (model-leq m j x) sum w) total))
              'simple-vector))))

(deftest check-3-heyting
    (:suite roadmap-checks
     :claim "On every Heyting lattice up to 8 elements, P(x) + P(x*) <= 1 for probability valuations P; and a finite lattice is Heyting exactly when it is distributive")
  (let ((lattices (lattices-up-to-8))
        (prng (make-prng 20261220)))
    (expect-equal '()
                  (mapcar (lambda (e) (describe-model (car e)))
                          (failures lattices
                                    (lambda (e)
                                      (eq (model-distributive-p (car e)) (and (heyting-p (cdr e)) t)))))
                  :description "HEYTING-P agrees with distributivity")
    (let ((heyting (remove-if-not (lambda (e) (model-distributive-p (car e))) lattices))
          (bad '()))
      (dolist (e heyting)
        (dotimes (draw 5)
          (let ((p (random-distributive-probability (car e) prng)))
            (when p
              (unless (and (model-probability-p (car e) p)
                           (probability-valuation-p (cdr e) (lambda (x) (svref p x)))
                           (loop for x below (model-n (car e))
                                 always (<= (+ (svref p x) (svref p (pseudocomplement (cdr e) x))) 1)))
                (push (list (describe-model (car e)) p) bad))))))
      (expect-equal '() bad :description "P(x) + P(x*) <= 1"))))

(deftest check-4-unique-complements
    (:suite roadmap-checks
     :claim "Narens' Thm. 4.10: a complemented modular lattice up to 8 elements is uniquely complemented exactly when it is Boolean")
  (let* ((lattices (lattices-up-to-8))
         (candidates (remove-if-not (lambda (e) (and (model-modular-p (car e))
                                                     (model-complemented-p (car e))))
                                    lattices)))
    (expect (find-if-not (lambda (e) (model-boolean-p (car e))) candidates)
            "a complemented modular lattice that is not Boolean occurs (M3)")
    (expect-equal '()
                  (mapcar (lambda (e) (describe-model (car e)))
                          (failures lattices
                                    (lambda (e)
                                      (eq (model-boolean-p (car e)) (boolean-p (cdr e))))))
                  :description "BOOLEAN-P agrees with the reference model")
    (expect-equal '()
                  (mapcar (lambda (e) (describe-model (car e)))
                          (failures lattices
                                    (lambda (e)
                                      (eq (loop for x below (model-n (car e))
                                                always (= 1 (length (model-complements (car e) x))))
                                          (and (uniquely-complemented-p (cdr e)) t)))))
                  :description "UNIQUELY-COMPLEMENTED-P agrees with the reference model")
    (expect-equal '()
                  (mapcar (lambda (e) (describe-model (car e)))
                          (failures candidates
                                    (lambda (e)
                                      (eq (model-boolean-p (car e))
                                          (and (uniquely-complemented-p (cdr e)) t)))))
                  :description "uniquely complemented iff Boolean")))

;;; Checks 5 and 6 run over the distributive lattices of down-sets.

(defvar *distributive* nil)

(defun distributive-up-to-6 ()
  "(DOWN-SETS . LATTICE) for every distributive lattice with at most 6
join-irreducibles, with repeats, computed once and cached."
  (or *distributive*
      (setf *distributive*
            (mapcar (lambda (downs) (cons downs (downset-lattice downs)))
                    (distributive-lattices 6)))))

(defun thm-3-13-holds-p (lattice)
  "The eight properties of Narens' Thm. 3.13 for every x and y of LATTICE."
  (let* ((xs (elements lattice))
         (zero (bottom lattice))
         (unit (top lattice))
         ;; The library's pseudocomplement of each element, looked up once.
         (table (let ((h (make-hash-table)))
                  (dolist (x xs h) (setf (gethash x h) (pseudocomplement lattice x))))))
    (flet ((pc (x) (values (gethash x table)))
           (below (x y) (leq lattice x y)))
      (and (eql (pc zero) unit)
           (eql (pc unit) zero)
           (every (lambda (x)
                    (and (eql zero (meet lattice x (pc x)))
                         (below x (pc (pc x)))
                         (eql (pc x) (pc (pc (pc x))))
                         (every (lambda (y)
                                  (and (or (not (eql zero (meet lattice x y))) (below y (pc x)))
                                       (or (not (below y x)) (below (pc x) (pc y)))
                                       (eql (pc (join lattice x y)) (meet lattice (pc x) (pc y)))
                                       (below (join lattice (pc x) (pc y)) (pc (meet lattice x y)))))
                                xs)))
                  xs)))))

(deftest check-5-pseudocomplements
    (:suite roadmap-checks
     :claim "Narens' Thms. 3.13 and 3.16 on every distributive lattice with at most 6 join-irreducibles")
  (let ((lattices (distributive-up-to-6)))
    (expect-equal '()
                  (mapcar #'car
                          (failures lattices
                                    (lambda (e)
                                      (destructuring-bind (downs . lattice) e
                                        (every (lambda (x) (eql (pseudocomplement lattice x)
                                                                (mask-pseudocomplement downs x)))
                                               downs)))))
                  :description "PSEUDOCOMPLEMENT agrees with the union of the disjoint down-sets")
    (expect-equal '() (mapcar #'car (failures lattices (lambda (e) (thm-3-13-holds-p (cdr e)))))
                  :description "Thm. 3.13")
    (expect-equal '()
                  (mapcar #'car
                          (failures lattices
                                    (lambda (e)
                                      (let* ((lattice (cdr e))
                                             (refutation (refutation-lattice lattice)))
                                        (and (boolean-p refutation)
                                             (every (lambda (x)
                                                      (equal (complements refutation x)
                                                             (list (pseudocomplement lattice x))))
                                                    (elements refutation)))))))
                  :description "Thm. 3.16: the refutation lattice is Boolean with x* as complement")))

(deftest check-6-stone
    (:suite roadmap-checks
     :claim "Narens' Def. 3.10: on every distributive lattice with at most 6 join-irreducibles, the regular elements are closed under join exactly when x* v x** = 1 for all x, and exactly when (x ^ y)* = x* v y* for all x, y")
  (let ((lattices (distributive-up-to-6))
        (stone 0))
    (expect-equal '()
                  (mapcar #'car
                          (failures lattices
                                    (lambda (e)
                                      (destructuring-bind (downs . lattice) e
                                        (let* ((unit (reduce #'logior downs))
                                               (pc (lambda (x) (mask-pseudocomplement downs x)))
                                               (identity (every (lambda (x)
                                                                  (= unit (logior (funcall pc x)
                                                                                  (funcall pc (funcall pc x)))))
                                                                downs))
                                               (de-morgan (every (lambda (x)
                                                                   (every (lambda (y)
                                                                            (= (funcall pc (logand x y))
                                                                               (logior (funcall pc x)
                                                                                       (funcall pc y))))
                                                                          downs))
                                                                 downs))
                                               (library (and (stone-p lattice) t)))
                                          (when library (incf stone))
                                          (eq3 library identity de-morgan))))))
                  :description "STONE-P, the Stone identity and the second De Morgan law agree")
    (expect (< 0 stone (length lattices)) "both Stone and non-Stone lattices occur")))
