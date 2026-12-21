;;;; tests/ortholattice/checks.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/ortholattice-test)

;;; The brute-force checks of ROADMAP.md, milestone 1.4.0, that concern the
;;; lattices themselves.  Those about states are in tests/quantum-lattice/.

(deftest check-1-boolean-lattices-are-orthomodular
    (:suite roadmap-checks
     :claim "Every Boolean lattice up to 2^4 has exactly one orthocomplement, the set complement, is orthomodular with it, is its own only block, and all its elements commute")
  (loop for n from 1 to 4
        for lattice = (boolean-lattice n)
        for full = (1- (ash 1 n))
        for l = (make-orthomodular-lattice lattice (lambda (x) (logxor x full)))
        do (expect-equal (list (loop for x to full collect (cons x (logxor x full))))
                         (orthocomplementations lattice))
           (expect-equal (list (iota (1+ full))) (blocks l))
           (expect (every (lambda (x) (every (lambda (y) (commutes-p l x y)) (elements l))) (elements l)))))

(deftest check-4-narens-conditions-agree
    (:suite roadmap-checks
     :claim "On each of the 84 ortholattices of 2 to 12 elements, the five conditions of Narens' Thm. 2.25 and his Eq. 2.56 are all true or all false, and the library agrees with the models on the orthomodular law, orthogonality and commutation; 10 of them are orthomodular")
  (let ((models (small-ortholattices 12))
        (split '())
        (wrong '()))
    (expect-equal '(1 1 2 5 15 60)
                  (loop for size from 2 to 12 by 2
                        collect (count size models :key #'model-n))
                  :description "ortholattices of each even size")
    (expect-equal '(1 1 1 2 2 3)
                  (loop for size from 2 to 12 by 2
                        collect (count-if (lambda (m) (and (= size (model-n m)) (model-orthomodular-p m)))
                                          models))
                  :description "orthomodular lattices of each even size")
    (dolist (m models)
      (let ((conditions (narens-conditions m))
            (l (ortholattice-of m)))
        (unless (or (every #'identity conditions) (notany #'identity conditions))
          (push m split))
        (unless (and (eq (first conditions) (orthomodular-p l))
                     (every-pair-p m (lambda (x y)
                                       (and (eq (not (model-orthogonal-p m x y))
                                                (not (orthogonal-p l x y)))
                                            (eq (model-commutes-p m x y) (commutes-p l x y))))))
          (push m wrong))))
    (expect-equal '() split :description "ortholattices on which the conditions disagree")
    (expect-equal '() wrong :description "ortholattices on which the library disagrees with the model")))

(deftest check-5-de-morgan-maps-that-are-no-involutions
    (:suite roadmap-checks
     :claim "Over every lattice of up to 8 elements, 856 maps to complements satisfy both De Morgan laws and are no involutions, 4, 21, 112 and 719 on 2, 4, 7 and 17 lattices of 5 to 8 elements; the library refuses each, and the involutions among the De Morgan maps are exactly the orthocomplements it lists")
  (let ((maps (make-array 9 :initial-element 0))
        (lattices (make-array 9 :initial-element 0))
        (accepted '())
        (listed-wrongly '())
        (not-reversing '()))
    (loop for (m . lattice) in (lattices-up-to-8)
          for all = (complementations m)
          for others = (remove-if #'involution-p all)
          do (incf (svref maps (model-n m)) (length others))
             (when others (incf (svref lattices (model-n m))))
             (dolist (map others)
               (when (handler-case (make-ortholattice lattice (lambda (x) (svref map x)))
                       (axiom-violation () nil))
                 (push m accepted)))
             ;; The forward direction of Narens' Thm. 2.14 holds for the
             ;; involutions: De Morgan's laws reverse the order.
             (let ((involutions (remove-if-not #'involution-p all)))
               (unless (every (lambda (map) (order-reversing-p m map)) involutions)
                 (push m not-reversing))
               (unless (null (set-exclusive-or
                              (mapcar (lambda (map) (loop for x below (model-n m)
                                                          collect (cons x (svref map x))))
                                      involutions)
                              (orthocomplementations lattice)
                              :test #'equal))
                 (push m listed-wrongly))))
    (expect-equal '(4 21 112 719) (coerce (subseq maps 5) 'list))
    (expect-equal '(2 4 7 17) (coerce (subseq lattices 5) 'list))
    (expect-equal 0 (reduce #'+ maps :end 5) :description "none below 5 elements")
    (expect-equal '() accepted)
    (expect-equal '() not-reversing)
    (expect-equal '() listed-wrongly)))

(deftest blocks-are-the-maximal-boolean-subalgebras
    (:suite roadmap-checks
     :claim "On every orthomodular lattice of up to 12 elements, the blocks are exactly the maximal sets of elements that commute with one another")
  (let ((wrong '()))
    (dolist (m (remove-if-not #'model-orthomodular-p (small-ortholattices 12)))
      ;; A set of pairwise commuting elements is maximal when no element
      ;; outside it commutes with all of it.
      (let ((maximal '()))
        (labels ((extend (set x)
                   (if (= x (model-n m))
                       (when (loop for y below (model-n m)
                                   always (or (member y set)
                                              (notevery (lambda (z) (model-commutes-p m y z)) set)))
                         (push (reverse set) maximal))
                       (progn (when (every (lambda (z) (model-commutes-p m x z)) set)
                                (extend (cons x set) (1+ x)))
                              (extend set (1+ x))))))
          (extend '() 0))
        (when (set-exclusive-or maximal (blocks (orthomodular-lattice-of m)) :test #'equal)
          (push m wrong))))
    (expect-equal '() wrong)))
