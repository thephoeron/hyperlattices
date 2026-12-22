;;;; tests/orthomodular-hyperlattice/checks.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/orthomodular-hyperlattice-test)

;;; The brute-force checks of ROADMAP.md, milestone 1.5.0, that concern the
;;; hyperlattices themselves.  Those about states are in
;;; tests/quantum-hyperlattice/.

(deftest the-library-agrees-with-the-postulate
    (:suite roadmap-checks
     :claim "The library accepts a hyperjoin exactly when the postulate, checked without the library, does: on all 81 tables with two elements, on every hyperjoin the search finds on 2^2 and MO2, and with one element added to or taken from one join of some of those")
  (let ((wrong '())
        (accepted 0))
    (flet ((compare (m table)
             (let ((expected (and (postulate-p m table) t)))
               (when expected (incf accepted))
               (unless (eq expected (and (valid-p (hyperlattice-of m table)) t))
                 (push (list (model-n m) table) wrong)))))
      (let ((two (the-model 2)))
        (dotimes (code 81)
          (compare two (make-array '(2 2) :initial-contents
                                   (loop for row below 2
                                         collect (loop for column below 2
                                                       collect (1+ (mod (floor code (expt 3 (+ row row column)))
                                                                        3))))))))
      (expect-equal 3 accepted :description "0 v 1 = {1}, and 0 v 0 and 1 v 1 are {0} and {1}, {0} and {0, 1}, or {0, 1} and {1}")
      (dolist (m (list (the-model 4) (the-model 6)))
        (let ((group (if (= 4 (model-n m)) (identity-group m) (automorphisms m)))
              (count 0))
          (visit-hyperjoins m group
                            (lambda (joins)
                              (let ((table (table-of-joins m joins)))
                                (compare m table)
                                (when (zerop (mod count 24))
                                  (loop for (x y mask) in joins
                                        do (dotimes (z (model-n m))
                                             (let ((other (logxor mask (ash 1 z)))
                                                   (changed (table-of-joins m joins)))
                                               (setf (aref changed x y) other
                                                     (aref changed y x) other)
                                               (compare m changed)))))
                                (incf count)))
                            :strong t :whole t)
          (expect-equal (if (= 4 (model-n m)) 312 367) count
                        :description "strong hyperjoins found, on 2^2 all and on MO2 the symmetric ones"))))
    (expect (< (+ 3 312 367) accepted) "some of the changed tables satisfy the postulate too")
    (expect-equal '() wrong)))

(deftest check-2-upset-hyperlattices
    (:suite roadmap-checks
     :claim "The upset hyperlattice of each of the 10 orthomodular lattices of 2 to 12 elements is an orthomodular hyperlattice with the same order and orthocomplement, and that of each of the 74 other ortholattices is refused by the orthomodular law, though y is in x v (x' ^ y) whenever x <= y on all 84")
  (let ((good (orthomodular-models))
        (others (other-models)))
    (expect-equal '(10 74) (list (length good) (length others)))
    (dolist (m good)
      (let* ((l (orthomodular-lattice-of m))
             (h (upset-hyperlattice l)))
        (expect (typep h 'orthomodular-hyperlattice))
        (expect (equalp (hyperjoin-table m (upset-join m)) (table-of h)) "the joins of the model")
        (expect (postulate-p m (table-of h)) "which satisfy the postulate")
        (expect (equalp (hyperjoin-table m (lambda (x y) (list (model-join m x y))))
                        (table-of (meet-lattice h)))
                "and the lattice of the meet is the one it was made from")
        (expect (loop for x below (model-n m) always (= (model-perp x) (orthocomplement h x))))))
    (expect-equal '(:orthomodular)
                  (remove-duplicates
                   (mapcar (lambda (m)
                             (handler-case
                                 (progn (make-orthomodular-hyperlattice
                                         (upset-hyperlattice (ortholattice-of m)) #'model-perp)
                                        nil)
                               (axiom-violation (c) (axiom-violation-axiom c))))
                           others)))
    ;; The condition the roadmap had before: too weak to exclude anything.
    (expect (every (lambda (m)
                     (let ((join (upset-join m)))
                       (loop for x below (model-n m)
                             always (loop for y below (model-n m)
                                          always (or (not (model-leq m x y))
                                                     (member y (funcall join x (model-meet m (model-perp x) y))))))))
                   (append good others)))))

(deftest check-3-the-superposition-join
    (:suite roadmap-checks
     :claim "On the 10 orthomodular lattices of 2 to 12 elements the superposition join satisfies the postulate exactly on the 8 modular ones, and the library refuses the other 2; for orthogonal x and y, each element of x v y but x u y commutes with neither; and among the modular ones, exactly the 3 Boolean ones have only single elements for joins of orthogonal pairs")
  (let ((modular 0)
        (boolean 0)
        (commuting '())
        (wrong '()))
    (dolist (m (orthomodular-models))
      (let* ((join (superposition-join m))
             (table (hyperjoin-table m join))
             (l (orthomodular-lattice-of m))
             (sets 0))
        (loop for x below (model-n m)
              do (loop for y below (model-n m)
                       when (model-orthogonal-p m x y)
                         do (when (rest (funcall join x y)) (incf sets))
                            (dolist (z (remove (model-join m x y) (funcall join x y)))
                              (when (or (model-commutes-p m z x) (model-commutes-p m z y))
                                (push (list x y z) commuting)))))
        (cond ((model-modular-p m)
               (incf modular)
               (when (model-boolean-p m) (incf boolean))
               (unless (and (postulate-p m table)
                            (eq (zerop sets) (model-boolean-p m))
                            (equalp table (table-of (superposition-hyperlattice l))))
                 (push m wrong)))
              (t
               (unless (and (not (postulate-p m table))
                            (refused-with-p "is not modular" (lambda () (superposition-hyperlattice l)))
                            (equal '(:join-associative)
                                   (mapcar #'first (axiom-violations (hyperlattice-of m table)))))
                 (push m wrong))))))
    (expect-equal '(8 3) (list modular boolean))
    (expect-equal '() commuting)
    (expect-equal '() wrong)))

(deftest check-6-how-many-hyperjoins
    (:suite roadmap-checks
     :claim "Strong hyperjoins with x u y in x v y for orthogonal x and y join the orthogonal pairs in 46 ways on 2^2 and, preserved by every automorphism, in 19 ways on MO2 and on MO3; the upset hyperlattice, the superposition join and the lattice itself are among the 19")
  (flet ((ways (m group)
           (let ((ways '()))
             (visit-hyperjoins m group (lambda (joins) (push joins ways)) :strong t)
             ways))
         (orthogonal-joins (m join)
           (loop for x below (model-n m)
                 nconc (loop for y from x below (model-n m)
                             when (model-orthogonal-p m x y)
                               collect (list x y (mask (funcall join x y)))))))
    (let ((square (the-model 4))
          (mo2 (the-model 6))
          (mo3 (the-model 8 :automorphisms 48)))
      (expect-equal 46 (length (ways square (identity-group square))))
      (dolist (m (list mo2 mo3))
        (let ((ways (ways m (automorphisms m))))
          (expect-equal 19 (length ways))
          (dolist (join (list (upset-join m) (superposition-join m)
                              (lambda (x y) (list (model-join m x y)))))
            (expect (member (orthogonal-joins m join) ways :test #'equal))))))))

(deftest the-hyperstructure-of-compatible-elements
    (:suite roadmap-checks
     :claim "The operation of Cangiotti and Linzi (2026), x o y = { z <= x u y : z commutes with x and y }, makes a hyperlattice on exactly the 3 Boolean ones of the 10 orthomodular lattices of 2 to 12 elements, fails only associativity on the others, and is strong on none; for orthogonal x and y it shares only x u y with the superposition join")
  (let ((hyperlattices 0)
        (wrong '()))
    (dolist (m (orthomodular-models))
      (flet ((compatible (x y)
               (remove-if-not (lambda (z)
                                (and (model-leq m z (model-join m x y))
                                     (model-commutes-p m z x)
                                     (model-commutes-p m z y)))
                              (iota (model-n m)))))
        (let* ((h (make-hyperlattice (iota (model-n m)) #'compatible
                                     (lambda (x y) (model-meet m x y))
                                     :test 'eql :check nil :strong nil))
               (failures (mapcar #'first (axiom-violations h)))
               (superposition (superposition-join m)))
          (when (null failures) (incf hyperlattices))
          (unless (and (equal failures (if (model-boolean-p m) '() '(:join-associative)))
                       (not (strong-p h))
                       (loop for x below (model-n m)
                             always (loop for y below (model-n m)
                                          always (or (not (model-orthogonal-p m x y))
                                                     (equal (list (model-join m x y))
                                                            (intersection (compatible x y)
                                                                          (funcall superposition x y)))))))
            (push m wrong)))))
    (expect-equal 3 hyperlattices)
    (expect-equal '() wrong)))
