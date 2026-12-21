;;;; tests/ortholattice/known-answers.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/ortholattice-test)

;;; Fixed examples, each worked by hand in its comment.

(defun hexagon ()
  "O6, the six-element hexagon (Narens, Def. 2.27): 0 < a < b < 1 and
0 < b' < a' < 1, with nothing else comparable."
  (lattice-from-order '(0 a b b* a* 1)
                      (lambda (x y)
                        (or (eql x y) (eql x 0) (eql y 1)
                            (and (eq x 'a) (eq y 'b))
                            (and (eq x 'b*) (eq y 'a*))))
                      :test 'eql))

(defparameter *hexagon-orthocomplement* '((0 . 1) (a . a*) (b . b*) (b* . b) (a* . a) (1 . 0))
  "The orthocomplement of O6.")

(deftest mo2 (:suite known-answers :claim "MO2 has two blocks of four elements; its atoms 1 and 2 meet in the zero and join to the unit, but are not orthogonal and do not commute, while 1 and -1 do")
  (let ((mo2 (horizontal-lattice 2)))
    (expect (typep mo2 'orthomodular-lattice))
    (expect-equal '(:bottom 1 -1 2 -2 :top) (elements mo2))
    (expect-equal '((:bottom 1 -1 :top) (:bottom 2 -2 :top)) (blocks mo2))
    (expect-equal -1 (orthocomplement mo2 1))
    (expect-equal :bottom (orthocomplement mo2 :top))
    (expect-equal :bottom (meet mo2 1 2))
    (expect-equal :top (join mo2 1 2))
    (expect (not (orthogonal-p mo2 1 2)))
    (expect (orthogonal-p mo2 1 -1))
    (expect (orthogonal-p mo2 :bottom :bottom))
    (expect (not (commutes-p mo2 1 2)))
    (expect (commutes-p mo2 1 -1))
    (expect (not (distributive-p mo2)))
    (expect (modular-p mo2))
    (expect-values '(t nil) (orthomodular-p mo2))
    ;; The four atoms can be paired in three ways.
    (expect-equal 3 (length (orthocomplementations mo2)))
    (expect (boolean-p (horizontal-lattice 1)) "one block is Boolean")))

(deftest the-hexagon (:suite known-answers :claim "O6 has one orthocomplement and is an ortholattice, but not orthomodular: a < b, and a v (a' ^ b) = a v 0 = a")
  (let ((o6 (make-ortholattice (hexagon) *hexagon-orthocomplement*)))
    (expect (typep o6 'ortholattice))
    (expect (not (typep o6 'orthomodular-lattice)))
    (expect-equal (list *hexagon-orthocomplement*) (orthocomplementations (hexagon)))
    (expect-values '(nil (a b)) (orthomodular-p o6))
    (expect (commutes-p o6 'a 'b) "a = (a ^ b) v (a ^ b')")
    (expect (not (commutes-p o6 'b 'a)) "(b ^ a) v (b ^ a') = a: commutation is not symmetric")
    (handler-case (progn (make-orthomodular-lattice (hexagon) *hexagon-orthocomplement*)
                         (expect nil "O6 is refused as an orthomodular lattice"))
      (axiom-violation (c)
        (expect-equal :orthomodular (axiom-violation-axiom c))
        (expect-equal '(a b) (axiom-violation-witnesses c))))))

(deftest axioms-of-an-orthocomplement (:suite known-answers :claim "Each axiom of an orthocomplement is named when it alone fails first: the 3-cycle on the atoms of M3 is no involution, exchanging a and b* in O6 does not reverse the order, and the identity on the atoms of MO2 is no complement")
  (flet ((violation (lattice map)
           (handler-case (progn (make-ortholattice lattice map) nil)
             (axiom-violation (c) (axiom-violation-axiom c)))))
    ;; M3 with a -> b -> c -> a satisfies both De Morgan laws (ROADMAP.md).
    (expect-equal :orthocomplement-involution
                  (violation (diamond-lattice)
                             '((:bottom . :top) (:a . :b) (:b . :c) (:c . :a) (:top . :bottom))))
    ;; In O6, a and b* are complements, as are b and a*, but a < b while
    ;; a* < b* fails.
    (expect-equal :orthocomplement-order-reversing
                  (violation (hexagon) '((0 . 1) (a . b*) (b* . a) (b . a*) (a* . b) (1 . 0))))
    (expect-equal :orthocomplement-complement
                  (violation (horizontal-lattice 2)
                             (lambda (x) (case x (:bottom :top) (:top :bottom) (t x)))))))

(deftest two-blocks-that-share-an-atom (:suite known-answers :claim "Pasting the blocks {a, b, c} and {c, d, e} gives the 12 elements 0, 1, five atoms and five coatoms, isomorphic to 2 x MO2; a and d are not orthogonal, and c commutes with everything")
  (let ((l (pasted-lattice '((a b c) (c d e)))))
    (expect-equal 12 (cardinality l))
    (expect-equal '(:not c) (orthocomplement l 'c))
    (expect-equal '(:not c) (join l 'a 'b))
    (expect-equal '(:not c) (join l 'd 'e))
    (expect-equal '(:not c) (join l 'a 'd))
    (expect (not (orthogonal-p l 'a 'd)))
    (expect (every (lambda (x) (and (commutes-p l 'c x) (commutes-p l x 'c))) (elements l)))
    (expect-equal '(8 8) (mapcar #'length (blocks l)))
    (expect-equal '(:bottom a b c :top)
                  (remove-if #'consp (first (blocks l)))
                  :description "the first block's atoms")
    (expect (isomorphic-p l (direct-product (boolean-lattice 1) (horizontal-lattice 2))))))

(deftest pasting-a-block-of-four (:suite known-answers :claim "Pasting {a, b, c, d} and {d, e, f} gives 16 + 8 - 4 = 20 elements, among them the joins of two atoms of the first block, whose orthocomplements are the joins of the other two")
  (let ((l (pasted-lattice '((a b c d) (d e f)))))
    (expect-equal 20 (cardinality l))
    (expect-equal '(:join a c) (join l 'a 'c))
    (expect-equal '(:join b d) (orthocomplement l '(:join a c)))
    (expect-equal '(:not b) (join l '(:join a c) 'd))
    (expect-equal '(16 8) (mapcar #'length (blocks l)))))

(deftest products-of-ortholattices (:suite known-answers :claim "A product is orthomodular when both factors are, an ortholattice when one is O6, and a plain lattice when a factor has no orthocomplement; the orthocomplement is taken in each factor")
  (let* ((mo2 (horizontal-lattice 2))
         (o6 (make-ortholattice (hexagon) *hexagon-orthocomplement*))
         (p (direct-product mo2 mo2)))
    (expect-equal 'orthomodular-lattice (class-name (class-of p)))
    (expect-equal '(-1 . :top) (orthocomplement p '(1 . :bottom)))
    (expect (valid-p p))
    (expect-equal 'ortholattice (class-name (class-of (direct-product mo2 o6))))
    (expect-equal 'lattice (class-name (class-of (direct-product mo2 (chain-lattice 2)))))))
