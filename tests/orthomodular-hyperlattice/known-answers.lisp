;;;; tests/orthomodular-hyperlattice/known-answers.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/orthomodular-hyperlattice-test)

;;; Fixed examples, each worked by hand in its comment.

(defun class-of-product (first second)
  "The name of the class of the direct product of FIRST and SECOND."
  (class-name (class-of (direct-product first second))))

(deftest the-superposition-join-of-mo2 (:suite known-answers :claim "On MO2, 1 v -1 holds the unit and both outcomes of the other measurement, 1 v 2 the unit and the two other atoms, 1 v 1 the zero and 1, and 1 v 0 only 1")
  (let ((h (superposition-hyperlattice (horizontal-lattice 2))))
    (expect-equal 'orthomodular-hyperlattice (class-name (class-of h)))
    ;; 1 u z = -1 u z = 1 holds for z = 2, -2 and the unit.
    (expect-equal '(2 -2 :top) (join-set h 1 -1))
    ;; 1 u z = 2 u z = 1 fails at z = 1, since 1 u 1 = 1, and at z = 2.
    (expect-equal '(-1 -2 :top) (join-set h 1 2))
    (expect-equal '(:bottom 1) (join-set h 1 1))
    (expect-equal '(1) (join-set h 1 :bottom))
    ;; 1 u z = 1 fails only at z = 0 and z = 1.
    (expect-equal '(-1 2 -2 :top) (join-set h 1 :top))
    (expect (valid-p h))
    (expect (strong-p h))
    (expect-equal -1 (orthocomplement h 1))
    (expect (orthogonal-p h 1 -1))
    (expect (not (orthogonal-p h 1 2)))
    (expect (commutes-p h 1 -1))
    (expect (not (commutes-p h 1 2)))))

(deftest the-lattice-of-the-meet (:suite known-answers :claim "MEET-LATTICE gives back the orthomodular lattice a hyperlattice was made from, and a lattice is its own")
  (let ((mo2 (horizontal-lattice 2)))
    (expect (eq mo2 (meet-lattice mo2)))
    (dolist (h (list (upset-hyperlattice mo2) (superposition-hyperlattice mo2)))
      (let ((l (meet-lattice h)))
        (expect-equal 'orthomodular-lattice (class-name (class-of l)))
        (expect (valid-p l))
        (expect-equal (elements mo2) (elements l))
        (expect (loop for x in (elements mo2)
                      always (and (eql (orthocomplement mo2 x) (orthocomplement l x))
                                  (loop for y in (elements mo2)
                                        always (and (eql (join mo2 x y) (join l x y))
                                                    (eql (meet mo2 x y) (meet l x y))))))
                "the same operations")))))

(deftest which-class-each-constructor-gives (:suite known-answers :claim "An orthomodular lattice is an orthomodular hyperlattice; its upset hyperlattice is one too, that of another lattice is a strong hyperlattice; a lattice given to MAKE-ORTHOMODULAR-HYPERLATTICE makes an orthomodular lattice")
  (let ((mo2 (horizontal-lattice 2)))
    (expect (typep mo2 'orthomodular-hyperlattice))
    (expect-equal 'orthomodular-hyperlattice (class-name (class-of (upset-hyperlattice mo2))))
    (expect-equal 'strong-hyperlattice (class-name (class-of (upset-hyperlattice (boolean-lattice 2)))))
    (expect-equal 'strong-hyperlattice (class-name (class-of (superposition-hyperlattice (boolean-lattice 2)))))
    (expect-equal 'strong-hyperlattice
                  (class-name (class-of (upset-hyperlattice
                                         (make-ortholattice (hexagon) *hexagon-orthocomplement*)))))
    (expect-equal 'orthomodular-lattice
                  (class-name (class-of (make-orthomodular-hyperlattice
                                         (boolean-lattice 2) (lambda (x) (logxor x 3))))))))

(deftest a-modular-lattice-with-no-orthocomplement (:suite known-answers :claim "The superposition join needs no orthocomplement: on M3 a v b = {c, 1}, the join of a line and a line in a plane without the two lines")
  (let ((h (superposition-hyperlattice (diamond-lattice))))
    (expect-equal '(:c :top) (join-set h :a :b))
    (expect (valid-p h))
    (expect (strong-p h))
    (expect-equal '() (orthocomplementations (diamond-lattice)))))

(deftest axioms-of-an-orthomodular-hyperlattice (:suite known-answers :claim "Each axiom is named when it is the one that fails: O6 breaks the orthomodular law, the join that holds everything is not strong, and a strong hyperjoin on 2^3 leaves the union out of the join of two atoms")
  (flet ((violation (hyperlattice orthocomplement)
           (handler-case (progn (make-orthomodular-hyperlattice hyperlattice orthocomplement) nil)
             (axiom-violation (c) (cons (axiom-violation-axiom c) (axiom-violation-witnesses c))))))
    ;; a < b in O6, but a u (a' ^ b) = a.
    (expect-equal '(:orthomodular hyperlattices/ortholattice-test::a hyperlattices/ortholattice-test::b)
                  (violation (upset-hyperlattice (hexagon)) *hexagon-orthocomplement*))
    ;; 0 is in 1 v 0, but 1 <= 0 fails.
    (expect-equal '(:strong 1 0)
                  (violation (make-hyperlattice '(0 1) (constantly '(0 1)) #'min :strong nil)
                             '((0 . 1) (1 . 0))))
    (expect-equal :orthocomplement-involution
                  (first (violation (upset-hyperlattice (diamond-lattice))
                                    '((:bottom . :top) (:a . :b) (:b . :c) (:c . :a) (:top . :bottom)))))
    (let ((h (make-hyperlattice (loop for i below 8 collect i) #'join-without-the-union #'logand
                                :test 'eql :extra-axioms '(:strong))))
      (expect-equal '(0 7) (join-set h 1 2) :description "the join of two atoms lacks 3, their union")
      (expect-equal '(:orthogonal-join 1 2) (violation h (lambda (x) (logxor x 7)))))))

(deftest the-axioms-in-order (:suite known-answers :claim "An orthomodular hyperlattice asks the axioms of a strong hyperlattice, then six of its own, and an orthomodular lattice asks the same, least bounds and a single-valued join")
  (let ((own '(:bounded :orthocomplement-involution :orthocomplement-order-reversing
               :orthocomplement-complement :orthomodular :orthogonal-join))
        (plain (structure-axioms (upset-hyperlattice (boolean-lattice 1)))))
    (expect-equal (append (remove :konstantinidou-mittas plain) own)
                  (structure-axioms (superposition-hyperlattice (horizontal-lattice 2))))
    (expect-equal (append (remove :konstantinidou-mittas plain) own '(:join-single-valued))
                  (remove :preorder (remove :bounds (structure-axioms (horizontal-lattice 2)))))))

(deftest products-of-orthomodular-hyperlattices (:suite known-answers :claim "The product of two is one, componentwise, with a hyperlattice or a lattice as either factor; two lattices still make a lattice")
  (let* ((square (horizontal-lattice 1))
         (h (superposition-hyperlattice (horizontal-lattice 2)))
         (p (direct-product h square)))
    (expect-equal 'orthomodular-hyperlattice (class-name (class-of p)))
    (expect-equal '((2 . 1) (-2 . 1) (:top . 1)) (join-set p '(1 . 1) '(-1 . :bottom)))
    (expect-equal '(-1 . -1) (orthocomplement p '(1 . 1)))
    (expect (valid-p p))
    (expect-equal 'orthomodular-hyperlattice (class-of-product square h))
    (expect-equal 'orthomodular-hyperlattice (class-of-product h h))
    (expect-equal 'orthomodular-lattice (class-of-product square square))
    (expect-equal 'strong-hyperlattice (class-of-product h (boolean-lattice 1)))
    (expect-equal 'strong-hyperlattice
                  (class-of-product (make-ortholattice (hexagon) *hexagon-orthocomplement*) h))))
