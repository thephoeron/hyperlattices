;;;; hyperlattice.lisp -- join hyperlattices: a multi-valued join, a single-valued meet

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; Sources: M. Konstantinidou, J. Mittas, "An introduction to the theory of
;;;; hyperlattices", Math. Balkanica 7 (1977) 187-193; S. Rasouli, B. Davvaz,
;;;; "Lattices derived from hyperlattices", Comm. Algebra 38 (2010)
;;;; 2720-2737; A. Soltani Lashkenari, B. Davvaz, An. St. Univ. Ovidius
;;;; Constanta 25(2) (2017).

(in-package #:hyperlattices/hyperlattice)

(defclass hyperlattice (superlattice poset) ()
  (:documentation "Join hyperlattice: join is a hyperoperation and meet an ordinary operation
(Konstantinidou and Mittas, 1977; restated by Rasouli and Davvaz, 2010). It is
ordered by its meet, and its join need not agree with that order:
STRONG-HYPERLATTICE asks that it does."))

(defmethod required-axioms append ((structure hyperlattice))
  '(:meet-single-valued))

(defun make-hyperlattice (elements join meet
                          &key (test 'equal) (check t) (strong t) extra-axioms)
  "Make a STRONG-HYPERLATTICE on ELEMENTS, or with STRONG NIL a HYPERLATTICE, whose
join need not agree with its order. JOIN returns a list of elements, MEET
returns one element. EXTRA-AXIOMS may name more conditions to require. See
MAKE-LATTICE for TEST and CHECK."
  (%make (if strong 'hyperlattices/strong-hyperlattice:strong-hyperlattice 'hyperlattice)
         elements join t meet nil
         :test test :check check :extra-axioms extra-axioms))

(defmethod direct-product ((first hyperlattice) (second hyperlattice) &key (check t))
  (%direct-product 'hyperlattice first second check))

(defun lashkenari-davvaz-hyperlattice ()
  "The three-element join hyperlattice of Example 3 in Soltani Lashkenari and
Davvaz (2017), with b join c = {a, b, c}. The extracted text of the paper
shows c meet b = b, contradicting b meet c = a and commutativity; this uses
c meet b = a. The result satisfies the four join-hyperlattice axioms but is
neither strong nor Konstantinidou-Mittas."
  (let ((carrier '(:a :b :c)))
    (make-hyperlattice carrier
                       (operation-from-table carrier '(((:a) (:b)       (:c))
                                                       ((:b) (:b)       (:a :b :c))
                                                       ((:c) (:a :b :c) (:c))))
                       (operation-from-table carrier '((:a :a :a)
                                                       (:a :b :a)
                                                       (:a :a :c)))
                       :test 'eq
                       :strong nil)))
