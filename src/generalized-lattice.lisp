;;;; generalized-lattice.lisp -- partial orders that a join and a meet both give

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; The type stands above lattices, strong hyperlattices and ordered
;;;; superlattices. What the literature calls a generalised lattice (M. K. Murty
;;;; and U. M. Swamy, 1978; P. R. Kishore, M. K. Murty, V. S. Ramani and M. D. P.
;;;; Patnaik, 2009) is narrower: it is the MULTILATTICE of multilattice.lisp.

(in-package #:hyperlattices/generalized-lattice)

(defclass generalized-lattice (hyperstructure poset) ()
  (:documentation "A partial order with two hyperoperations that agree with it: x <= y, y in
x join y, and x in x meet y say the same. Both are commutative and never empty,
and they need not be associative. Make instances with MAKE-GENERALIZED-LATTICE."))

(defun %order-witness (structure)
  "A pair on which the join, the meet and <= differ, or at which <= is no
partial order, or NIL."
  (let ((joins (join-operation structure))
        (meets (meet-operation structure))
        (n (%cardinality structure)))
    (dotimes (i n)
      (dotimes (j n)
        (let ((below (not (%leq structure i j))))
          (unless (and (eq below (not (operation-member-p joins j i j)))
                       (eq below (not (operation-member-p meets i i j))))
            (return-from %order-witness (list i j))))))
    (or (%antisymmetry-witness structure) (%preorder-witness structure))))

(setf (gethash :order *axioms*)
      (cons "y is in x join y, and x in x meet y, exactly when x <= y, a partial order"
            #'%order-witness))

(defmethod required-axioms append ((structure generalized-lattice))
  "Both operations are commutative and never empty, and give one partial order.
A strong hyperlattice asks for the order after :STRONG, which names what is
wrong with its join."
  (append '(:join-nonempty :meet-nonempty :join-commutative :meet-commutative)
          (if (typep structure 'hyperlattices/hyperlattice:hyperlattice)
              '()
              '(:order))))

(defun make-generalized-lattice (elements join meet &key (test 'equal) (check t) extra-axioms)
  "Make a GENERALIZED-LATTICE on ELEMENTS. JOIN and MEET both return lists of
elements. See MAKE-LATTICE for TEST and CHECK."
  (%make 'generalized-lattice elements join t meet t
         :test test :check check :extra-axioms extra-axioms))

(defmethod direct-product ((first generalized-lattice) (second generalized-lattice)
                           &key (check t))
  "Join and meet pairs in both places."
  (%direct-product 'generalized-lattice first second check))
