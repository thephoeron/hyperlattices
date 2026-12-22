;;;; poset.lisp -- carriers with a partial order

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/poset)

(defclass poset (preordered-set) ()
  (:documentation "A carrier with a partial order: a preorder in which x <= y and y <= x only
when x = y. Two elements need not have a join or a meet. Make instances with
MAKE-POSET."))

(defun %antisymmetry-witness (structure)
  "A pair (i j) of different elements of STRUCTURE with i <= j <= i, or NIL."
  (let ((n (%cardinality structure)))
    (dotimes (i n nil)
      (loop for j from (1+ i) below n
            when (and (%leq structure i j) (%leq structure j i))
              do (return-from %antisymmetry-witness (list i j))))))

(setf (gethash :antisymmetric *axioms*)
      (cons "x <= y and y <= x give x = y" #'%antisymmetry-witness))

(defmethod required-axioms append ((structure poset))
  "As for a PREORDERED-SET, the laws of a hyperstructure's operations give it."
  (if (typep structure 'hyperstructure)
      '()
      '(:antisymmetric)))

(defun make-poset (elements leq &key (test 'equal) (check t))
  "Make a POSET of ELEMENTS from the partial order LEQ, a predicate that is true
of two elements when the first is below or equal to the second. CHECK verifies
that it is a partial order. See MAKE-LATTICE for TEST."
  (make-instance 'poset
                 :encoding (%ordered-encoding elements leq test)
                 :check check))

(defmethod direct-product ((first poset) (second poset) &key (check t))
  "Compare pairs in both places."
  (%product-order 'poset first second check))
