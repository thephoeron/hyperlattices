;;;; preordered-set.lisp -- carriers with a reflexive and transitive relation

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/preordered-set)

(defclass preordered-set (encoded-set) ()
  (:documentation "A carrier with a preorder <=: x <= x, and x <= y with y <= z gives x <= z.
Two elements may be each below the other. Make instances with
MAKE-PREORDERED-SET."))

(defun %preorder-witness (structure)
  "An element of STRUCTURE at which <= is not reflexive, as a one-element list,
or a pair (i j) with i <= j through which it is not transitive, or NIL."
  (%row-preorder-witness (%upper-rows structure)))

(setf (gethash :preorder *axioms*)
      (cons "the underlying relation is reflexive and transitive" #'%preorder-witness))

(defmethod required-axioms append ((structure preordered-set))
  "The laws of a hyperstructure's operations give its preorder (P11 and P13 of
ROADMAP.md), so there it is no axiom of its own."
  (if (typep structure 'hyperstructure)
      '()
      '(:preorder)))

(defun %ordered-encoding (elements relation test)
  "The FINITE-ENCODING of ELEMENTS with RELATION, a predicate on two of them,
and with no join or meet."
  (multiple-value-bind (vector index) (%carrier elements test)
    (make-instance 'finite-encoding
                   :carrier vector
                   :index index
                   :test (%test-name test)
                   :order (make-instance 'relation-rows
                                         :rows (%relation-rows vector relation)))))

(defun make-preordered-set (elements leq &key (test 'equal) (check t))
  "Make a PREORDERED-SET of ELEMENTS from LEQ, a predicate that is true of two
elements when the first is below or equal to the second. CHECK verifies that it
is a preorder. See MAKE-LATTICE for TEST."
  (make-instance 'preordered-set
                 :encoding (%ordered-encoding elements leq test)
                 :check check))

(defun %product-order (class first second check)
  "The product of the relations of FIRST and SECOND on pairs, as an instance of
CLASS, which has no join or meet."
  (make-instance class
                 :encoding (%ordered-encoding
                            (loop for x in (elements first)
                                  nconc (loop for y in (elements second) collect (cons x y)))
                            (lambda (p q)
                              (and (leq first (car p) (car q)) (leq second (cdr p) (cdr q))))
                            (%product-test first second))
                 :check check))

(defmethod direct-product ((first preordered-set) (second preordered-set) &key (check t))
  "Compare pairs in both places."
  (%product-order 'preordered-set first second check))
