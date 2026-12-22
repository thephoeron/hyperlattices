;;;; lattice/lattice.lisp -- lattices: both operations single-valued

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/lattice)

(defclass lattice (strong-hyperlattice multilattice m-hyperlattice) ()
  (:documentation "An ordinary lattice: join and meet are both single-valued."))

(defmethod required-axioms append ((structure lattice))
  '(:join-single-valued))

(defun make-lattice (elements join meet &key (test 'equal) (check t))
  "Make a LATTICE on ELEMENTS. JOIN and MEET are functions of two elements that
return an element. With CHECK (the default) the lattice axioms are verified
and an AXIOM-VIOLATION is signalled on failure. TEST is the carrier's
equality: EQ, EQL, EQUAL (default) or EQUALP."
  (%make 'lattice elements join nil meet nil :test test :check check))

(defun lattice-from-order (elements leq &key (test 'equal) (check t))
  "Make the LATTICE whose order is the partial order LEQ on ELEMENTS. Signals
an error if LEQ is not a partial order or some pair lacks a join or meet."
  (multiple-value-bind (vector index) (%carrier elements test)
    (let ((up (%relation-rows vector leq)))
      (%check-partial-order vector up)
      (let* ((order (make-bit-order up))
             (joins (order-joins order))
             (meets (order-meets order)))
        (loop for (operation name) in (list (list joins "least upper bound")
                                            (list meets "greatest lower bound"))
              for missing = (missing-bound operation)
              do (when missing
                   (hl-error "~S and ~S have no ~A." (svref vector (first missing))
                             (svref vector (second missing)) name)))
        (make-instance 'lattice
                       :encoding (make-instance 'finite-encoding
                                                :carrier vector :index index :test (%test-name test)
                                                :order order :joins joins :meets meets)
                       :check check)))))

(defun %rule-or-stored (lattice rule set)
  "The operation that the function RULE makes from the order of LATTICE. When, for
want of a check, the joins of LATTICE are not the least upper bounds in it, the
operation is made from SET, a function of two indices to a bitset."
  (let ((order (encoded-order (encoding lattice))))
    (if (and (partial-order-p order)
             (eq (join-operation lattice) (order-joins order)))
        (funcall rule order)
        (%store (%cardinality lattice) set))))

(defun %upset-joins (lattice)
  "The operation of the elements at or above the join of two of LATTICE."
  (let ((n (%cardinality lattice)))
    (%rule-or-stored lattice #'upset-operation
                     (lambda (i j)
                       (let ((k (%join lattice i j)))
                         (loop for z below n
                               when (%leq lattice k z) sum (bit-singleton z)))))))

(defmethod upset-hyperlattice ((lattice lattice) &key (check t))
  "Make a STRONG-HYPERLATTICE."
  (%derive 'strong-hyperlattice lattice
           (list :joins (%upset-joins lattice))
           :extra-axioms '(:konstantinidou-mittas)
           :check check))

(defmethod direct-product ((first lattice) (second lattice) &key (check t))
  (%direct-product 'lattice first second check))
