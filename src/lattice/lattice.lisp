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
    (let* ((up (%relation-rows vector leq))
           (down (%transpose-rows up)))
      (%check-partial-order vector up)
      (flet ((extremal (rows a b what)
               ;; The member of the bounds that lies below (or above) them all.
               (let ((bounds (logand (svref rows (gethash a index))
                                     (svref rows (gethash b index)))))
                 (dolist (k (bitset-indices bounds) (hl-error "~S and ~S have no ~A." a b what))
                   (when (bitset-subset-p bounds (svref rows k))
                     (return (svref vector k)))))))
        (make-lattice (coerce vector 'list)
                      (lambda (a b) (extremal up a b "least upper bound"))
                      (lambda (a b) (extremal down a b "greatest lower bound"))
                      :test test :check check)))))


(defmethod upset-hyperlattice ((lattice lattice) &key (check t))
  (make-hyperlattice (elements lattice)
                     (lambda (a b) (principal-filter lattice (join lattice a b)))
                     (lambda (a b) (meet lattice a b))
                     :test (carrier-test lattice)
                     :check check
                     :extra-axioms '(:konstantinidou-mittas)))


(defmethod direct-product ((first lattice) (second lattice) &key (check t))
  (%direct-product 'lattice first second check))
