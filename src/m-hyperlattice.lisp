;;;; m-hyperlattice.lisp -- Morgado hyperlattices of a preorder

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; Source: J. Morgado, Introducao a Teoria dos Reticulados.

(in-package #:hyperlattices/m-hyperlattice)

(defclass m-hyperlattice (hyperstructure) ()
  (:documentation "Morgado hyperlattice: a preordered set in which x join y is the set of least
upper bounds of {x, y} and x meet y the set of greatest lower bounds, both
required to be non-empty (Morgado, Introducao a Teoria dos Reticulados)."))

(defun %preorder-witness (s)
  "An element at which the preorder of the M-HYPERLATTICE S is not
reflexive, as a one-element list, or a pair (i j) with i <= j through which
it is not transitive, or NIL."
  (unless (typep s 'm-hyperlattice)
    (hl-error "The axiom :PREORDER applies only to an M-HYPERLATTICE, not to ~S." s))
  (%row-preorder-witness (%upper-rows s)))

(setf (gethash :preorder *axioms*)
      (cons "the underlying relation is reflexive and transitive" #'%preorder-witness))

(defmethod required-axioms append ((structure m-hyperlattice))
  '(:preorder :join-nonempty :meet-nonempty))

(defun make-m-hyperlattice (elements preorder &key (test 'equal) (check t))
  "Make Morgado's M-HYPERLATTICE from the preorder PREORDER on ELEMENTS:
x join y is the set of least upper bounds of {x, y} and x meet y the set of
greatest lower bounds, where in a preorder there may be several equivalent
ones. CHECK verifies that PREORDER is a preorder and no join or meet is empty."
  (multiple-value-bind (vector index) (%carrier elements test)
    (let* ((up (%relation-rows vector preorder))
           (down (%transpose-rows up)))
      (flet ((extrema (rows a b)
               (let ((bounds (logand (svref rows (gethash a index))
                                     (svref rows (gethash b index))))
                     (result '()))
                 (dolist (k (bitset-indices bounds) (nreverse result))
                   (when (bitset-subset-p bounds (svref rows k))
                     (push (svref vector k) result))))))
        (%make 'm-hyperlattice (coerce vector 'list)
               (lambda (a b) (extrema up a b)) t
               (lambda (a b) (extrema down a b)) t
               :test test :check check
               :order (make-instance 'relation-rows :rows up))))))
