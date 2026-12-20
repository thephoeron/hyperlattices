;;;; m-hyperlattice.lisp -- Morgado hyperlattices of a preorder

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; Source: J. Morgado, Introducao a Teoria dos Reticulados.

(in-package #:hyperlattices/m-hyperlattice)

(defclass m-hyperlattice (finite-hyperstructure)
  ((preorder-table :initarg :preorder-table :reader preorder-table
                   :documentation "Simple vector; entry I is the bitset of J with I below-or-equal J."))
  (:documentation "Morgado hyperlattice: a preordered set in which x join y is the set of least
upper bounds of {x, y} and x meet y the set of greatest lower bounds, both
required to be non-empty (Morgado, Introducao a Teoria dos Reticulados)."))

(define-axiom :preorder (s n jt mt)
    "the underlying relation is reflexive and transitive"
  (unless (typep s 'm-hyperlattice)
    (hl-error "The axiom :PREORDER applies only to an M-HYPERLATTICE, not to ~S." s))
  (let ((up (preorder-table s)))
    (dotimes (i n)
      (unless (logbitp i (svref up i)) (fail i))
      (do-bits (j (svref up i))
        (unless (bitset-subset-p (svref up j) (svref up i)) (fail i j))))))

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
                 (do-bits (k bounds (nreverse result))
                   (when (bitset-subset-p bounds (svref rows k))
                     (push (svref vector k) result))))))
        (%make 'm-hyperlattice (coerce vector 'list)
               (lambda (a b) (extrema up a b)) t
               (lambda (a b) (extrema down a b)) t
               :test test :check check
               :initargs (list :preorder-table up))))))


;;; In a Morgado hyperlattice the order is the preorder it was built from, so
;;; LEQ reads the preorder directly rather than recovering it from the meet.

(defmethod leq ((structure m-hyperlattice) a b)
  (logbitp (element-index structure b)
           (svref (preorder-table structure) (element-index structure a))))
