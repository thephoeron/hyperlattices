;;;; m-hyperlattice.lisp -- Morgado hyperlattices of a preorder

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; Source: J. Morgado, Introducao a Teoria dos Reticulados.

(in-package #:hyperlattices/m-hyperlattice)

(defclass m-hyperlattice (superlattice preordered-set) ()
  (:documentation "Morgado hyperlattice: a preordered set in which x join y is the set of least
upper bounds of {x, y} and x meet y the set of greatest lower bounds, both
required to be non-empty (Morgado, Introducao a Teoria dos Reticulados). It is a
lattice in which each element is replaced by a non-empty set of elements each
below the others (P3 of ROADMAP.md)."))

(defun %least-bounds-in (rows i j)
  "The bitset of the bounds of I and J in ROWS that have all of those bounds in
their own row."
  (let ((bounds (logand (svref rows i) (svref rows j)))
        (result 0))
    (dolist (k (bitset-indices bounds) result)
      (when (bitset-subset-p bounds (svref rows k))
        (setf result (logior result (bit-singleton k)))))))

(defun %bounds-witness (structure)
  "A pair whose join is not the set of its least upper bounds, or whose meet is
not that of its greatest lower bounds, or NIL."
  (let* ((up (%upper-rows structure))
         (down (%transpose-rows up))
         (joins (join-operation structure))
         (meets (meet-operation structure))
         (n (length up)))
    (dotimes (i n nil)
      (dotimes (j n)
        (unless (and (= (operation-set joins i j) (%least-bounds-in up i j))
                     (= (operation-set meets i j) (%least-bounds-in down i j)))
          (return-from %bounds-witness (list i j)))))))

(setf (gethash :bounds *axioms*)
      (cons "joins and meets are the sets of least upper and of greatest lower bounds"
            #'%bounds-witness))

(defmethod required-axioms append ((structure m-hyperlattice))
  "The laws of a superlattice follow from these two (P3 of ROADMAP.md)."
  '(:preorder :bounds))

(defun %least-bound-operations (ordered)
  "The operations of the least upper and of the greatest lower bounds in ORDERED, as
two values. They are kept as sets when, for want of a check, it has no preorder."
  (let ((order (encoded-order (encoding ordered))))
    (if (typep order 'bit-order)
        (values (order-joins order) (order-meets order))
        (let* ((up (%upper-rows ordered))
               (down (%transpose-rows up))
               (n (length up)))
          (values (%store n (lambda (i j) (%least-bounds-in up i j)))
                  (%store n (lambda (i j) (%least-bounds-in down i j))))))))

(defun make-m-hyperlattice (elements preorder &key (test 'equal) (check t))
  "Make Morgado's M-HYPERLATTICE from the preorder PREORDER on ELEMENTS:
x join y is the set of least upper bounds of {x, y} and x meet y the set of
greatest lower bounds, where in a preorder there may be several equivalent
ones. CHECK verifies that PREORDER is a preorder and no join or meet is empty."
  (let* ((ordered (make-preordered-set elements preorder :test test :check nil))
         (structure (multiple-value-bind (joins meets) (%least-bound-operations ordered)
                      (%derive 'm-hyperlattice ordered (list :joins joins :meets meets)))))
    (when check
      ;; What is wrong with the operations follows from what is with the relation.
      (check-axioms structure :axioms '(:preorder))
      (check-axioms structure))
    structure))

(defmethod direct-product ((first m-hyperlattice) (second m-hyperlattice) &key (check t))
  "The least bounds of two pairs are the pairs of least bounds."
  (%direct-product 'm-hyperlattice first second check))
