;;;; finite-hyperstructure/operations.lisp -- operations on the indices of a finite carrier

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; An operation takes two indices of a carrier of N elements to a set of them,
;;;; as a bitset. The functions here are what the methods for finite carriers ask
;;;; of the object that keeps one. How it is kept is in bit-vectors.lisp and in
;;;; hyperjoin.lisp.

(in-package #:hyperlattices/finite-hyperstructure)

(defgeneric operation-set (operation i j)
  (:documentation "The bitset of the indices in I * J."))

(defgeneric operation-index (operation i j)
  (:documentation "The only index in I * J, or NIL when it has none or several.")
  (:method (operation i j)
    (let ((set (operation-set operation i j)))
      (and (singleton-bitset-p set) (singleton-index set)))))

(defgeneric operation-member-p (operation k i j)
  (:documentation "True when the index K is in I * J.")
  (:method (operation k i j)
    (logbitp k (operation-set operation i j))))

(defun %extend (operation a b)
  "Extend OPERATION to bitsets: the union of i*j for i in A and j in B."
  (let ((result 0))
    (dolist (i (bitset-indices a) result)
      (dolist (j (bitset-indices b))
        (setf result (logior result (operation-set operation i j)))))))

(defun %same-operation-p (first second n)
  "True when FIRST and SECOND agree on the indices below N."
  (or (eq first second)
      (dotimes (i n t)
        (dotimes (j n)
          (unless (= (operation-set first i j) (operation-set second i j))
            (return-from %same-operation-p nil))))))
