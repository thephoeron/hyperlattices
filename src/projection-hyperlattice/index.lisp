;;;; projection-hyperlattice/index.lisp -- an index of projections

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; An index holds the projections put into it, once each, and their order. It
;;;; only grows. Its positions, the integers from 0, form a finite ordered set.

(in-package #:hyperlattices/projection-hyperlattice)

(defclass projection-index ()
  ((structure :initarg :structure :reader index-structure
              :documentation "The PROJECTION-HYPERLATTICE of the stored projections.")
   (stored :initform (make-array 16 :adjustable t :fill-pointer 0) :reader %stored
           :documentation "The projections, by position.")
   (positions :initform (make-hash-table) :reader %positions
              :documentation "Table from keys to positions.")
   (above :initform (make-array 16 :adjustable t :fill-pointer 0) :reader %above
          :documentation "For each position the bitset of those at or above it.")
   (below :initform (make-array 16 :adjustable t :fill-pointer 0) :reader %below
          :documentation "For each position the bitset of those at or below it."))
  (:documentation "A growing set of projections, each stored once under a unique key, with
their order. Its elements are the positions of what it stores. Make instances
with MAKE-PROJECTION-INDEX."))

(defmethod print-object ((index projection-index) stream)
  "Print the number of projections and the factors."
  (print-unreadable-object (index stream :type t)
    (format stream "of ~D on ~A"
            (cardinality index)
            (%factors-name (factor-dimensions (index-structure index))))))

(defmethod make-projection-index ((structure projection-hyperlattice))
  "An empty index."
  (make-instance 'projection-index :structure structure))

(defmethod stored-position ((index projection-index) x)
  "Look up the key of X."
  (values (gethash (element-key (index-structure index) x) (%positions index))))

(defun %insert (index x key)
  "Store X, which is new, under KEY. What is known of the order spares
comparisons: X is below all that is above something it is below, and not below
anything under something it is not below; and the same upwards."
  (let* ((n (cardinality index))
         (stored (%stored index))
         (above (%above index))
         (below (%below index))
         (up 0)
         (down 0)
         (open-up (1- (ash 1 n)))
         (open-down open-up))
    (dotimes (i n)
      (when (logbitp i open-up)
        (cond ((%below-p x (aref stored i))
               (setf up (logior up (aref above i))
                     open-up (logandc2 open-up (aref above i))))
              (t
               (setf open-up (logandc2 open-up (aref below i))))))
      (when (and (logbitp i open-down) (not (logbitp i up)))
        (cond ((%below-p (aref stored i) x)
               (setf down (logior down (aref below i))
                     open-down (logandc2 open-down (aref below i))))
              (t
               (setf open-down (logandc2 open-down (aref above i)))))))
    (let ((self (ash 1 n)))
      (dolist (i (bitset-indices up))
        (setf (aref below i) (logior (aref below i) self)))
      (dolist (i (bitset-indices down))
        (setf (aref above i) (logior (aref above i) self)))
      (vector-push-extend x stored)
      (vector-push-extend (logior up self) above)
      (vector-push-extend (logior down self) below))
    (setf (gethash key (%positions index)) n)))

(defmethod store-element ((index projection-index) x)
  "Look up the key of X, and insert X when it is new."
  (let* ((key (element-key (index-structure index) x))
         (position (gethash key (%positions index))))
    (if position
        (values position nil)
        (values (%insert index x key) t))))

(defun %check-positions (index &rest positions)
  "Signal NOT-AN-ELEMENT for the first of POSITIONS that INDEX lacks."
  (dolist (position positions)
    (unless (element-p index position)
      (error 'not-an-element :object position :structure index))))

(defmethod stored-element ((index projection-index) position)
  "Read the vector of projections."
  (%check-positions index position)
  (aref (%stored index) position))

(defmethod elements ((structure projection-index))
  "The positions, from 0."
  (loop for i below (cardinality structure) collect i))

(defmethod cardinality ((structure projection-index))
  "The number of projections stored."
  (length (%stored structure)))

(defmethod element-p ((structure projection-index) object)
  "True for a position in use."
  (typep object `(integer 0 (,(cardinality structure)))))

(defmethod equal-elements-p ((structure projection-index) x y)
  "Each projection has one position."
  (%check-positions structure x y)
  (= x y))

(defmethod leq ((structure projection-index) a b)
  "Read one bit; no projection is looked at."
  (%check-positions structure a b)
  (logbitp b (aref (%above structure) a)))

(defmethod lt ((structure projection-index) a b)
  "Read one bit; no projection is looked at."
  (and (leq structure a b) (/= a b)))

(defmethod covers ((structure projection-index))
  "The pairs (A . B) with A < B and no stored projection between them."
  (loop for a in (elements structure)
        nconc (loop for b in (bitset-indices (aref (%above structure) a))
                    when (= (logcount (logand (aref (%above structure) a)
                                              (aref (%below structure) b)))
                            2)
                      collect (cons a b))))
