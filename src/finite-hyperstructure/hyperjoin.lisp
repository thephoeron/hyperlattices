;;;; finite-hyperstructure/hyperjoin.lisp -- operations that an order does not fix

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; An order does not say what a hyperjoin is: the chain of three elements has 28
;;;; that are strong. A hyperjoin that follows a rule is computed from the bits of
;;;; the order when it is asked for. One given as arbitrary sets keeps each
;;;; different set once, and the number of its set for each pair.

(in-package #:hyperlattices/hyperjoin)

;;; Rules

(defun upset-operation (order)
  "The operation of all the upper bounds of two elements of the BIT-ORDER ORDER."
  (%same-side 'all-bounds (order-joins order)))

(defun nearest-operations (order)
  "The operations of the minimal upper and of the maximal lower bounds of two
elements of the partial order ORDER, as two values."
  (values (%same-side 'nearest-bounds (order-joins order))
          (%same-side 'nearest-bounds (order-meets order))))

(defclass superposition-operation (bound-operation) ()
  (:documentation "In a lattice, I * J is { k : i u k = j u k = i u j }."))

(defun superposition-operation (order)
  "The SUPERPOSITION-OPERATION of the BIT-ORDER ORDER, that of a lattice."
  (%same-side 'superposition-operation (order-joins order)))

(defmethod operation-member-p ((operation superposition-operation) k i j)
  "Compare the bits of the three joins, without finding the joins."
  (let ((shared (%shared-bits operation i j)))
    (and (= shared (%shared-bits operation i k))
         (= shared (%shared-bits operation j k)))))

(defmethod operation-set ((operation superposition-operation) i j)
  "Ask of each element."
  (let ((result 0))
    (dotimes (k (length (bound-bits operation)) result)
      (when (operation-member-p operation k i j)
        (setf result (logior result (bit-singleton k)))))))

;;; Stored sets

(defclass stored-operation ()
  ((size :initarg :size :reader stored-size
         :documentation "The number N of elements of the carrier.")
   (sets :initarg :sets :reader stored-sets
         :documentation "Simple vector of the different bitsets.")
   (numbers :initarg :numbers :reader stored-numbers
            :documentation "Vector of small integers; entry I*N+J is the place of I * J in the sets."))
  (:documentation "An operation given as arbitrary sets."))

(defmethod operation-set ((operation stored-operation) i j)
  "Look the number of the pair up."
  (svref (stored-sets operation)
         (aref (stored-numbers operation) (+ (* i (stored-size operation)) j))))

(defun %small-integers (numbers limit)
  "The simple vector NUMBERS of integers below LIMIT, in as few bits as the
implementation offers."
  (let ((small (make-array (length numbers)
                           :element-type (list 'unsigned-byte
                                               (max 1 (integer-length (1- limit)))))))
    (replace small numbers)))

(defun %store (n function)
  "The STORED-OPERATION of FUNCTION, from two indices below N to a bitset. It is
called once for each pair."
  (let ((numbers (make-array (* n n)))
        (places (make-hash-table))
        (sets '())
        (count 0))
    (dotimes (i n)
      (dotimes (j n)
        (let* ((set (funcall function i j))
               (place (gethash set places)))
          (unless place
            (setf place count
                  (gethash set places) count)
            (push set sets)
            (incf count))
          (setf (svref numbers (+ (* i n) j)) place))))
    (make-instance 'stored-operation
                   :size n
                   :sets (coerce (nreverse sets) 'simple-vector)
                   :numbers (%small-integers numbers count))))

(defun %store-elements (n function)
  "The STORED-OPERATION of FUNCTION, from two indices below N to an index. It is
called once for each pair."
  (let ((numbers (make-array (* n n)))
        (sets (make-array n)))
    (dotimes (i n)
      (setf (svref sets i) (bit-singleton i))
      (dotimes (j n)
        (setf (svref numbers (+ (* i n) j)) (funcall function i j))))
    (make-instance 'stored-operation
                   :size n :sets sets :numbers (%small-integers numbers n))))

(defun %stored (operation n)
  "OPERATION on the indices below N as a STORED-OPERATION, for a loop over every
triple, which asks for each set many times."
  (if (typep operation 'stored-operation)
      operation
      (%store n (lambda (i j) (operation-set operation i j)))))

(defun %recognized (operation candidates n)
  "The first of CANDIDATES that agrees with OPERATION on the indices below N, or
OPERATION."
  (or (find-if (lambda (candidate) (%same-operation-p operation candidate n)) candidates)
      operation))
