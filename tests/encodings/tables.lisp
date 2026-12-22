;;;; tests/encodings/tables.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/encodings-test)

;;; Finite tables, which the library itself used up to 1.6.0. They are a second
;;; encoding, written from the operations that each sample defines and not from what
;;; the library made of them, so that every generic function can be asked twice.

(defsuite all :parent hyperlattices-test:all
  :documentation "The encodings of finite structures against tables.")

(defclass table-operation ()
  ((size :initarg :size :reader operation-size
         :documentation "The number N of elements of the carrier.")
   (entries :initarg :entries :reader operation-entries
            :documentation "Simple vector; entry I*N+J is the bitset of I * J."))
  (:documentation "An operation kept as a table with an entry for each pair."))

(defmethod operation-set ((operation table-operation) i j)
  "Read the table."
  (%ref (operation-entries operation) (operation-size operation) i j))

(defun tabulate (elements test function)
  "The TABLE-OPERATION on the indices of ELEMENTS, a list, of FUNCTION, which
takes two elements to a list of them."
  (let ((n (length elements)))
    (flet ((bits (set)
             (loop for x in elements
                   for k from 0
                   when (member x set :test test) sum (ash 1 k))))
      (make-instance 'table-operation
                     :size n
                     :entries (coerce (loop for x in elements
                                            nconc (loop for y in elements
                                                        collect (bits (funcall function x y))))
                                      'simple-vector)))))

(defun readings (structure)
  "The initarg for the reading that STRUCTURE has, if any."
  (typecase structure
    (probabilistic-hyperlattice (list :reading (probability-reading structure)))
    (quantum-measure-hyperlattice (list :reading (measure-reading structure)))
    (t '())))

(defun on-tables (structure leq &optional join meet)
  "A copy of STRUCTURE that keeps the relation LEQ and the operations JOIN and MEET
in tables. The three are functions of two elements, and the operations give
lists."
  (let* ((elements (elements structure))
         (test (hyperlattices/internals:carrier-test structure))
         (rows (map 'simple-vector
                    (lambda (x)
                      (loop for y in elements
                            for k from 0
                            when (funcall leq x y) sum (ash 1 k)))
                    elements)))
    (apply #'make-instance (class-of structure)
           :encoding (%changed-encoding (encoding structure)
                                        :order (make-instance 'relation-rows :rows rows)
                                        :joins (and join (tabulate elements test join))
                                        :meets (and meet (tabulate elements test meet)))
           :extra-axioms (extra-axioms structure)
           (readings structure))))

(defun kept-in-tables-p (structure)
  "True when nothing of STRUCTURE is read from bits."
  (and (typep (encoded-order (encoding structure)) 'relation-rows)
       (typep (join-operation structure) '(or null table-operation stored-operation))
       (typep (meet-operation structure) '(or null table-operation stored-operation))))
