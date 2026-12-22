;;;; finite-hyperstructure/encoding.lisp -- the encoding of a finite carrier

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/finite-hyperstructure)

(defclass finite-encoding (structure-encoding)
  ((carrier :initarg :carrier :reader encoded-carrier
            :documentation "Simple vector of the elements; an element's position is its index.")
   (index :initarg :index :reader encoded-index
          :documentation "Hash table mapping each element to its index.")
   (test :initarg :test :reader encoded-test
         :documentation "Equality test of the carrier: EQ, EQL, EQUAL or EQUALP.")
   (order :initarg :order :initform nil :reader encoded-order
          :documentation "The relation <= on the indices, or NIL when it is read from the meet.")
   (joins :initarg :joins :initform nil :reader encoded-joins
          :documentation "The operation that gives the join of two indices, or NIL.")
   (meets :initarg :meets :initform nil :reader encoded-meets
          :documentation "The operation that gives the meet of two indices, or NIL.")
   (orthocomplements :initarg :orthocomplements :initform nil :reader encoded-orthocomplements
                     :documentation "Simple vector; entry I is the index of the orthocomplement of
element I. NIL when there is none.")
   (values :initarg :values :initform nil :reader encoded-values
           :documentation "Simple vector of rationals; entry I is the value of the probability, the
quantum measure or the state at element I. NIL when there is none.")
   (functional :initarg :functional :initform nil :reader encoded-functional
               :documentation "Simple vector of complex rationals; entry I*N+J is D(i, j). NIL when
there is no decoherence functional."))
  (:documentation "A finite carrier in a vector, with operations on the indices."))

(defmethod write-carrier-size ((encoding finite-encoding) stream)
  "The number of elements."
  (format stream "~D element~:P" (length (encoded-carrier encoding))))

(defun %changed-encoding (encoding &rest changes)
  "A FINITE-ENCODING like ENCODING but for CHANGES, a list of initargs. Both
share what they have in common."
  (apply #'make-instance 'finite-encoding
         (append changes
                 (list :carrier (encoded-carrier encoding)
                       :index (encoded-index encoding)
                       :test (encoded-test encoding)
                       :order (encoded-order encoding)
                       :joins (encoded-joins encoding)
                       :meets (encoded-meets encoding)
                       :orthocomplements (encoded-orthocomplements encoding)
                       :values (encoded-values encoding)
                       :functional (encoded-functional encoding)))))

;;; Relations on the indices

(defgeneric related-p (relation i j)
  (:documentation "True when the index I is below or equal to J in RELATION."))

(defclass relation-rows ()
  ((rows :initarg :rows :reader upper-rows
         :documentation "Simple vector; entry I is the bitset of the J with I <= J."))
  (:documentation "Any relation on the indices of a finite carrier."))

(defmethod related-p ((relation relation-rows) i j)
  "Read one bit."
  (logbitp j (svref (upper-rows relation) i)))

(defun %below-p (encoding i j)
  "True when the index I is below or equal to J, in the order that ENCODING keeps
or else as I in I meet J."
  (let ((order (encoded-order encoding)))
    (if order
        (related-p order i j)
        (operation-member-p (encoded-meets encoding) i i j))))
