;;;; hyperstructure.lisp -- the root of every type, and what an encoding answers

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; A type says which axioms hold. How the carrier and the operations are kept
;;;; is an encoding, an instance in one slot of the structure, so a type may be
;;;; infinite. The methods here answer for one, two or three elements, and ask
;;;; the encoding. The methods that go through a whole carrier are in
;;;; finite-hyperstructure/.

(in-package #:hyperlattices/hyperstructure)

;;; Classes

(defclass structure-encoding () ()
  (:documentation "How the carrier and the operations of a structure are kept. Abstract."))

(defclass encoded-set ()
  ((encoding :initarg :encoding :reader encoding
             :documentation "The STRUCTURE-ENCODING that keeps the carrier and the operations.")
   (extra-axioms :initarg :extra-axioms :initform '() :reader extra-axioms
                 :documentation "Axioms checked in addition to those the class requires."))
  (:documentation "A carrier with an encoding. Abstract, and the root of every type."))

(defclass hyperstructure (encoded-set) ()
  (:documentation "A carrier with two binary hyperoperations, JOIN and MEET. Abstract: make
instances with MAKE-LATTICE, MAKE-HYPERLATTICE, MAKE-SUPERLATTICE,
MAKE-M-HYPERLATTICE or one of the other constructors."))

(defmethod initialize-instance :after ((structure encoded-set) &key check)
  "With CHECK, verify every axiom STRUCTURE's class requires, and signal
AXIOM-VIOLATION with witnesses for the first that fails."
  (when check
    (check-axioms structure)))

(defgeneric write-carrier-size (encoding stream)
  (:documentation "Write to STREAM what PRINT-OBJECT says of the carrier that ENCODING keeps.")
  (:method (encoding stream)
    (write-string "infinite" stream)))

(defmethod print-object ((structure encoded-set) stream)
  "Print the type and the size of the carrier."
  (print-unreadable-object (structure stream :type t :identity t)
    (if (slot-boundp structure 'encoding)
        (write-carrier-size (encoding structure) stream)
        (write-string "uninitialized" stream))))

;;; What an encoding answers. The structure is passed for the conditions that
;;; name it. An encoding needs methods on ENCODED-ELEMENT-P, ENCODED-EQUAL-P,
;;; ENCODED-LEQ, ENCODED-IN-JOIN-P, ENCODED-JOIN-SET and ENCODED-MEET-SET; the
;;; other two have defaults.

(defgeneric encoded-element-p (encoding structure object)
  (:documentation "True when OBJECT is an element of STRUCTURE."))

(defgeneric encoded-equal-p (encoding structure x y)
  (:documentation "True when X and Y are one element."))

(defgeneric encoded-leq (encoding structure x y)
  (:documentation "True when X <= Y."))

(defgeneric encoded-in-join-p (encoding structure z x y)
  (:documentation "True when Z is in X join Y."))

(defgeneric encoded-join-set (encoding structure x y)
  (:documentation "The list of elements in X join Y."))

(defgeneric encoded-meet-set (encoding structure x y)
  (:documentation "The list of elements in X meet Y."))

(defun %only-member (name x y set)
  "The only member of the list SET, the result of the operation NAME on X and
Y. Signals NOT-SINGLE-VALUED when it has none or several."
  (if (and set (null (rest set)))
      (first set)
      (error 'not-single-valued :operation name :arguments (list x y) :result set)))

(defgeneric encoded-join (encoding structure x y)
  (:documentation "The only element of X join Y.")
  (:method (encoding structure x y)
    (%only-member "join" x y (encoded-join-set encoding structure x y))))

(defgeneric encoded-meet (encoding structure x y)
  (:documentation "The only element of X meet Y.")
  (:method (encoding structure x y)
    (%only-member "meet" x y (encoded-meet-set encoding structure x y))))

;;; Methods for every type

(defmethod element-p ((structure encoded-set) object)
  "Ask the encoding."
  (encoded-element-p (encoding structure) structure object))

(defmethod equal-elements-p ((structure encoded-set) x y)
  "Ask the encoding."
  (encoded-equal-p (encoding structure) structure x y))

(defmethod leq ((structure encoded-set) a b)
  "Ask the encoding."
  (encoded-leq (encoding structure) structure a b))

(defmethod lt ((structure encoded-set) a b)
  "A <= B and not B <= A."
  (let ((encoding (encoding structure)))
    (and (encoded-leq encoding structure a b)
         (not (encoded-leq encoding structure b a)))))

(defmethod join-set ((structure hyperstructure) a b)
  "Ask the encoding."
  (encoded-join-set (encoding structure) structure a b))

(defmethod meet-set ((structure hyperstructure) a b)
  "Ask the encoding."
  (encoded-meet-set (encoding structure) structure a b))

(defmethod in-join-p ((structure hyperstructure) z x y)
  "Ask the encoding."
  (encoded-in-join-p (encoding structure) structure z x y))

(defmethod join-leq ((structure hyperstructure) a b)
  "True when B is in A join B."
  (encoded-in-join-p (encoding structure) structure b a b))

(defmethod join ((structure hyperstructure) a b)
  "Ask the encoding."
  (encoded-join (encoding structure) structure a b))

(defmethod meet ((structure hyperstructure) a b)
  "Ask the encoding."
  (encoded-meet (encoding structure) structure a b))
