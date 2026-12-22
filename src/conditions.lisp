;;;; conditions.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/conditions)

(define-condition hyperlattice-error (error) ()
  (:documentation "Superclass of every error signalled by this library."))

(define-condition hyperlattices/internals:simple-hyperlattice-error (hyperlattice-error simple-error) ())

(defun hyperlattices/internals:hl-error (control &rest arguments)
  (error 'hyperlattices/internals:simple-hyperlattice-error :format-control control
                                    :format-arguments arguments))

(define-condition axiom-violation (hyperlattice-error)
  ((axiom :initarg :axiom :reader axiom-violation-axiom)
   (witnesses :initarg :witnesses :reader axiom-violation-witnesses)
   (structure :initarg :structure :reader axiom-violation-structure))
  (:report (lambda (condition stream)
             (format stream "Axiom ~S (~A) fails for ~{~S~^, ~}."
                     (axiom-violation-axiom condition)
                     (hyperlattices/finite-hyperstructure:axiom-description (axiom-violation-axiom condition))
                     (axiom-violation-witnesses condition))))
  (:documentation "Signalled when a structure fails one of its axioms.
The witnesses are the elements for which the axiom fails."))

(define-condition not-an-element (hyperlattice-error)
  ((object :initarg :object :reader not-an-element-object)
   (structure :initarg :structure :reader not-an-element-structure))
  (:report (lambda (condition stream)
             (format stream "~S is not an element of ~S."
                     (not-an-element-object condition)
                     (not-an-element-structure condition))))
  (:documentation "Signalled when an object that is not in the structure's carrier is passed
where an element is needed. The object is the stranger."))

(define-condition not-single-valued (hyperlattice-error)
  ((operation :initarg :operation :reader not-single-valued-operation)
   (arguments :initarg :arguments :reader not-single-valued-arguments)
   (result :initarg :result :reader not-single-valued-result))
  (:report (lambda (condition stream)
             (format stream "The ~(~A~) of ~{~S~^ and ~} is ~S, not a single element; use ~:@(~A~)-SET for the full result."
                     (not-single-valued-operation condition)
                     (not-single-valued-arguments condition)
                     (not-single-valued-result condition)
                     (not-single-valued-operation condition))))
  (:documentation "Signalled by JOIN or MEET when the result is not exactly one element.
Use JOIN-SET or MEET-SET for the whole result."))

(define-condition infinite-join (not-single-valued) ()
  (:report (lambda (condition stream)
             (format stream "The ~(~A~) of ~{~S~^ and ~} has infinitely many elements; use IN-JOIN-P to test one, or JOIN on the MEET-LATTICE for the span."
                     (not-single-valued-operation condition)
                     (not-single-valued-arguments condition))))
  (:documentation "Signalled by JOIN and JOIN-SET when the join has infinitely many elements.
IN-JOIN-P says of any element whether it is one of them."))

(define-condition not-enumerable (hyperlattice-error type-error) ()
  (:default-initargs :expected-type 'hyperlattices/finite-hyperstructure:finite-hyperstructure)
  (:report (lambda (condition stream)
             (format stream "The elements of ~S cannot be listed, so an operation that goes through them all has no result. The operations on given elements do."
                     (type-error-datum condition))))
  (:documentation "Signalled by an operation that goes through a whole carrier, for a structure
whose elements cannot be listed. It is a TYPE-ERROR too, and its datum is the
structure."))
