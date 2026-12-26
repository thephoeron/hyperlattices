;;;; tests/encodings/infinite.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/encodings-test)

;;; Structures whose elements can't be listed: an infinite lattice with an encoding
;;; written here, and the projection types. An operation answers for the elements it
;;; is given, by a method or by a theorem, or it refuses with NOT-ENUMERABLE.

(defclass divisibility (structure-encoding) ()
  (:documentation "The integers from 0 up, ordered by divisibility: LCM is the join and GCD the
meet, 1 the zero and 0 the unit. Nothing is stored."))

(defmethod encoded-element-p ((encoding divisibility) structure object)
  "Any integer from 0 up."
  (declare (ignore structure))
  (typep object '(integer 0)))

(defun check-numbers (structure &rest objects)
  "Signal NOT-AN-ELEMENT for the first of OBJECTS that is no element of STRUCTURE."
  (dolist (object objects)
    (unless (element-p structure object)
      (error 'not-an-element :object object :structure structure))))

(defmethod encoded-equal-p ((encoding divisibility) structure x y)
  "The same number."
  (check-numbers structure x y)
  (= x y))

(defmethod encoded-leq ((encoding divisibility) structure x y)
  "X divides Y."
  (check-numbers structure x y)
  (= x (gcd x y)))

(defmethod encoded-in-join-p ((encoding divisibility) structure z x y)
  "Compare with the least common multiple."
  (check-numbers structure z x y)
  (= z (lcm x y)))

(defmethod encoded-join-set ((encoding divisibility) structure x y)
  "The least common multiple."
  (check-numbers structure x y)
  (list (lcm x y)))

(defmethod encoded-meet-set ((encoding divisibility) structure x y)
  "The greatest common divisor."
  (check-numbers structure x y)
  (list (gcd x y)))

(deftest an-infinite-lattice
    (:suite encodings
     :claim "An encoding with six methods makes a LATTICE of all integers from 0 up under divisibility, on which every operation on given elements answers")
  (let ((n (make-instance 'lattice :encoding (make-instance 'divisibility))))
    (expect (typep n 'hyperlattice))
    (expect (typep n 'poset))
    (expect (not (typep n 'finite-hyperstructure)))
    (expect-equal 36 (join n 12 18))
    (expect-equal 6 (meet n 12 18))
    (expect-equal '(36) (join-set n 12 18))
    (expect-equal '(6) (meet-set n 12 18))
    (expect (leq n 4 12))
    (expect (not (leq n 5 12)))
    (expect (lt n 4 0))
    (expect (not (lt n 4 4)))
    (expect (in-join-p n 36 12 18))
    (expect (join-leq n 4 12))
    (expect (equal-elements-p n 7 7))
    (expect (element-p n (expt 10 40)))
    (expect (not (element-p n -1)))
    (expect-signals not-an-element (join n 1/2 3))
    (expect (search "infinite" (prin1-to-string n)))
    (expect-equal (structure-axioms (chain-lattice 2)) (structure-axioms n))
    (expect-signals not-enumerable
      (make-instance 'lattice :encoding (make-instance 'divisibility) :check t))))

(defparameter *of-projections*
  '((:any structure-axioms strong-p konstantinidou-mittas-p bottom top bounded-p height
     meet-lattice element-p orthocomplement orthogonal-p commutes-p meet-set meet leq lt
     join-leq equal-elements-p in-join-p)
    (:lattice distributive-p modular-p boolean-p orthomodular-p superposition-hyperlattice
     join-set join)
    (:state strongly-positive-p probability decoherence conditional-quasiprobability
     mix-states))
  "The generic functions of finite types that answer for projections too: on every
projection type, on those whose join is the span, and on those with a state.")

(defparameter *of-divisibility*
  '(structure-axioms element-p meet-set meet leq lt join-leq equal-elements-p in-join-p
    join-set join)
  "Those that answer for the integers under divisibility.")

(defun answers (structure x y)
  "The functions that give a value for STRUCTURE and its elements X and Y, and the
calls that signal something other than a condition of the library or a
TYPE-ERROR for a class that STRUCTURE is not of."
  (let ((answered '())
        (wrong '()))
    (flet ((ask (names &rest arguments)
             (dolist (name names)
               (handler-case (progn (apply name structure arguments)
                                    (pushnew name answered))
                 (hyperlattice-error () nil)
                 (type-error (condition)
                   (unless (and (eq structure (type-error-datum condition))
                                (not (typep structure (type-error-expected-type condition))))
                     (push (list name condition) wrong)))
                 (error (condition)
                   (push (list name condition) wrong))))))
      (ask *of-a-structure*)
      (ask *of-an-element* x)
      (ask *of-two-elements* x y)
      (ask *of-three-elements* x x y)
      (ask *of-a-subset* (list x))
      (ask *of-a-map* (constantly 1/2))
      (ask *of-a-functional* (constantly 1/2))
      (ask '(join-sets meet-sets) (list x) (list y))
      (ask '(congruence-p) (list (list x)))
      (ask '(print-tables))
      (ask '(homomorphism-p) structure #'identity)
      (ask '(isomorphism isomorphic-p direct-product) structure)
      (ask '(isomorphism isomorphic-p direct-product) (chain-lattice 2))
      (ask '(mix-states) structure 1/2)
      (ask '(make-ortholattice make-orthomodular-lattice make-orthomodular-hyperlattice)
           #'identity)
      (ask '(estimate-state) (list (list (cons x 1))))
      (ask '(born-lattice) *axes* *density*)
      (ask '(representing-density-matrix) *axes*))
    (values answered wrong)))

(deftest what-answers-for-infinite-types
    (:suite encodings
     :claim "On the six projection types and on an infinite lattice, each generic function of finite types answers by a method written for it, or signals a condition of the library")
  (let* ((lattice (make-projection-lattice '(2 2)))
         (hyperlattice (superposition-hyperlattice lattice))
         (state '((1 1 0 0 1)))
         (with-root (list (list 1 1 0 0 (make-root-two-number 1 1))))
         (x (projection-onto lattice '((1 0 0 0))))
         (y (projection-onto lattice '((1 1 0 0) (0 0 1 0)))))
    (flet ((expected (&rest kinds)
             (loop for (kind . names) in *of-projections*
                   when (member kind kinds) append names))
           (compare (structure expected x y)
             (multiple-value-bind (answered wrong) (answers structure x y)
               (expect-equal '() wrong)
               (expect-equal '() (set-exclusive-or answered expected)))))
      (compare lattice (expected :any :lattice) x y)
      (compare hyperlattice (expected :any) x y)
      (compare (make-projection-quantum-hyperlattice lattice state)
               (expected :any :lattice :state) x y)
      (compare (make-projection-quantum-hyperlattice hyperlattice state)
               (expected :any :state) x y)
      (compare (make-projection-quantum-hyperlattice lattice with-root)
               (expected :any :lattice :state) x y)
      (compare (make-projection-quantum-hyperlattice hyperlattice with-root)
               (expected :any :state) x y)
      (compare (make-instance 'lattice :encoding (make-instance 'divisibility))
               *of-divisibility* 4 6))))

(deftest not-enumerable-says-what-it-is
    (:suite encodings
     :claim "NOT-ENUMERABLE is a HYPERLATTICE-ERROR and a TYPE-ERROR, whose datum is the structure and whose expected type is FINITE-HYPERSTRUCTURE, which the structure is not")
  (let ((lattice (make-projection-lattice 2)))
    (expect (typep lattice 'hyperstructure))
    (expect (not (typep lattice 'finite-hyperstructure)))
    (expect (not (typep (make-poset '(0 1) #'<=) 'finite-hyperstructure)))
    (handler-case (progn (elements lattice)
                         (expect nil "ELEMENTS signals"))
      (not-enumerable (condition)
        (expect (typep condition 'hyperlattice-error))
        (expect (typep condition 'type-error))
        (expect (eq lattice (type-error-datum condition)))
        (expect-equal 'finite-hyperstructure (type-error-expected-type condition))
        (expect (search "cannot be listed" (princ-to-string condition)))))))
