;;;; core.lisp -- classes, construction, carrier access and the two operations

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices)

;;; Classes
;;;
;;; Every structure stores its carrier as a simple vector and both operations
;;; as row-major N*N tables of bitsets. Single-valued operations are stored as
;;; singleton bitsets, so one set of algorithms serves lattices, hyperlattices
;;; and superlattices alike.

(defclass finite-hyperstructure ()
  ((elements :initarg :elements :reader elements-vector
             :documentation "Simple vector of the carrier; an element's position is its index.")
   (index :initarg :index :reader index-table
          :documentation "Hash table mapping each element to its index.")
   (test :initarg :test :reader carrier-test
         :documentation "Equality test of the carrier: EQ, EQL, EQUAL or EQUALP.")
   (join-table :initarg :join-table :reader join-table
               :documentation "Simple vector; entry I*N+J is the bitset of (I join J).")
   (meet-table :initarg :meet-table :reader meet-table
               :documentation "Simple vector; entry I*N+J is the bitset of (I meet J).")
   (extra-axioms :initarg :extra-axioms :initform '() :reader extra-axioms
                 :documentation "Axioms checked in addition to those the class requires."))
  (:documentation "A finite carrier with two binary hyperoperations, JOIN and MEET.
Abstract: make instances with MAKE-LATTICE, MAKE-HYPERLATTICE, MAKE-SUPERLATTICE,
MAKE-M-HYPERLATTICE or one of the other constructors."))

(defclass superlattice (finite-hyperstructure) ()
  (:documentation "Join and meet are both hyperoperations, each idempotent, commutative and
associative, with absorption stated as membership (Mittas and Konstantinidou, 1989)."))

(defclass hyperlattice (superlattice) ()
  (:documentation "Join hyperlattice: join is a hyperoperation and meet an ordinary operation
(Konstantinidou and Mittas, 1977; restated by Rasouli and Davvaz, 2010)."))

(defclass lattice (hyperlattice) ()
  (:documentation "An ordinary lattice: join and meet are both single-valued."))

(defclass m-hyperlattice (finite-hyperstructure)
  ((preorder-table :initarg :preorder-table :reader preorder-table
                   :documentation "Simple vector; entry I is the bitset of J with I below-or-equal J."))
  (:documentation "Morgado hyperlattice: a preordered set in which x join y is the set of least
upper bounds of {x, y} and x meet y the set of greatest lower bounds, both
required to be non-empty (Morgado, Introducao a Teoria dos Reticulados)."))

(defmethod print-object ((structure finite-hyperstructure) stream)
  (print-unreadable-object (structure stream :type t :identity t)
    (if (slot-boundp structure 'elements)
        (format stream "~D element~:P" (length (elements-vector structure)))
        (write-string "uninitialized" stream))))

;;; Carrier access

(declaim (inline cardinality %ref))

(defun cardinality (structure)
  "Number of elements in STRUCTURE's carrier."
  (length (the simple-vector (elements-vector structure))))

(defun %ref (table n i j)
  (svref table (+ (* i n) j)))

(defun elements (structure)
  "A fresh list of STRUCTURE's elements, in index order."
  (coerce (elements-vector structure) 'list))

(defun element-p (structure object)
  "True when OBJECT is an element of STRUCTURE."
  (nth-value 1 (gethash object (index-table structure))))

(defun element-index (structure object)
  (multiple-value-bind (index found) (gethash object (index-table structure))
    (if found
        index
        (error 'not-an-element :object object :structure structure))))

(defun index-element (structure index)
  (svref (elements-vector structure) index))

(defun bitset-elements (structure set)
  "The elements of the bitset SET, in index order."
  (let ((result '()))
    (do-bits (i set (nreverse result))
      (push (index-element structure i) result))))

(defun elements-bitset (structure objects)
  "The bitset of the list OBJECTS; signals NOT-AN-ELEMENT for a stranger."
  (let ((set 0))
    (dolist (object objects set)
      (setf set (logior set (bit-singleton (element-index structure object)))))))

;;; Construction

(defparameter *carrier-tests* (list 'eq 'eql 'equal 'equalp #'eq #'eql #'equal #'equalp))

(defun proper-list-p (object)
  "True when OBJECT is a proper list: neither dotted nor circular."
  (and (listp object)
       (handler-case (list-length object)
         (type-error () nil))
       t))

(defun %carrier (elements test)
  "Deduplicate ELEMENTS under TEST, keeping first occurrences.
Return the carrier vector and an index hash table."
  (unless (member test *carrier-tests*)
    (hl-error "The carrier test must be EQ, EQL, EQUAL or EQUALP, not ~S." test))
  (unless (or (vectorp elements) (proper-list-p elements))
    (hl-error "The elements must be a proper list or a vector, not ~S." elements))
  ;; Deduplicate through the index table itself: linear time, where
  ;; REMOVE-DUPLICATES would be quadratic.
  (let ((index (make-hash-table :test test :size (max 16 (length elements))))
        (kept '())
        (count 0))
    (map nil (lambda (element)
               (unless (nth-value 1 (gethash element index))
                 (setf (gethash element index) count)
                 (incf count)
                 (push element kept)))
         elements)
    (when (zerop count)
      (hl-error "A hyperstructure needs at least one element."))
    (values (coerce (nreverse kept) 'simple-vector) index)))

(defun %fill-table (vector index function multi-valued-p name)
  "Tabulate FUNCTION over VECTOR x VECTOR as bitsets.
When MULTI-VALUED-P, FUNCTION must return a list of elements; otherwise it
returns one element."
  (let* ((n (length vector))
         (table (make-array (* n n) :initial-element 0)))
    (dotimes (i n table)
      (dotimes (j n)
        (let* ((a (svref vector i))
               (b (svref vector j))
               (result (funcall function a b)))
          (flet ((lookup (x)
                   (multiple-value-bind (k found) (gethash x index)
                     (unless found
                       (hl-error "The ~A of ~S and ~S yields ~S, which is not an element."
                                 name a b x))
                     (bit-singleton k))))
            (setf (svref table (+ (* i n) j))
                  (if multi-valued-p
                      (let ((set 0))
                        (unless (proper-list-p result)
                          (hl-error "The ~A of ~S and ~S must be a list of elements, not ~S."
                                    name a b result))
                        (dolist (x result set)
                          (setf set (logior set (lookup x)))))
                      (lookup result)))))))))

(defun %make (class elements join join-multi-p meet meet-multi-p
              &key (test 'equal) (check t) extra-axioms initargs)
  (unless (proper-list-p extra-axioms)
    (hl-error "EXTRA-AXIOMS must be a list of axiom names, not ~S." extra-axioms))
  (dolist (axiom extra-axioms)
    (axiom-description axiom))  ; signals for an unknown axiom
  (multiple-value-bind (vector index) (%carrier elements test)
    (let ((structure
            (apply #'make-instance class
                   :elements vector
                   :index index
                   :test (if (functionp test)
                             (cond ((eq test #'eq) 'eq)
                                   ((eq test #'eql) 'eql)
                                   ((eq test #'equal) 'equal)
                                   (t 'equalp))
                             test)
                   :join-table (%fill-table vector index join join-multi-p "join")
                   :meet-table (%fill-table vector index meet meet-multi-p "meet")
                   :extra-axioms extra-axioms
                   initargs)))
      (when check
        (check-axioms structure))
      structure)))

(defun make-lattice (elements join meet &key (test 'equal) (check t))
  "Make a LATTICE on ELEMENTS. JOIN and MEET are functions of two elements that
return an element. With CHECK (the default) the lattice axioms are verified
and an AXIOM-VIOLATION is signalled on failure. TEST is the carrier's
equality: EQ, EQL, EQUAL (default) or EQUALP."
  (%make 'lattice elements join nil meet nil :test test :check check))

(defun make-hyperlattice (elements join meet &key (test 'equal) (check t) extra-axioms)
  "Make a join HYPERLATTICE on ELEMENTS. JOIN returns a list of elements, MEET
returns one element. EXTRA-AXIOMS may name :STRONG or :KONSTANTINIDOU-MITTAS to
require those conditions too. See MAKE-LATTICE for TEST and CHECK."
  (%make 'hyperlattice elements join t meet nil
         :test test :check check :extra-axioms extra-axioms))

(defun make-superlattice (elements join meet &key (test 'equal) (check t) extra-axioms)
  "Make a SUPERLATTICE on ELEMENTS. JOIN and MEET both return lists of elements.
See MAKE-LATTICE for TEST and CHECK."
  (%make 'superlattice elements join t meet t
         :test test :check check :extra-axioms extra-axioms))

;;; Operations

(defun %extend (table n a b)
  "Extend a hyperoperation to bitsets: the union of i*j for i in A and j in B."
  (let ((result 0))
    (do-bits (i a result)
      (do-bits (j b)
        (setf result (logior result (%ref table n i j)))))))

(defun %op (structure table a b)
  (%ref table (cardinality structure)
        (element-index structure a) (element-index structure b)))

(defun join-set (structure a b)
  "The list of elements in A join B."
  (bitset-elements structure (%op structure (join-table structure) a b)))

(defun meet-set (structure a b)
  "The list of elements in A meet B."
  (bitset-elements structure (%op structure (meet-table structure) a b)))

(defun %single (structure table name a b)
  (let ((set (%op structure table a b)))
    (if (singleton-bitset-p set)
        (index-element structure (singleton-index set))
        (error 'not-single-valued :operation name :arguments (list a b)
                                  :result (bitset-elements structure set)))))

(defun join (structure a b)
  "The element A join B. Signals NOT-SINGLE-VALUED when the join is a set of
more than one element; use JOIN-SET in that case."
  (%single structure (join-table structure) "join" a b))

(defun meet (structure a b)
  "The element A meet B. Signals NOT-SINGLE-VALUED when the meet is a set of
more than one element; use MEET-SET in that case."
  (%single structure (meet-table structure) "meet" a b))

(defun join-sets (structure as bs)
  "The join of the lists of elements AS and BS: the union of a join b over them."
  (bitset-elements structure
                   (%extend (join-table structure) (cardinality structure)
                            (elements-bitset structure as)
                            (elements-bitset structure bs))))

(defun meet-sets (structure as bs)
  "The meet of the lists of elements AS and BS: the union of a meet b over them."
  (bitset-elements structure
                   (%extend (meet-table structure) (cardinality structure)
                            (elements-bitset structure as)
                            (elements-bitset structure bs))))

;;; Display

(defun print-tables (structure &optional (stream *standard-output*))
  "Print STRUCTURE's join and meet tables. Sets print as {a,b}."
  (let* ((n (cardinality structure))
         (cell (lambda (set)
                 (if (singleton-bitset-p set)
                     (princ-to-string (index-element structure (singleton-index set)))
                     (format nil "{~{~A~^,~}}" (bitset-elements structure set)))))
         (width (max (loop for x across (elements-vector structure)
                           maximize (length (princ-to-string x)))
                     (loop for table in (list (join-table structure) (meet-table structure))
                           maximize (loop for set across table
                                          maximize (length (funcall cell set)))))))
    (loop for (name table) in (list (list "join" (join-table structure))
                                    (list "meet" (meet-table structure)))
          do (format stream "~&~vA |" width name)
             (loop for x across (elements-vector structure)
                   do (format stream " ~vA" width x))
             (format stream "~%~A~%" (make-string (+ width 2 (* n (1+ width))) :initial-element #\-))
             (dotimes (i n)
               (format stream "~vA |" width (index-element structure i))
               (dotimes (j n)
                 (format stream " ~vA" width (funcall cell (%ref table n i j))))
               (terpri stream))
             (terpri stream)))
  structure)
