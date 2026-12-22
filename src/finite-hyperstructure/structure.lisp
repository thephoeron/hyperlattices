;;;; finite-hyperstructure/structure.lisp -- the base type: carrier, tables and operations

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/finite-hyperstructure)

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

(defmethod print-object ((structure finite-hyperstructure) stream)
  (print-unreadable-object (structure stream :type t :identity t)
    (if (slot-boundp structure 'elements)
        (format stream "~D element~:P" (length (elements-vector structure)))
        (write-string "uninitialized" stream))))

;;; Carrier access

(declaim (inline %cardinality %ref))

(defun %cardinality (structure)
  "Number of elements in STRUCTURE's carrier, without generic dispatch."
  (length (the simple-vector (elements-vector structure))))

(defmethod cardinality ((structure finite-hyperstructure))
  (%cardinality structure))

(defun %ref (table n i j)
  (svref table (+ (* i n) j)))

(defmethod elements ((structure finite-hyperstructure))
  (coerce (elements-vector structure) 'list))

(defmethod element-p ((structure finite-hyperstructure) object)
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
    (dolist (i (bitset-indices set) (nreverse result))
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
                   :check check
                   initargs)))
      structure)))

(defmethod initialize-instance :after ((structure finite-hyperstructure) &key check)
  "With CHECK, verify every axiom STRUCTURE's class requires, and signal
AXIOM-VIOLATION with witnesses for the first that fails."
  (when check
    (check-axioms structure)))

;;; Operations

(defun %extend (table n a b)
  "Extend a hyperoperation to bitsets: the union of i*j for i in A and j in B."
  (let ((result 0))
    (dolist (i (bitset-indices a) result)
      (dolist (j (bitset-indices b))
        (setf result (logior result (%ref table n i j)))))))

(defun %op (structure table a b)
  (%ref table (%cardinality structure)
        (element-index structure a) (element-index structure b)))

(defmethod join-set ((structure finite-hyperstructure) a b)
  (bitset-elements structure (%op structure (join-table structure) a b)))

(defmethod meet-set ((structure finite-hyperstructure) a b)
  (bitset-elements structure (%op structure (meet-table structure) a b)))

(defmethod in-join-p ((structure finite-hyperstructure) z x y)
  "Read one bit of the join table."
  (logbitp (element-index structure z) (%op structure (join-table structure) x y)))

(defmethod equal-elements-p ((structure finite-hyperstructure) x y)
  "Compare the indices, which go by the test of the carrier."
  (= (element-index structure x) (element-index structure y)))

(defun %single (structure table name a b)
  (let ((set (%op structure table a b)))
    (if (singleton-bitset-p set)
        (index-element structure (singleton-index set))
        (error 'not-single-valued :operation name :arguments (list a b)
                                  :result (bitset-elements structure set)))))

(defmethod join ((structure finite-hyperstructure) a b)
  (%single structure (join-table structure) "join" a b))

(defmethod meet ((structure finite-hyperstructure) a b)
  (%single structure (meet-table structure) "meet" a b))

(defmethod join-sets ((structure finite-hyperstructure) as bs)
  (bitset-elements structure
                   (%extend (join-table structure) (%cardinality structure)
                            (elements-bitset structure as)
                            (elements-bitset structure bs))))

(defmethod meet-sets ((structure finite-hyperstructure) as bs)
  (bitset-elements structure
                   (%extend (meet-table structure) (%cardinality structure)
                            (elements-bitset structure as)
                            (elements-bitset structure bs))))

;;; Display

(defmethod print-tables ((structure finite-hyperstructure) &optional (stream *standard-output*))
  (let* ((n (%cardinality structure))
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

;;; Index-level helpers for single-valued tables, shared by the lattice and
;;; probabilistic lattice types.

(declaim (inline %join %meet))

(defun %join (structure i j)
  "Index of the only element of the join of the elements with indices I and J."
  (singleton-index (%ref (join-table structure) (%cardinality structure) i j)))

(defun %meet (structure i j)
  "Index of the only element of the meet of the elements with indices I and J."
  (singleton-index (%ref (meet-table structure) (%cardinality structure) i j)))

(defun %zero (structure)
  (element-index structure (bottom structure)))

(defun %unit (structure)
  (element-index structure (top structure)))

(defun %index-elements (structure &rest indices)
  "The elements with INDICES, as a list."
  (mapcar (lambda (i) (index-element structure i)) indices))

(defun %greatest (structure predicate)
  "The index of the greatest element satisfying PREDICATE (a function of an
index), or NIL when the elements satisfying it have no greatest one. In a
lattice the greatest one, when there is one, is the join of them all, so it
is enough to form that join and test it."
  (let ((join nil))
    (dotimes (i (%cardinality structure))
      (when (funcall predicate i)
        (setf join (if join (%join structure join i) i))))
    (and join (funcall predicate join) join)))

;;; Products. The type packages add a method for each class, so the product
;;; of two factors is made by the method for the most specific class they
;;; share. This method catches everything else.

(defmethod direct-product (first second &key check)
  (declare (ignore check))
  (hl-error "No direct product is defined for ~S and ~S." first second))

(defun %direct-product (class first second check)
  "The direct product of FIRST and SECOND as an instance of CLASS."
  (labels ((pairs (xs ys)
             (mapcan (lambda (x) (mapcar (lambda (y) (cons x y)) ys)) xs))
           (componentwise (operation)
             (lambda (p q)
               (pairs (funcall operation first (car p) (car q))
                      (funcall operation second (cdr p) (cdr q))))))
    (%make class
           (pairs (elements first) (elements second))
           (componentwise #'join-set) t
           (componentwise #'meet-set) t
           :test (if (or (eq (carrier-test first) 'equalp)
                         (eq (carrier-test second) 'equalp))
                     'equalp
                     'equal)
           :check check)))
