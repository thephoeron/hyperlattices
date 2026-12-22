;;;; finite-hyperstructure/structure.lisp -- finite carriers: access, construction and operations

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/finite-hyperstructure)

;;; The type

(defun finite-structure-p (object)
  "True when OBJECT is an ENCODED-SET whose elements can be listed."
  (and (typep object 'encoded-set)
       (typep (encoding object) 'finite-encoding)))

(deftype finite-hyperstructure ()
  "A HYPERSTRUCTURE whose elements can be listed. This is a property of the
encoding, so it is a type and not a class: a method specializes on
HYPERSTRUCTURE."
  '(and hyperstructure (satisfies finite-structure-p)))

;;; Carrier access

(defun %finite-encoding (structure)
  "The FINITE-ENCODING of STRUCTURE. Signals NOT-ENUMERABLE when it has another."
  (let ((encoding (encoding structure)))
    (if (typep encoding 'finite-encoding)
        encoding
        (error 'not-enumerable :datum structure))))

(defun elements-vector (structure)
  "Simple vector of the elements of STRUCTURE, in index order."
  (encoded-carrier (%finite-encoding structure)))

(defun index-table (structure)
  "Hash table from each element of STRUCTURE to its index."
  (encoded-index (%finite-encoding structure)))

(defun carrier-test (structure)
  "The equality test of the carrier of STRUCTURE."
  (encoded-test (%finite-encoding structure)))

(defun %cardinality (structure)
  "Number of elements in STRUCTURE's carrier."
  (length (the simple-vector (elements-vector structure))))

(defun orthocomplement-vector (structure)
  "Simple vector; entry I is the index of the orthocomplement of element I."
  (encoded-orthocomplements (%finite-encoding structure)))

(defun values-vector (structure)
  "Simple vector of rationals; entry I is the probability of element I, or its
quantum measure."
  (encoded-values (%finite-encoding structure)))

(defun decoherence-matrix (structure)
  "Simple vector of complex rationals; entry I*N+J is D(i, j). It is computed, for
a loop over every pair."
  (state-entries (encoded-functional (%finite-encoding structure))))

(defun %decoherence (structure i j)
  "D of the elements with indices I and J."
  (state-value (encoded-functional (%finite-encoding structure)) i j))

(declaim (inline %ref))

(defun %ref (table n i j)
  "Entry I, J of the row-major N*N TABLE."
  (svref table (+ (* i n) j)))

(defmethod cardinality ((structure encoded-set))
  "The length of the carrier."
  (%cardinality structure))

(defmethod elements ((structure encoded-set))
  "List the carrier."
  (coerce (elements-vector structure) 'list))

(defmethod encoded-element-p ((encoding finite-encoding) structure object)
  "Look OBJECT up."
  (declare (ignore structure))
  (nth-value 1 (gethash object (encoded-index encoding))))

(defun %index-in (encoding structure object)
  "The index of OBJECT in the FINITE-ENCODING of STRUCTURE. Signals NOT-AN-ELEMENT
for a stranger."
  (multiple-value-bind (index found) (gethash object (encoded-index encoding))
    (if found
        index
        (error 'not-an-element :object object :structure structure))))

(defun element-index (structure object)
  "The index of OBJECT in STRUCTURE. Signals NOT-AN-ELEMENT for a stranger."
  (%index-in (%finite-encoding structure) structure object))

(defun index-element (structure index)
  "The element of STRUCTURE with INDEX."
  (svref (elements-vector structure) index))

(defun bitset-elements (structure set)
  "The elements of the bitset SET, in index order."
  (let ((elements (elements-vector structure)))
    (mapcar (lambda (i) (svref elements i)) (bitset-indices set))))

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

(defun %test-name (test)
  "The name of the equality predicate TEST, a function or its name."
  (cond ((not (functionp test)) test)
        ((eq test #'eq) 'eq)
        ((eq test #'eql) 'eql)
        ((eq test #'equal) 'equal)
        (t 'equalp)))

(defun %index-operation (vector index function multi-valued-p name)
  "The operation on indices of FUNCTION, which takes two members of VECTOR to a
list of elements when MULTI-VALUED-P and to one element otherwise. It is
called once for each pair. NAME is used in error messages."
  (flet ((lookup (x a b)
           (multiple-value-bind (k found) (gethash x index)
             (unless found
               (hl-error "The ~A of ~S and ~S yields ~S, which is not an element." name a b x))
             k)))
    (if multi-valued-p
        (%store (length vector)
                (lambda (i j)
                  (let* ((a (svref vector i))
                         (b (svref vector j))
                         (result (funcall function a b)))
                    (unless (proper-list-p result)
                      (hl-error "The ~A of ~S and ~S must be a list of elements, not ~S."
                                name a b result))
                    (let ((set 0))
                      (dolist (x result set)
                        (setf set (logior set (bit-singleton (lookup x a b)))))))))
        (%store-elements (length vector)
                         (lambda (i j)
                           (let ((a (svref vector i))
                                 (b (svref vector j)))
                             (lookup (funcall function a b) a b)))))))

(defun %meet-relation (meets n multi-valued-p)
  "The relation x <= y when x is in x meet y, on the indices below N. A meet that
gives one element for each pair is kept with bits only when they tell any two
elements apart."
  (let* ((rows (%rows n (lambda (i j) (operation-member-p meets i i j))))
         (order (make-bit-order rows)))
    (if (and order (or multi-valued-p (partial-order-p order)))
        order
        (make-instance 'relation-rows :rows rows))))

(defun %encode (vector index test joins meets multi-valued-p)
  "The FINITE-ENCODING of the carrier VECTOR with its INDEX and TEST and with the
operations JOINS and MEETS, each kept as a rule on the bits of the order when it
is one: the nearest bounds, or the minimal and the maximal ones. MULTI-VALUED-P
says whether a meet may be a set."
  (let* ((n (length vector))
         (order (%meet-relation meets n multi-valued-p)))
    (when (typep order 'bit-order)
      (multiple-value-bind (minimal maximal)
          (if (and multi-valued-p (partial-order-p order))
              (nearest-operations order)
              (values nil nil))
        (setf joins (%recognized joins (remove nil (list (order-joins order) minimal)) n)
              meets (%recognized meets (remove nil (list (order-meets order) maximal)) n))))
    (make-instance 'finite-encoding
                   :carrier vector :index index :test (%test-name test)
                   :order order :joins joins :meets meets)))

(defun %make (class elements join join-multi-p meet meet-multi-p
              &key (test 'equal) (check t) extra-axioms)
  "An instance of CLASS on ELEMENTS with the functions JOIN and MEET, which
return lists of elements when JOIN-MULTI-P and MEET-MULTI-P."
  (unless (proper-list-p extra-axioms)
    (hl-error "EXTRA-AXIOMS must be a list of axiom names, not ~S." extra-axioms))
  (dolist (axiom extra-axioms)
    (axiom-description axiom))  ; signals for an unknown axiom
  (multiple-value-bind (vector index) (%carrier elements test)
    (make-instance class
                   :encoding (%encode vector index test
                                      (%index-operation vector index join join-multi-p "join")
                                      (%index-operation vector index meet meet-multi-p "meet")
                                      meet-multi-p)
                   :extra-axioms extra-axioms
                   :check check)))

(defun %derive (class structure changes &rest initargs)
  "An instance of CLASS with the carrier, the order and the operations of
STRUCTURE but for CHANGES, a list of initargs of FINITE-ENCODING. It has no
orthocomplement, values or functional but those in CHANGES. INITARGS are its
own, and it has the extra axioms of STRUCTURE unless they name others."
  (apply #'make-instance class
         :encoding (apply #'%changed-encoding (encoding structure)
                          (append changes
                                  '(:orthocomplements nil :values nil :functional nil)))
         (append initargs (list :extra-axioms (extra-axioms structure)))))

;;; Operations on elements

(defmethod encoded-equal-p ((encoding finite-encoding) structure x y)
  "Compare the indices, which go by the test of the carrier."
  (= (%index-in encoding structure x) (%index-in encoding structure y)))

(defmethod encoded-leq ((encoding finite-encoding) structure x y)
  "Compare the indices in the order."
  (%below-p encoding (%index-in encoding structure x) (%index-in encoding structure y)))

(defmethod encoded-in-join-p ((encoding finite-encoding) structure z x y)
  "Ask the operation."
  (operation-member-p (encoded-joins encoding) (%index-in encoding structure z)
                      (%index-in encoding structure x) (%index-in encoding structure y)))

(defmethod encoded-join-set ((encoding finite-encoding) structure x y)
  "List the bitset of the operation."
  (bitset-elements structure
                   (operation-set (encoded-joins encoding) (%index-in encoding structure x)
                                  (%index-in encoding structure y))))

(defmethod encoded-meet-set ((encoding finite-encoding) structure x y)
  "List the bitset of the operation."
  (bitset-elements structure
                   (operation-set (encoded-meets encoding) (%index-in encoding structure x)
                                  (%index-in encoding structure y))))

(defmethod encoded-join ((encoding finite-encoding) structure x y)
  "Ask the operation for one index."
  (let ((k (operation-index (encoded-joins encoding) (%index-in encoding structure x)
                            (%index-in encoding structure y))))
    (if k
        (svref (encoded-carrier encoding) k)
        (call-next-method))))

(defmethod encoded-meet ((encoding finite-encoding) structure x y)
  "Ask the operation for one index."
  (let ((k (operation-index (encoded-meets encoding) (%index-in encoding structure x)
                            (%index-in encoding structure y))))
    (if k
        (svref (encoded-carrier encoding) k)
        (call-next-method))))

(defun join-operation (structure)
  "The operation on indices that gives the joins of STRUCTURE."
  (encoded-joins (%finite-encoding structure)))

(defun meet-operation (structure)
  "The operation on indices that gives the meets of STRUCTURE."
  (encoded-meets (%finite-encoding structure)))

(defmethod join-sets ((structure hyperstructure) as bs)
  "Unite the joins."
  (bitset-elements structure
                   (%extend (join-operation structure)
                            (elements-bitset structure as)
                            (elements-bitset structure bs))))

(defmethod meet-sets ((structure hyperstructure) as bs)
  "Unite the meets."
  (bitset-elements structure
                   (%extend (meet-operation structure)
                            (elements-bitset structure as)
                            (elements-bitset structure bs))))

;;; Display

(defmethod print-tables ((structure hyperstructure) &optional (stream *standard-output*))
  "Compute each entry."
  (let* ((n (%cardinality structure))
         (cell (lambda (set)
                 (if (singleton-bitset-p set)
                     (princ-to-string (index-element structure (singleton-index set)))
                     (format nil "{~{~A~^,~}}" (bitset-elements structure set)))))
         (width (max (loop for x across (elements-vector structure)
                           maximize (length (princ-to-string x)))
                     (loop for operation in (list (join-operation structure) (meet-operation structure))
                           maximize (loop for i below n
                                          maximize (loop for j below n
                                                         maximize (length (funcall cell (operation-set operation i j)))))))))
    (loop for (name operation) in (list (list "join" (join-operation structure))
                                        (list "meet" (meet-operation structure)))
          do (format stream "~&~vA |" width name)
             (loop for x across (elements-vector structure)
                   do (format stream " ~vA" width x))
             (format stream "~%~A~%" (make-string (+ width 2 (* n (1+ width))) :initial-element #\-))
             (dotimes (i n)
               (format stream "~vA |" width (index-element structure i))
               (dotimes (j n)
                 (format stream " ~vA" width (funcall cell (operation-set operation i j))))
               (terpri stream))
             (terpri stream)))
  structure)

;;; Index-level helpers, shared by the types with single-valued operations

(declaim (inline %join %meet))

(defun %join (structure i j)
  "Index of the only element of the join of the elements with indices I and J."
  (operation-index (encoded-joins (encoding structure)) i j))

(defun %meet (structure i j)
  "Index of the only element of the meet of the elements with indices I and J."
  (operation-index (encoded-meets (encoding structure)) i j))

(defun %zero (structure)
  "The index of the zero of STRUCTURE."
  (element-index structure (bottom structure)))

(defun %unit (structure)
  "The index of the unit of STRUCTURE."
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

(defun %product-test (first second)
  "The equality of pairs of an element of FIRST and one of SECOND."
  (if (or (eq (carrier-test first) 'equalp)
          (eq (carrier-test second) 'equalp))
      'equalp
      'equal))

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
           :test (%product-test first second)
           :check check)))
