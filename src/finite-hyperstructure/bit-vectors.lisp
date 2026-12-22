;;;; finite-hyperstructure/bit-vectors.lisp -- finite orders as bits, with their bounds

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; An element x of a finite partial order is known by the join-irreducible
;;;; elements at or below it, and as well by the meet-irreducible ones at or
;;;; above it. An element is join-irreducible here when it is not the least
;;;; upper bound of the elements strictly below it. With the two sets as bits,
;;;;
;;;;   x <= y       the lower bits of x are among those of y
;;;;   x meet y     the element whose lower bits are those that x and y share
;;;;   x join y     the element whose upper bits are those that x and y share
;;;;
;;;; and no element has the shared bits exactly when the bound does not exist
;;;; (P15 of ROADMAP.md). A hash table leads from the bits to the element, so
;;;; nothing is searched, whether or not the order is distributive. In a preorder
;;;; elements each below the other have the same bits, and the bounds are all the
;;;; elements with the shared bits.

(in-package #:hyperlattices/bit-vectors)

;;; Relations as rows: entry I is the bitset of the J with I <= J

(defun %packed-bits (row)
  "The integer whose bit K is entry K of the bit vector ROW."
  (let ((n (length row))
        (sum 0))
    ;; By 60 bits at a time, so that few of the integers on the way are large.
    (loop for start from 0 below n by 60
          do (setf sum (logior sum
                               (ash (let ((part 0))
                                      (loop for k from start below (min n (+ start 60))
                                            unless (zerop (bit row k))
                                              do (setf part (logior part (ash 1 (- k start)))))
                                      part)
                                    start))))
    sum))

(defun %rows (n relation)
  "Simple vector; entry I is the bitset of the J below N with (RELATION I J)."
  (let ((rows (make-array n))
        (row (make-array n :element-type 'bit)))
    (dotimes (i n rows)
      (dotimes (j n)
        (setf (bit row j) (if (funcall relation i j) 1 0)))
      (setf (svref rows i) (%packed-bits row)))))

(defun %relation-rows (vector relation)
  "Row I is the bitset of J with (RELATION x_i x_j)."
  (%rows (length vector) (lambda (i j) (funcall relation (svref vector i) (svref vector j)))))

(defun %transpose-rows (rows)
  "The rows of the opposite relation."
  (%rows (length rows) (lambda (i j) (logbitp i (svref rows j)))))

(defun %row-preorder-witness (up)
  "An index at which the relation with the bitset rows UP is not reflexive, as a
one-element list, or a pair (i j) with i <= j through which it is not
transitive, or NIL."
  (dotimes (i (length up) nil)
    (unless (logbitp i (svref up i))
      (return (list i)))
    (dolist (j (bitset-indices (svref up i)))
      (unless (bitset-subset-p (svref up j) (svref up i))
        (return-from %row-preorder-witness (list i j))))))

;;; Relations on the indices

(defgeneric related-p (relation i j)
  (:documentation "True when the index I is below or equal to J in RELATION."))

(defclass relation-rows ()
  ((rows :initarg :rows :reader upper-rows
         :documentation "Simple vector; entry I is the bitset of the J with I <= J.")
   (joins :initform nil :accessor row-joins
          :documentation "The operation of the least upper bounds, once it has been asked for."))
  (:documentation "Any relation on the indices of a finite carrier. A structure made without a
check keeps its relation so when it is no order."))

(defmethod related-p ((relation relation-rows) i j)
  "Read one bit."
  (logbitp j (svref (upper-rows relation) i)))

;;; Bounds

(defclass bound-operation ()
  ((bits :initarg :bits :reader bound-bits
         :documentation "Simple vector; entry I holds the bits of the element I.")
   (positions :initarg :positions :reader bound-positions
              :documentation "Hash table from bits to an element that has them.")
   (members :initarg :members :reader bound-members
            :documentation "Simple vector; entry I is the bitset of the elements with the bits of I.
NIL in a partial order, where there is only I."))
  (:documentation "The bounds of two elements on one side: the upper ones when the bits are the
upper bits, and otherwise the lower ones. Abstract."))

(declaim (inline %shared-bits %same-bits))

(defun %shared-bits (operation i j)
  "The bits that the elements I and J share."
  (let ((bits (bound-bits operation)))
    (logand (the integer (svref bits i)) (the integer (svref bits j)))))

(defun %same-bits (operation k)
  "The bitset of the elements with the bits of the element K."
  (let ((members (bound-members operation)))
    (if members
        (svref members k)
        (bit-singleton k))))

(defclass least-bounds (bound-operation)
  ((missing :documentation "The first pair of indices with no such bound, or NIL, once asked for."))
  (:documentation "I * J is the set of the bounds nearer than every other: one element in a
partial order that has the bound, and none where there is no such bound."))

(defmethod operation-set ((operation least-bounds) i j)
  "Look the shared bits up."
  (let ((k (gethash (%shared-bits operation i j) (bound-positions operation))))
    (if k
        (%same-bits operation k)
        0)))

(defmethod operation-index ((operation least-bounds) i j)
  "Look the shared bits up."
  (let ((k (gethash (%shared-bits operation i j) (bound-positions operation))))
    (and k
         (or (null (bound-members operation))
             (singleton-bitset-p (%same-bits operation k)))
         k)))

(defmethod operation-member-p ((operation least-bounds) k i j)
  "Compare the bits of K."
  (= (the integer (svref (bound-bits operation) k)) (%shared-bits operation i j)))

(defclass all-bounds (bound-operation) ()
  (:documentation "I * J is the set of all bounds."))

(defmethod operation-set ((operation all-bounds) i j)
  "Collect the elements whose bits are among those shared."
  (let ((shared (%shared-bits operation i j))
        (bits (bound-bits operation))
        (result 0))
    (dotimes (k (length bits) result)
      (when (bitset-subset-p (the integer (svref bits k)) shared)
        (setf result (logior result (bit-singleton k)))))))

(defmethod operation-member-p ((operation all-bounds) k i j)
  "Compare the bits of K."
  (bitset-subset-p (the integer (svref (bound-bits operation) k))
                   (%shared-bits operation i j)))

(defclass nearest-bounds (all-bounds) ()
  (:documentation "In a partial order I * J is the set of the bounds with no other bound nearer:
the minimal upper bounds, or the maximal lower ones."))

(defmethod operation-set ((operation nearest-bounds) i j)
  "Look the shared bits up, and when no element has them take the bounds whose bits
are among those of no other."
  (let ((k (gethash (%shared-bits operation i j) (bound-positions operation)))
        (bits (bound-bits operation)))
    (if k
        (bit-singleton k)
        (let ((bounds (bitset-indices (call-next-method)))
              (result 0))
          (dolist (k bounds result)
            (when (loop for other in bounds
                        never (and (/= k other)
                                   (bitset-subset-p (svref bits k) (svref bits other))))
              (setf result (logior result (bit-singleton k)))))))))

(defmethod operation-member-p ((operation nearest-bounds) k i j)
  "Ask the set."
  (logbitp k (operation-set operation i j)))

;;; Orders

(defclass bit-order ()
  ((lower :initarg :lower :reader lower-bits
          :documentation "Simple vector; entry I holds a bit for each join-irreducible element, set
when that is at or below I.")
   (members :initarg :members :reader order-members
            :documentation "Simple vector; entry I is the bitset of the J with I <= J <= I. NIL in a
partial order, where there is only I.")
   (joins :initarg :joins :reader order-joins
          :documentation "The LEAST-BOUNDS above two elements, on the upper bits.")
   (meets :initarg :meets :reader order-meets
          :documentation "The LEAST-BOUNDS below two elements, on the lower bits."))
  (:documentation "A preorder on the indices of a finite carrier, as bits."))

(defmethod related-p ((order bit-order) i j)
  "Compare the lower bits."
  (let ((lower (lower-bits order)))
    (bitset-subset-p (the integer (svref lower i)) (the integer (svref lower j)))))

(defun partial-order-p (order)
  "True when ORDER is a BIT-ORDER in which only I <= I <= I."
  (and (typep order 'bit-order) (null (order-members order))))

(defun %irreducibles (towards away representatives)
  "The REPRESENTATIVES that are not the nearest bound of those strictly beyond them
in the rows TOWARDS, where AWAY holds the rows of the opposite relation. All rows
hold representatives only."
  (let ((all (loop for i in representatives sum (bit-singleton i))))
    (loop for i in representatives
          for bounds = all
          do (dolist (j (bitset-indices (logandc2 (svref towards i) (bit-singleton i))))
               (setf bounds (logand bounds (svref away j))))
          unless (= bounds (svref away i)) collect i)))

(defun %selected-bits (rows chosen)
  "ROWS with only the places CHOSEN, numbered from 0."
  (let* ((places (coerce chosen 'simple-vector))
         (selected (make-array (length places) :element-type 'bit)))
    (map 'simple-vector
         (lambda (row)
           (dotimes (k (length places) (%packed-bits selected))
             (setf (bit selected k) (if (logbitp (svref places k) row) 1 0))))
         rows)))

(defun %least-bounds (bits members representatives)
  "The LEAST-BOUNDS of BITS and MEMBERS, see BOUND-OPERATION."
  (let ((positions (make-hash-table :size (max 16 (length representatives)))))
    (dolist (i representatives)
      (setf (gethash (svref bits i) positions) i))
    (make-instance 'least-bounds :bits bits :positions positions :members members)))

(defun make-bit-order (up)
  "The BIT-ORDER of the relation with the bitset rows UP, or NIL when it is no
preorder."
  (unless (%row-preorder-witness up)
    (let* ((down (%transpose-rows up))
           (members (map 'simple-vector #'logand up down))
           ;; The first of each set of elements each below the others.
           (representatives (loop for i below (length up)
                                  when (= i (first (bitset-indices (svref members i))))
                                    collect i))
           (partial (= (length representatives) (length up)))
           (kept (loop for i in representatives sum (bit-singleton i))))
      (flet ((restrict (rows)
               (if partial
                   rows
                   (map 'simple-vector (lambda (row) (logand row kept)) rows))))
        (let* ((up (restrict up))
               (down (restrict down))
               (members (if partial nil members))
               (lower (%selected-bits down (%irreducibles down up representatives)))
               (upper (%selected-bits up (%irreducibles up down representatives))))
          (make-instance 'bit-order
                         :lower lower
                         :members members
                         :joins (%least-bounds upper members representatives)
                         :meets (%least-bounds lower members representatives)))))))

(defun %same-side (class operation)
  "An instance of CLASS on the bits of the BOUND-OPERATION OPERATION."
  (make-instance class
                 :bits (bound-bits operation)
                 :positions (bound-positions operation)
                 :members (bound-members operation)))

(defun %relation (up)
  "The BIT-ORDER of the rows UP, or their RELATION-ROWS when they give no preorder."
  (or (make-bit-order up) (make-instance 'relation-rows :rows up)))

(defun missing-bound (operation)
  "The first pair of indices for which the LEAST-BOUNDS OPERATION is empty, as a
list, or NIL. The search is made once."
  (flet ((search-pairs ()
           (let ((n (length (bound-bits operation))))
             (dotimes (i n nil)
               (dotimes (j n)
                 (when (zerop (operation-set operation i j))
                   (return-from search-pairs (list i j))))))))
    (if (slot-boundp operation 'missing)
        (slot-value operation 'missing)
        (setf (slot-value operation 'missing) (search-pairs)))))
