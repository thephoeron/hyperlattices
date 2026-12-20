;;;; finite-hyperstructure/properties.lisp -- complements, distributivity, substructures, ideals, congruences

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; Definitions follow Soltani Lashkenari and Davvaz (2017) and the papers
;;;; they cite. Predicates that can fail return a second value: the witnesses.

(in-package #:hyperlattices/finite-hyperstructure)

(defmethod complements ((structure finite-hyperstructure) x)
  (multiple-value-bind (zero has-zero) (bottom structure)
    (multiple-value-bind (unit has-unit) (top structure)
      (unless (and has-zero has-unit)
        (hl-error "~S is not bounded, so complements are undefined." structure))
      (let ((n (%cardinality structure))
            (i (element-index structure x))
            (z (element-index structure zero))
            (u (element-index structure unit)))
        (loop for j below n
              when (and (logbitp u (%ref (join-table structure) n i j))
                        (logbitp z (%ref (meet-table structure) n i j)))
                collect (index-element structure j))))))

(defmethod complemented-p ((structure finite-hyperstructure))
  (and (bounded-p structure)
       (every (lambda (x) (complements structure x)) (elements structure))))

(defun %identity-holds (structure lhs rhs)
  "Compare the bitset functions LHS and RHS of (I J K) over all triples."
  (let ((n (%cardinality structure)))
    (dotimes (i n (values t nil))
      (dotimes (j n)
        (dotimes (k n)
          (unless (= (funcall lhs i j k) (funcall rhs i j k))
            (return-from %identity-holds
              (values nil (list (index-element structure i)
                                (index-element structure j)
                                (index-element structure k))))))))))

(defmethod distributive-p ((structure finite-hyperstructure))
  (let ((n (%cardinality structure))
        (jt (join-table structure))
        (mt (meet-table structure)))
    (%identity-holds structure
                     (lambda (x y z) (%extend mt n (bit-singleton x) (%ref jt n y z)))
                     (lambda (x y z) (%extend jt n (%ref mt n x y) (%ref mt n x z))))))

(defmethod s-distributive-p ((structure finite-hyperstructure))
  (let ((n (%cardinality structure))
        (jt (join-table structure))
        (mt (meet-table structure)))
    (%identity-holds structure
                     (lambda (x y z) (%extend jt n (bit-singleton x) (%ref mt n y z)))
                     (lambda (x y z) (%extend mt n (%ref jt n x y) (%ref jt n x z))))))

(defun %closed-under-p (structure table set)
  (let ((n (%cardinality structure)))
    (dolist (i (bitset-indices set) t)
      (dolist (j (bitset-indices set))
        (unless (bitset-subset-p (%ref table n i j) set)
          (return-from %closed-under-p nil))))))

(defun %down-closed-p (structure set)
  (let ((n (%cardinality structure)))
    (dolist (j (bitset-indices set) t)
      (dotimes (i n)
        (when (and (%leq structure i j) (not (logbitp i set)))
          (return-from %down-closed-p nil))))))

(defun %up-closed-p (structure set)
  (let ((n (%cardinality structure)))
    (dolist (i (bitset-indices set) t)
      (dotimes (j n)
        (when (and (%leq structure i j) (not (logbitp j set)))
          (return-from %up-closed-p nil))))))

(defmethod subhyperlattice-p ((structure finite-hyperstructure) subset)
  (let ((set (elements-bitset structure subset)))
    (and (plusp set)
         (%closed-under-p structure (join-table structure) set)
         (%closed-under-p structure (meet-table structure) set))))

(defmethod ideal-p ((structure finite-hyperstructure) subset)
  (let ((set (elements-bitset structure subset)))
    (and (plusp set)
         (%closed-under-p structure (join-table structure) set)
         (%down-closed-p structure set))))

(defmethod filter-p ((structure finite-hyperstructure) subset)
  (let ((set (elements-bitset structure subset)))
    (and (plusp set)
         (%closed-under-p structure (meet-table structure) set)
         (%up-closed-p structure set))))

(defmethod prime-ideal-p ((structure finite-hyperstructure) subset)
  (let ((set (elements-bitset structure subset))
        (n (%cardinality structure)))
    (and (ideal-p structure subset)
         (/= set (1- (ash 1 n)))
         (dotimes (i n t)
           (dotimes (j n)
             (when (and (plusp (logand set (%ref (meet-table structure) n i j)))
                        (not (logbitp i set))
                        (not (logbitp j set)))
               (return-from prime-ideal-p nil)))))))

(defmethod congruence-p ((structure finite-hyperstructure) classes)
  (let* ((n (%cardinality structure))
         (class-ids (make-array n :initial-element nil)))
    (loop for class in classes
          for c from 0
          do (dolist (x class)
               (let ((i (element-index structure x)))
                 (when (svref class-ids i)
                   (hl-error "~S appears in more than one class." x))
                 (setf (svref class-ids i) c))))
    (dotimes (i n)
      (unless (svref class-ids i)
        (hl-error "~S is in no class." (index-element structure i))))
    (flet ((classes-of (set)
             (let ((result 0))
               (dolist (k (bitset-indices set) result)
                 (setf result (logior result (bit-singleton (svref class-ids k))))))))
      (dotimes (i n (values t nil))
        (dotimes (j n)
          (when (and (< i j) (= (svref class-ids i) (svref class-ids j)))
            (dotimes (k n)
              (unless (and (= (classes-of (%ref (join-table structure) n i k))
                              (classes-of (%ref (join-table structure) n j k)))
                           (= (classes-of (%ref (meet-table structure) n i k))
                              (classes-of (%ref (meet-table structure) n j k))))
                (return-from congruence-p
                  (values nil (list (index-element structure i)
                                    (index-element structure j)
                                    (index-element structure k))))))))))))
