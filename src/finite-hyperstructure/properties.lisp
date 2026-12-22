;;;; finite-hyperstructure/properties.lisp -- complements, distributivity, substructures, ideals, congruences

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; Definitions follow Soltani Lashkenari and Davvaz (2017) and the papers
;;;; they cite. Predicates that can fail return a second value: the witnesses.

(in-package #:hyperlattices/finite-hyperstructure)

(defmethod complements ((structure hyperstructure) x)
  (multiple-value-bind (zero has-zero) (bottom structure)
    (multiple-value-bind (unit has-unit) (top structure)
      (unless (and has-zero has-unit)
        (hl-error "~S is not bounded, so complements are undefined." structure))
      (let ((n (%cardinality structure))
            (i (element-index structure x))
            (z (element-index structure zero))
            (u (element-index structure unit)))
        (loop for j below n
              when (and (operation-member-p (join-operation structure) u i j)
                        (operation-member-p (meet-operation structure) z i j))
                collect (index-element structure j))))))

(defmethod complemented-p ((structure hyperstructure))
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

(defmethod distributive-p ((structure hyperstructure))
  (let* ((n (%cardinality structure))
         (joins (%stored (join-operation structure) n))
         (meets (%stored (meet-operation structure) n)))
    (%identity-holds structure
                     (lambda (x y z) (%extend meets (bit-singleton x) (operation-set joins y z)))
                     (lambda (x y z)
                       (%extend joins (operation-set meets x y) (operation-set meets x z))))))

(defmethod s-distributive-p ((structure hyperstructure))
  (let* ((n (%cardinality structure))
         (joins (%stored (join-operation structure) n))
         (meets (%stored (meet-operation structure) n)))
    (%identity-holds structure
                     (lambda (x y z) (%extend joins (bit-singleton x) (operation-set meets y z)))
                     (lambda (x y z)
                       (%extend meets (operation-set joins x y) (operation-set joins x z))))))

(defun %closed-under-p (operation set)
  "True when OPERATION takes any two members of the bitset SET into SET."
  (dolist (i (bitset-indices set) t)
    (dolist (j (bitset-indices set))
      (unless (bitset-subset-p (operation-set operation i j) set)
        (return-from %closed-under-p nil)))))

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

(defmethod subhyperlattice-p ((structure hyperstructure) subset)
  (let ((set (elements-bitset structure subset)))
    (and (plusp set)
         (%closed-under-p (join-operation structure) set)
         (%closed-under-p (meet-operation structure) set))))

(defmethod ideal-p ((structure hyperstructure) subset)
  (let ((set (elements-bitset structure subset)))
    (and (plusp set)
         (%closed-under-p (join-operation structure) set)
         (%down-closed-p structure set))))

(defmethod filter-p ((structure hyperstructure) subset)
  (let ((set (elements-bitset structure subset)))
    (and (plusp set)
         (%closed-under-p (meet-operation structure) set)
         (%up-closed-p structure set))))

(defmethod prime-ideal-p ((structure hyperstructure) subset)
  (let ((set (elements-bitset structure subset))
        (n (%cardinality structure)))
    (and (ideal-p structure subset)
         (/= set (1- (ash 1 n)))
         (dotimes (i n t)
           (dotimes (j n)
             (when (and (plusp (logand set (operation-set (meet-operation structure) i j)))
                        (not (logbitp i set))
                        (not (logbitp j set)))
               (return-from prime-ideal-p nil)))))))

(defmethod congruence-p ((structure hyperstructure) classes)
  (let* ((n (%cardinality structure))
         (joins (%stored (join-operation structure) n))
         (meets (%stored (meet-operation structure) n))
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
              (unless (and (= (classes-of (operation-set joins i k))
                              (classes-of (operation-set joins j k)))
                           (= (classes-of (operation-set meets i k))
                              (classes-of (operation-set meets j k))))
                (return-from congruence-p
                  (values nil (list (index-element structure i)
                                    (index-element structure j)
                                    (index-element structure k))))))))))))
