;;;; order.lisp -- the induced order, bounds, chains and antichains

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; The order is x <= y iff x is in (x meet y). For hyperlattices this is
;;;; x meet y = x, a partial order because (L, meet) is a semilattice. For an
;;;; m-hyperlattice it recovers the given preorder (Morgado). For a general
;;;; superlattice it need not be a partial order; the chain and antichain
;;;; functions assume it is.

(in-package #:hyperlattices)

(declaim (inline %leq %lt))

(defun %leq (structure i j)
  (logbitp i (%ref (meet-table structure) (cardinality structure) i j)))

(defun %lt (structure i j)
  (and (%leq structure i j) (not (%leq structure j i))))

(defun leq (structure a b)
  "True when A <= B, i.e. A is in A meet B."
  (%leq structure (element-index structure a) (element-index structure b)))

(defun lt (structure a b)
  "True when A <= B and not B <= A."
  (%lt structure (element-index structure a) (element-index structure b)))

(defun join-leq (structure a b)
  "True when B is in A join B: the order read from the join side. It agrees
with LEQ on lattices; STRONG-P holds when it implies LEQ."
  (logbitp (element-index structure b)
           (%op structure (join-table structure) a b)))

(defun covers (structure)
  "List of (A . B) such that B covers A: A < B with nothing strictly between."
  (let ((n (cardinality structure))
        (result '()))
    (dotimes (i n (nreverse result))
      (dotimes (j n)
        (when (and (%lt structure i j)
                   (loop for k below n
                         never (and (%lt structure i k) (%lt structure k j))))
          (push (cons (index-element structure i) (index-element structure j))
                result))))))

(defun %extremum (structure least-p)
  (let ((n (cardinality structure)))
    (loop for i below n
          when (loop for j below n
                     always (if least-p (%leq structure i j) (%leq structure j i)))
            return (values (index-element structure i) t)
          finally (return (values nil nil)))))

(defun bottom (structure)
  "The least element (zero) and T, or NIL and NIL when there is none."
  (%extremum structure t))

(defun top (structure)
  "The greatest element (unit) and T, or NIL and NIL when there is none."
  (%extremum structure nil))

(defun bounded-p (structure)
  "True when STRUCTURE has both a zero and a unit."
  (and (nth-value 1 (bottom structure)) (nth-value 1 (top structure)) t))

(defun principal-ideal (structure a)
  "The elements below A (the down-set of A)."
  (let ((i (element-index structure a)))
    (loop for j below (cardinality structure)
          when (%leq structure j i) collect (index-element structure j))))

(defun principal-filter (structure a)
  "The elements above A (the up-set of A)."
  (let ((i (element-index structure a)))
    (loop for j below (cardinality structure)
          when (%leq structure i j) collect (index-element structure j))))

;;; Chains

(defun longest-chain (structure)
  "A longest chain, listed from the bottom up."
  (let* ((n (cardinality structure))
         ;; Sorting by the number of elements strictly below is a linear
         ;; extension: x < y implies x has strictly fewer elements below it.
         (below (make-array n))
         (best (make-array n :initial-element 1))
         (previous (make-array n :initial-element nil)))
    (dotimes (i n)
      (setf (svref below i) (loop for j below n count (%lt structure j i))))
    (let ((order (sort (loop for i below n collect i) #'< :key (lambda (i) (svref below i)))))
      (dolist (i order)
        (dolist (j order)
          (when (and (%lt structure j i)
                     (> (1+ (svref best j)) (svref best i)))
            (setf (svref best i) (1+ (svref best j))
                  (svref previous i) j))))
      (let ((end (reduce (lambda (a b) (if (>= (svref best a) (svref best b)) a b))
                         order)))
        (loop for i = end then (svref previous i)
              while i
              collect (index-element structure i) into chain
              finally (return (nreverse chain)))))))

(defun height (structure)
  "The length of a longest chain, counted as its number of elements minus one
(Graetzer's convention)."
  (1- (length (longest-chain structure))))

;;; Antichains, by Dilworth's theorem through a maximum bipartite matching

(defun %strict-successors (structure)
  (let* ((n (cardinality structure))
         (successors (make-array n :initial-element '())))
    (dotimes (i n successors)
      (dotimes (j n)
        (when (%lt structure i j)
          (push j (svref successors i)))))))

(defun %maximum-matching (n successors)
  "Kuhn's augmenting-path matching on the comparability graph. Return the
vectors MATCH-LEFT (left i -> right j) and MATCH-RIGHT (right j -> left i)."
  (let ((match-left (make-array n :initial-element nil))
        (match-right (make-array n :initial-element nil)))
    (labels ((augment (i seen)
               (dolist (j (svref successors i) nil)
                 (unless (svref seen j)
                   (setf (svref seen j) t)
                   (when (or (null (svref match-right j))
                             (augment (svref match-right j) seen))
                     (setf (svref match-right j) i
                           (svref match-left i) j)
                     (return t))))))
      (dotimes (i n)
        (augment i (make-array n :initial-element nil))))
    (values match-left match-right)))

(defun maximum-antichain (structure)
  "An antichain of maximum size. Uses Konig's theorem on a maximum matching of
the comparability graph, so it runs in polynomial time."
  (let* ((n (cardinality structure))
         (successors (%strict-successors structure)))
    (multiple-value-bind (match-left match-right) (%maximum-matching n successors)
      (let ((left-reached (make-array n :initial-element nil))
            (right-reached (make-array n :initial-element nil)))
        ;; Alternating search from unmatched left vertices. Each left vertex
        ;; is visited at most once: an unmatched one only from the loop below,
        ;; a matched one only through its own partner on the right, which is
        ;; marked reached first. So VISIT needs no guard of its own.
        (labels ((visit (i)
                   (setf (svref left-reached i) t)
                   (dolist (j (svref successors i))
                     (unless (or (svref right-reached j)
                                 (eql (svref match-left i) j))
                       (setf (svref right-reached j) t)
                       (let ((k (svref match-right j)))
                         (when k (visit k)))))))
          (dotimes (i n)
            (unless (svref match-left i) (visit i))))
        ;; Elements outside the minimum vertex cover on both sides.
        (loop for i below n
              when (and (svref left-reached i) (not (svref right-reached i)))
                collect (index-element structure i))))))

(defun width (structure)
  "The size of a largest antichain."
  (length (maximum-antichain structure)))
