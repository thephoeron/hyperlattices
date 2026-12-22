;;;; multilattice.lisp -- posets with minimal upper and maximal lower bounds

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; Sources: M. Benado (1955), who introduced multilattices, as B. B. Koguep
;;;; Njionou, L. Kwuida and C. Lele report the definition in "Formal Concepts and
;;;; Residuation on Multilattices", Fundamenta Informaticae 188(4) (2023), read
;;;; as arXiv 2006.07415v3, Definition 2. Benado's paper was not read.

(in-package #:hyperlattices/multilattice)

(defclass multilattice (generalized-lattice) ()
  (:documentation "A poset in which x join y is the set of the minimal upper bounds of x and y,
and x meet y that of their maximal lower bounds. Neither is empty, and every
bound lies beyond one of them. It is associative only when it is a lattice (P14
of ROADMAP.md). Make instances with MAKE-MULTILATTICE."))

(defun %minimal-bounds (towards away i j)
  "The bitset of the bounds of I and J, in the rows TOWARDS, that have no other
bound before them, where AWAY holds the rows of the opposite relation."
  (let ((bounds (logand (svref towards i) (svref towards j)))
        (result 0))
    (dolist (k (bitset-indices bounds) result)
      (when (= (bit-singleton k) (logand bounds (svref away k)))
        (setf result (logior result (bit-singleton k)))))))

(defun %minimal-bounds-witness (structure)
  "A pair whose join is not the set of its minimal upper bounds, or whose meet is
not that of its maximal lower bounds, or NIL."
  (let* ((up (%upper-rows structure))
         (down (%transpose-rows up))
         (joins (join-operation structure))
         (meets (meet-operation structure))
         (n (length up)))
    (dotimes (i n nil)
      (dotimes (j n)
        (unless (and (= (operation-set joins i j) (%minimal-bounds up down i j))
                     (= (operation-set meets i j) (%minimal-bounds down up i j)))
          (return-from %minimal-bounds-witness (list i j)))))))

(setf (gethash :minimal-bounds *axioms*)
      (cons "joins and meets are the sets of minimal upper and of maximal lower bounds"
            #'%minimal-bounds-witness))

(defmethod required-axioms append ((structure multilattice))
  "In a finite poset every bound lies beyond a minimal one. In a lattice :BOUNDS
says the same."
  (if (typep structure 'hyperlattices/m-hyperlattice:m-hyperlattice)
      '()
      '(:minimal-bounds)))

(defun %minimal-bound-operations (poset)
  "The operations of the minimal upper and of the maximal lower bounds in POSET, as
two values. They are kept as sets when, for want of a check, POSET has no partial
order."
  (let ((order (encoded-order (encoding poset))))
    (if (partial-order-p order)
        (nearest-operations order)
        (let* ((up (%upper-rows poset))
               (down (%transpose-rows up))
               (n (length up)))
          (values (%store n (lambda (i j) (%minimal-bounds up down i j)))
                  (%store n (lambda (i j) (%minimal-bounds down up i j))))))))

(defun make-multilattice (elements leq &key (test 'equal) (check t))
  "Make the MULTILATTICE of the partial order LEQ on ELEMENTS, a predicate that is
true of two elements when the first is below or equal to the second. CHECK
verifies that it is a partial order and that no join or meet is empty. See
MAKE-LATTICE for TEST."
  (let ((poset (make-poset elements leq :test test :check check)))
    (multiple-value-bind (joins meets) (%minimal-bound-operations poset)
      (%derive 'multilattice poset (list :joins joins :meets meets) :check check))))

(defmethod direct-product ((first multilattice) (second multilattice) &key (check t))
  "The minimal bounds of two pairs are the pairs of minimal bounds."
  (%direct-product 'multilattice first second check))
