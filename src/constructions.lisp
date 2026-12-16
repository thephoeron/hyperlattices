;;;; constructions.lisp -- structures built from orders, lattices and tables

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices)

(defun operation-from-table (elements rows &key (test 'equal))
  "A function of two elements that reads its result from ROWS: the result for
the Ith and Jth elements of ELEMENTS is the Jth entry of the Ith row. Entries
are elements, or lists of elements for a hyperoperation."
  (unless (member test *carrier-tests*)
    (hl-error "The table's test must be EQ, EQL, EQUAL or EQUALP, not ~S." test))
  (unless (proper-list-p elements)
    (hl-error "The table's elements must be a proper list, not ~S." elements))
  (let* ((n (length elements))
         (index (make-hash-table :test test))
         (table (if (and (proper-list-p rows)
                         (= (length rows) n)
                         (every (lambda (row)
                                  (and (or (vectorp row) (proper-list-p row))
                                       (= (length row) n)))
                                rows))
                    (map 'vector (lambda (row) (coerce row 'vector)) rows)
                    (hl-error "The table needs ~D rows of ~D entries each, one per element; got ~S."
                              n n rows))))
    (loop for x in elements
          for i from 0
          unless (nth-value 1 (gethash x index))
            do (setf (gethash x index) i))
    (flet ((position-of (x)
             (or (gethash x index)
                 (hl-error "~S is not among the table's elements ~S." x elements))))
      (lambda (a b)
        (aref (aref table (position-of a)) (position-of b))))))

(defun %relation-rows (vector relation)
  "Row I is the bitset of J with (RELATION x_i x_j)."
  (let* ((n (length vector))
         (rows (make-array n :initial-element 0)))
    (dotimes (i n rows)
      (dotimes (j n)
        (when (funcall relation (svref vector i) (svref vector j))
          (setf (svref rows i) (logior (svref rows i) (bit-singleton j))))))))

(defun %transpose-rows (rows)
  (let* ((n (length rows))
         (result (make-array n :initial-element 0)))
    (dotimes (i n result)
      (do-bits (j (svref rows i))
        (setf (svref result j) (logior (svref result j) (bit-singleton i)))))))

(defun %check-partial-order (vector up)
  (let ((n (length vector)))
    (dotimes (i n)
      (unless (logbitp i (svref up i))
        (hl-error "The order is not reflexive at ~S." (svref vector i)))
      (do-bits (j (svref up i))
        (when (and (/= i j) (logbitp i (svref up j)))
          (hl-error "The order is not antisymmetric: ~S <= ~S <= ~S."
                    (svref vector i) (svref vector j) (svref vector i)))
        (unless (bitset-subset-p (svref up j) (svref up i))
          (hl-error "The order is not transitive through ~S <= ~S."
                    (svref vector i) (svref vector j)))))))

(defun lattice-from-order (elements leq &key (test 'equal) (check t))
  "Make the LATTICE whose order is the partial order LEQ on ELEMENTS. Signals
an error if LEQ is not a partial order or some pair lacks a join or meet."
  (multiple-value-bind (vector index) (%carrier elements test)
    (let* ((up (%relation-rows vector leq))
           (down (%transpose-rows up)))
      (%check-partial-order vector up)
      (flet ((extremal (rows a b what)
               ;; The member of the bounds that lies below (or above) them all.
               (let ((bounds (logand (svref rows (gethash a index))
                                     (svref rows (gethash b index)))))
                 (do-bits (k bounds (hl-error "~S and ~S have no ~A." a b what))
                   (when (bitset-subset-p bounds (svref rows k))
                     (return (svref vector k)))))))
        (make-lattice (coerce vector 'list)
                      (lambda (a b) (extremal up a b "least upper bound"))
                      (lambda (a b) (extremal down a b "greatest lower bound"))
                      :test test :check check)))))

(defun make-m-hyperlattice (elements preorder &key (test 'equal) (check t))
  "Make Morgado's M-HYPERLATTICE from the preorder PREORDER on ELEMENTS:
x join y is the set of least upper bounds of {x, y} and x meet y the set of
greatest lower bounds, where in a preorder there may be several equivalent
ones. CHECK verifies that PREORDER is a preorder and no join or meet is empty."
  (multiple-value-bind (vector index) (%carrier elements test)
    (let* ((up (%relation-rows vector preorder))
           (down (%transpose-rows up)))
      (flet ((extrema (rows a b)
               (let ((bounds (logand (svref rows (gethash a index))
                                     (svref rows (gethash b index))))
                     (result '()))
                 (do-bits (k bounds (nreverse result))
                   (when (bitset-subset-p bounds (svref rows k))
                     (push (svref vector k) result))))))
        (%make 'm-hyperlattice (coerce vector 'list)
               (lambda (a b) (extrema up a b)) t
               (lambda (a b) (extrema down a b)) t
               :test test :check check
               :initargs (list :preorder-table up))))))

(defun upset-hyperlattice (lattice &key (check t))
  "The HYPERLATTICE on LATTICE's elements with a join b = the set of elements
above the lattice join of a and b, and the lattice's own meet. This standard
example is strong and satisfies the Konstantinidou-Mittas axiom, and both are
checked."
  (check-type lattice lattice)
  (make-hyperlattice (elements lattice)
                     (lambda (a b) (principal-filter lattice (join lattice a b)))
                     (lambda (a b) (meet lattice a b))
                     :test (carrier-test lattice)
                     :check check
                     :extra-axioms '(:strong :konstantinidou-mittas)))

(defun direct-product (first second &key (check t))
  "The direct product of FIRST and SECOND, with elements (a . b) and both
operations computed componentwise. The result is a LATTICE, HYPERLATTICE or
SUPERLATTICE according to the most specific class both factors share."
  (let ((class (cond ((and (typep first 'lattice) (typep second 'lattice)) 'lattice)
                     ((and (typep first 'hyperlattice) (typep second 'hyperlattice)) 'hyperlattice)
                     ((and (typep first 'superlattice) (typep second 'superlattice)) 'superlattice)
                     (t (hl-error "No direct product is defined for ~S and ~S." first second)))))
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
             :check check))))
