;;;; finite-hyperstructure/tables.lisp -- operations from tables, relations as bitsets

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/finite-hyperstructure)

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
      (dolist (j (bitset-indices (svref rows i)))
        (setf (svref result j) (logior (svref result j) (bit-singleton i)))))))

(defun %check-partial-order (vector up)
  (let ((n (length vector)))
    (dotimes (i n)
      (unless (logbitp i (svref up i))
        (hl-error "The order is not reflexive at ~S." (svref vector i)))
      (dolist (j (bitset-indices (svref up i)))
        (when (and (/= i j) (logbitp i (svref up j)))
          (hl-error "The order is not antisymmetric: ~S <= ~S <= ~S."
                    (svref vector i) (svref vector j) (svref vector i)))
        (unless (bitset-subset-p (svref up j) (svref up i))
          (hl-error "The order is not transitive through ~S <= ~S."
                    (svref vector i) (svref vector j)))))))

