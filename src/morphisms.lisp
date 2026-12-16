;;;; morphisms.lisp -- homomorphisms and isomorphisms

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices)

(defun homomorphism-p (source target function &key (mode :strong))
  "True when FUNCTION, mapping elements of SOURCE to elements of TARGET,
preserves both operations.

MODE :STRONG requires f(x join y) = f(x) join f(y) and likewise for meet, with
f applied elementwise to sets. MODE :WEAK requires only inclusion of the left
side in the right. Terminology for hyperlattice morphisms varies between
papers, so both are offered. The second value is a failing pair (x y)."
  (check-type mode (member :strong :weak))
  (let* ((n (cardinality source))
         (m (cardinality target))
         (image (make-array n)))
    (dotimes (i n)
      (setf (svref image i)
            (element-index target (funcall function (index-element source i)))))
    (flet ((image-of (set)
             (let ((result 0))
               (do-bits (k set result)
                 (setf result (logior result (bit-singleton (svref image k))))))))
      (dotimes (i n (values t nil))
        (dotimes (j n)
          (loop for (source-table target-table)
                  in (list (list (join-table source) (join-table target))
                           (list (meet-table source) (meet-table target)))
                for lhs = (image-of (%ref source-table n i j))
                for rhs = (%ref target-table m (svref image i) (svref image j))
                unless (if (eq mode :strong) (= lhs rhs) (bitset-subset-p lhs rhs))
                  do (return-from homomorphism-p
                       (values nil (list (index-element source i)
                                         (index-element source j))))))))))

(defun %signature (structure i)
  "Isomorphism invariants of element I, used to prune the search."
  (let ((n (cardinality structure)))
    (list (loop for j below n count (%leq structure j i))
          (loop for j below n count (%leq structure i j))
          (sort (loop for j below n collect (logcount (%ref (join-table structure) n i j))) #'<)
          (sort (loop for j below n collect (logcount (%ref (meet-table structure) n i j))) #'<))))

(defun isomorphism (source target)
  "An isomorphism from SOURCE to TARGET as an alist (x . f(x)), or NIL.
Backtracking search pruned by invariants; exponential in the worst case, but
quick for the small structures one usually tabulates by hand."
  (let ((n (cardinality source)))
    (unless (= n (cardinality target))
      (return-from isomorphism nil))
    (let ((f (make-array n :initial-element nil))
          (used (make-array n :initial-element nil))
          (signatures-1 (let ((v (make-array n)))
                          (dotimes (i n v) (setf (svref v i) (%signature source i)))))
          (signatures-2 (let ((v (make-array n)))
                          (dotimes (i n v) (setf (svref v i) (%signature target i)))))
          (tables (list (cons (join-table source) (join-table target))
                        (cons (meet-table source) (meet-table target)))))
      (labels ((agrees-p (a b c)
                 ;; c in a*b exactly when f(c) in f(a)*f(b), for both operations.
                 (loop for (t1 . t2) in tables
                       ;; LOGBITP returns a generalized boolean: compare truth values.
                       always (eq (not (logbitp c (%ref t1 n a b)))
                                  (not (logbitp (svref f c)
                                                (%ref t2 n (svref f a) (svref f b)))))))
               (consistent-p (i)
                 ;; Check every triple whose largest index is I, now that
                 ;; indices 0..I are all mapped.
                 (loop for a to i
                       always (loop for b to i
                                    always (loop for c to i
                                                 always (or (/= i (max a b c))
                                                            (agrees-p a b c))))))
               (extend-mapping (i)
                 (if (= i n)
                     t
                     (dotimes (j n nil)
                       (when (and (not (svref used j))
                                  (equal (svref signatures-1 i) (svref signatures-2 j)))
                         (setf (svref f i) j
                               (svref used j) t)
                         (when (and (consistent-p i) (extend-mapping (1+ i)))
                           (return t))
                         (setf (svref f i) nil
                               (svref used j) nil))))))
        (when (extend-mapping 0)
          (loop for i below n
                collect (cons (index-element source i)
                              (index-element target (svref f i)))))))))

(defun isomorphic-p (source target)
  "True when SOURCE and TARGET are isomorphic."
  (and (isomorphism source target) t))
