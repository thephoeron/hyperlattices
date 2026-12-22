;;;; tests/orthomodular-hyperlattice/models.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/orthomodular-hyperlattice-test)

;;; The tests of orthomodular hyperlattices.  The reference is the postulate
;;; of ROADMAP.md, milestone 1.5.0, checked here on the ortholattice models of
;;; the 1.4.0 tests (elements 0..N-1, zero 0, unit 1, orthocomplement
;;; (LOGXOR I 1)) without the library's tables.  A hyperjoin is a table of bit
;;; masks, indexed by two elements.

(defsuite all :parent hyperlattices-test:all
  :documentation "The tests of orthomodular hyperlattices.")
(defsuite known-answers :parent all
  :documentation "Fixed examples, worked by hand.")
(defsuite roadmap-checks :parent all
  :documentation "The brute-force checks of ROADMAP.md, milestone 1.5.0, on the hyperlattices themselves.")
(defsuite hardening :parent all
  :documentation "Malformed input and refusals.")

(defun orthomodular-models (&optional (max-size 12))
  "The orthomodular models among the ortholattices of 2 to MAX-SIZE elements."
  (remove-if-not #'model-orthomodular-p (small-ortholattices max-size)))

(defun other-models (&optional (max-size 12))
  "The models of 2 to MAX-SIZE elements that are not orthomodular."
  (remove-if #'model-orthomodular-p (small-ortholattices max-size)))

(defun the-model (size &key (automorphisms nil))
  "The first orthomodular model of SIZE elements, with AUTOMORPHISMS of them
when that is given."
  (find-if (lambda (m)
             (and (= size (model-n m))
                  (or (null automorphisms) (= automorphisms (length (automorphisms m))))))
           (orthomodular-models size)))

(defun model-modular-p (m)
  "True when x <= z implies x u (y ^ z) = (x u y) ^ z in the model M."
  (let ((elements (iota (model-n m))))
    (loop for x in elements
          always (loop for z in elements
                       always (or (not (model-leq m x z))
                                  (loop for y in elements
                                        always (= (model-join m x (model-meet m y z))
                                                  (model-meet m (model-join m x y) z))))))))

(defun model-boolean-p (m)
  "True when every two elements of the orthomodular model M commute."
  (let ((elements (iota (model-n m))))
    (loop for x in elements
          always (loop for y in elements always (model-commutes-p m x y)))))

;;; Hyperjoins as tables

(defun mask (elements)
  "The bit mask of the list ELEMENTS."
  (reduce #'logior elements :key (lambda (x) (ash 1 x)) :initial-value 0))

(defun hyperjoin-table (m join)
  "The table of JOIN, a function from two elements of the model M to a list."
  (let* ((n (model-n m))
         (table (make-array (list n n))))
    (dotimes (x n table)
      (dotimes (y n)
        (setf (aref table x y) (mask (funcall join x y)))))))

(defun upset-join (m)
  "The hyperjoin x v y = { z : x u y <= z } of the model M, as a function."
  (lambda (x y)
    (remove-if-not (lambda (z) (model-leq m (model-join m x y) z)) (iota (model-n m)))))

(defun superposition-join (m)
  "Nakano's hyperjoin x v y = { z : x u z = y u z = x u y } of the model M, as a
function."
  (lambda (x y)
    (let ((join (model-join m x y)))
      (remove-if-not (lambda (z)
                       (and (= join (model-join m x z)) (= join (model-join m y z))))
                     (iota (model-n m))))))

(defun table-of-joins (m joins)
  "The table of JOINS, a list of (x y mask) for every pair x <= y as integers."
  (let ((table (make-array (list (model-n m) (model-n m)))))
    (loop for (x y mask) in joins
          do (setf (aref table x y) mask
                   (aref table y x) mask))
    table))

(defun postulate-p (m table)
  "True when TABLE is the hyperjoin of an orthomodular hyperlattice on the meet
and the orthocomplement of the model M: the axioms of a hyperlattice, STRONG,
and x u y in x v y when x <= y', on an orthomodular M."
  (let ((elements (iota (model-n m))))
    (labels ((holds (test)
               (loop for x in elements always (loop for y in elements always (funcall test x y))))
             (extend (set z)
               (reduce #'logior (members set) :key (lambda (w) (aref table w z)) :initial-value 0)))
      (and (model-orthomodular-p m)
           (holds (lambda (x y)
                    (let ((join (aref table x y)))
                      (and (/= 0 join)
                           (= join (aref table y x))
                           ;; x is in x ^ (x v y) and in x v (x ^ y)
                           (some (lambda (z) (= x (model-meet m x z))) (members join))
                           (logbitp x (aref table x (model-meet m x y)))
                           (or (not (logbitp y join)) (model-leq m x y))
                           (or (not (model-orthogonal-p m x y))
                               (logbitp (model-join m x y) join))))))
           ;; (x v y) v z = (y v z) v x, which is associativity as v commutes
           (holds (lambda (x y)
                    (loop for z in elements
                          always (= (extend (aref table x y) z) (extend (aref table y z) x)))))))))

(defun hyperlattice-of (m table &key (check nil))
  "The library's ORTHOMODULAR-HYPERLATTICE on the model M with the hyperjoin
TABLE."
  (make-orthomodular-hyperlattice
   (make-hyperlattice (iota (model-n m))
                      (lambda (x y) (members (aref table x y)))
                      (lambda (x y) (model-meet m x y))
                      :test 'eql :check nil)
   #'model-perp
   :check check))

(defun table-of (hyperlattice)
  "The hyperjoin of HYPERLATTICE, on the elements 0..N-1, as a table."
  (let* ((n (cardinality hyperlattice))
         (table (make-array (list n n))))
    (dotimes (x n table)
      (dotimes (y n)
        (setf (aref table x y) (mask (join-set hyperlattice x y)))))))

;;; A strong hyperlattice on 2^3 that the last condition of the postulate
;;; refuses. The elements are the subsets of three atoms, as the bit masks 0
;;; to 7. It is the smallest table, by the sizes of its joins, that the search
;;; finds among those that every permutation of the atoms preserves.

(defun join-without-the-union (x y)
  "The hyperjoin with 0 v x = {x}, 1 v 1 = L, 1 v x = L without x for x other
than 0 and 1, and for other x and y {0, 1} when they are incomparable, and
{0, 1, y} when x <= y."
  (flet ((leq (x y) (zerop (logandc2 x y))))
    (cond ((= x 0) (list y))
          ((= y 0) (list x))
          ((= x y 7) (iota 8))
          ((= x 7) (remove y (iota 8)))
          ((= y 7) (remove x (iota 8)))
          ((leq x y) (list 0 7 y))
          ((leq y x) (list 0 7 x))
          (t (list 0 7)))))
