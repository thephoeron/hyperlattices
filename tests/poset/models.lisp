;;;; tests/poset/models.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/poset-test)

;;; Preordered sets, posets, generalized lattices and multilattices. The models
;;; read the definitions from a list of pairs (x . y) with x <= y, and use
;;; nothing of the library.

(defsuite all :parent hyperlattices-test:all
  :documentation "Preordered sets, posets, generalized lattices and multilattices.")

(defun below-p (pairs x y)
  "True when (X . Y) is among PAIRS."
  (and (member (cons x y) pairs :test #'equal) t))

(defun strictly-below-p (pairs x y)
  "X <= Y and not Y <= X."
  (and (below-p pairs x y) (not (below-p pairs y x))))

(defun relation (pairs)
  "The predicate with PAIRS."
  (lambda (x y) (below-p pairs x y)))

(defun preorder-p (elements pairs)
  "True when PAIRS is reflexive and transitive on ELEMENTS."
  (and (every (lambda (x) (below-p pairs x x)) elements)
       (loop for (x . y) in pairs
             always (loop for (z . w) in pairs
                          always (or (not (eql y z)) (below-p pairs x w))))))

(defun partial-order-p (elements pairs)
  "True when PAIRS is also antisymmetric."
  (and (preorder-p elements pairs)
       (loop for (x . y) in pairs
             always (or (eql x y) (not (below-p pairs y x))))))

(defun upper-bounds (elements pairs x y)
  "The elements above X and Y."
  (remove-if-not (lambda (z) (and (below-p pairs x z) (below-p pairs y z))) elements))

(defun minimal (elements pairs)
  "The members of ELEMENTS with none strictly below them."
  (remove-if (lambda (x) (some (lambda (y) (strictly-below-p pairs y x)) elements)) elements))

(defun reversed (pairs)
  "The opposite relation."
  (loop for (x . y) in pairs collect (cons y x)))

(defun minimal-upper-bounds (elements pairs x y)
  "The join of X and Y in a multilattice."
  (minimal (upper-bounds elements pairs x y) pairs))

(defun multilattice-p (elements pairs)
  "True when each two elements have a minimal upper and a maximal lower bound."
  (loop for x in elements
        always (loop for y in elements
                     always (and (upper-bounds elements pairs x y)
                                 (upper-bounds elements (reversed pairs) x y)))))

(defun same-set-p (a b)
  "True when A and B have the same members."
  (and (subsetp a b) (subsetp b a)))

(defun relations (n)
  "Every relation on 0 to N-1, as a list of pairs."
  (loop for code below (ash 1 (* n n))
        collect (loop for place below (* n n)
                      when (logbitp place code)
                        collect (multiple-value-bind (x y) (floor place n) (cons x y)))))

(defun iota (n)
  "The list of 0 to N-1."
  (loop for i below n collect i))

(defparameter *crown*
  '(0 a b c d 1)
  "The least multilattice that is no lattice: a and b are both below c and d.")

(defun crown-leq (x y)
  "The order of the crown."
  (or (eql x y) (eql x 0) (eql y 1) (and (member x '(a b)) (member y '(c d)) t)))

(defun partial-orders ()
  "Random partial orders on 1 to 7 points, as the points and the pairs."
  (make-generator
   (lambda (prng)
     (let* ((n (1+ (prng-below prng 7)))
            (pairs (loop for i below n
                         nconc (loop for j from i below n
                                     when (or (= i j) (< (prng-below prng 100) 35))
                                       collect (cons i j)))))
       (loop for new = (loop for (x . y) in pairs
                             nconc (loop for (z . w) in pairs
                                         when (and (= y z) (not (below-p pairs x w)))
                                           collect (cons x w)))
             while new
             do (setf pairs (remove-duplicates (append new pairs) :test #'equal)))
       (list (iota n) pairs)))
   "random partial orders on 1 to 7 points"))
