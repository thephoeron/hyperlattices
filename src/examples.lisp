;;;; examples.lisp -- small structures for experiments and tests

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices)

(defun chain-lattice (n)
  "The chain 0 < 1 < ... < N-1."
  (check-type n (integer 1))
  (lattice-from-order (loop for i below n collect i) #'<= :test 'eql))

(defun boolean-lattice (n)
  "The Boolean lattice of subsets of N atoms, with each subset encoded as an
integer whose bits are its atoms. Ordered by inclusion."
  (check-type n (integer 0))
  (make-lattice (loop for i below (ash 1 n) collect i) #'logior #'logand :test 'eql))

(defun diamond-lattice ()
  "M3: a bottom, a top and three pairwise incomparable atoms :A :B :C.
Modular but not distributive."
  (lattice-from-order '(:bottom :a :b :c :top)
                      (lambda (x y) (or (eq x y) (eq x :bottom) (eq y :top)))
                      :test 'eq))

(defun pentagon-lattice ()
  "N5: :BOTTOM < :A < :B < :TOP, and :C incomparable to :A and :B.
Neither modular nor distributive."
  (lattice-from-order '(:bottom :a :b :c :top)
                      (lambda (x y)
                        (or (eq x y) (eq x :bottom) (eq y :top)
                            (and (eq x :a) (eq y :b))))
                      :test 'eq))

(defun lashkenari-davvaz-hyperlattice ()
  "The three-element join hyperlattice of Example 3 in Soltani Lashkenari and
Davvaz (2017), with b join c = {a, b, c}. The extracted text of the paper
shows c meet b = b, contradicting b meet c = a and commutativity; this uses
c meet b = a. The result satisfies the four join-hyperlattice axioms but is
neither strong nor Konstantinidou-Mittas."
  (let ((carrier '(:a :b :c)))
    (make-hyperlattice carrier
                       (operation-from-table carrier '(((:a) (:b)       (:c))
                                                       ((:b) (:b)       (:a :b :c))
                                                       ((:c) (:a :b :c) (:c))))
                       (operation-from-table carrier '((:a :a :a)
                                                       (:a :b :a)
                                                       (:a :a :c)))
                       :test 'eq)))
