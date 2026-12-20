;;;; lattice/examples.lisp -- small structures for experiments and tests

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/lattice)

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

