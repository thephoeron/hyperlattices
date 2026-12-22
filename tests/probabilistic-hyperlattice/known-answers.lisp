;;;; tests/probabilistic-hyperlattice/known-answers.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/probabilistic-hyperlattice-test)

;;; Fixed examples on the upset hyperlattice of the chain 0 < 1 < 2, where
;;; x join y is every element at or above max(x, y), with the probability
;;; 0, 1/2, 1.  Worked by hand: under (A) the least value of P on x join y
;;; is P(max(x, y)), so the law is the chain's valuation law, which holds.
;;; Under (B), 0 join 0 = {0, 1, 2} asks P(0) + P(0) = P(0) + P(1), which
;;; fails.  (C) asks P(max(x, y)) <= every value above it, which holds.

(defparameter *halves* '((0 . 0) (1 . 1/2) (2 . 1))
  "The probability 0, 1/2, 1 on the chain 0 < 1 < 2.")

(defun upset-chain-3 ()
  "The upset hyperlattice of the chain 0 < 1 < 2."
  (upset-hyperlattice (chain-lattice 3)))

(deftest readings-on-an-upset-chain (:suite known-answers :claim "The three readings on the upset hyperlattice of a 3-chain, as worked by hand")
  (let ((least (make-probabilistic-hyperlattice (upset-chain-3) *halves*))
        (bound (make-probabilistic-hyperlattice (upset-chain-3) *halves* :reading :bound)))
    (expect (typep least 'probabilistic-hyperlattice))
    (expect (not (typep least 'lattice)) "an upset hyperlattice is not a lattice")
    (expect (not (typep least 'probabilistic-lattice)))
    (expect-equal :least (probability-reading least) :description "reading (A) is the default")
    (expect-equal :bound (probability-reading bound))
    (expect (valid-p least))
    (expect (valid-p bound))
    (expect-equal 1/2 (probability least 1))
    (expect-equal '((0 . 0) (1 . 1/2) (2 . 1)) (probabilities least))
    (expect (subsetp '(:meet-single-valued :probability-normalized :probability-strictly-monotone
                       :hyper-valuation)
                     (structure-axioms least)))
    (expect (not (member :join-single-valued (structure-axioms least))))
    (handler-case (progn (make-probabilistic-hyperlattice (upset-chain-3) *halves* :reading :every)
                         (expect nil "reading (B) is refused"))
      (axiom-violation (c)
        (expect-equal :hyper-valuation (axiom-violation-axiom c))
        (expect-equal '(0 0) (axiom-violation-witnesses c))))))

(deftest hyper-valuations (:suite known-answers :claim "HYPER-VALUATION-P asks monotonicity but not strict monotonicity, and names the first axiom that fails")
  (expect-values '(t nil) (hyper-valuation-p (upset-chain-3) *halves*))
  (expect-values '(nil (:hyper-valuation 0 0)) (hyper-valuation-p (upset-chain-3) *halves* :reading :every))
  ;; P(1) = P(2) is monotone, not strictly: a valuation under (A), not a
  ;; probabilistic hyperlattice.
  (let ((flat '((0 . 0) (1 . 1) (2 . 1))))
    (expect-values '(t nil) (hyper-valuation-p (upset-chain-3) flat))
    (expect-signals axiom-violation (make-probabilistic-hyperlattice (upset-chain-3) flat)))
  (expect-values '(nil (:probability-normalized 2))
                 (hyper-valuation-p (upset-chain-3) '((0 . 0) (1 . 1/2) (2 . 2/3))))
  (expect-values '(nil (:probability-monotone 1 2))
                 (hyper-valuation-p (upset-chain-3) '((0 . 0) (1 . 3/2) (2 . 1))
                                    :reading :bound)))

(deftest bound-reading-on-a-lattice (:suite known-answers :claim "On N5 with the height probability, reading (C) holds but the valuation law fails, so HYPER-VALUATION-P says yes and MAKE-PROBABILISTIC-HYPERLATTICE makes a probabilistic hyperlattice and no probabilistic lattice")
  ;; N5 is bottom < a < b < top and bottom < c < top.  Height over 3: a 1/3,
  ;; b 2/3, c 1/3.  At b, c: 2/3 + 1/3 = 0 + 1.  At a, c: 1/3 + 1/3 < 0 + 1,
  ;; so (C) holds and the valuation law fails there.
  (let ((n5 (pentagon-lattice))
        (height '((:bottom . 0) (:a . 1/3) (:b . 2/3) (:c . 1/3) (:top . 1))))
    (expect-values '(t nil) (hyper-valuation-p n5 height :reading :bound))
    (expect (not (hyper-valuation-p n5 height)))
    (let ((p (make-probabilistic-hyperlattice n5 height :reading :bound)))
      (expect-equal 'probabilistic-hyperlattice (type-of p))
      (expect (valid-p p))
      (expect-equal :bound (probability-reading p))
      (expect-equal 1/3 (probability p :c))
      (expect-equal '(:top) (join-set p :a :c)))
    (dolist (reading '(:least :every))
      (expect-signals axiom-violation (make-probabilistic-hyperlattice n5 height :reading reading)))
    (expect-signals axiom-violation (make-probabilistic-lattice n5 height))))

(deftest every-reading-makes-a-lattice (:suite known-answers :claim "A hyperlattice given as sets that satisfies the reading :EVERY makes a probabilistic lattice, with the reading, and without a check it stays a probabilistic hyperlattice")
  (let ((h (make-hyperlattice '(0 1 2) (lambda (x y) (list (max x y))) #'min :test 'eql)))
    (expect-equal 'strong-hyperlattice (type-of h))
    (let ((p (make-probabilistic-hyperlattice h *halves* :reading :every)))
      (expect-equal 'probabilistic-lattice (type-of p))
      (expect-equal :every (probability-reading p))
      (expect (valid-p p))
      (expect-equal 2 (join p 1 2)))
    (expect-equal 'probabilistic-hyperlattice
                  (type-of (make-probabilistic-hyperlattice h *halves* :reading :least)))
    (expect-equal 'probabilistic-hyperlattice
                  (type-of (make-probabilistic-hyperlattice h *halves* :reading :every
                                                                       :check nil)))))

(deftest lattices-make-probabilistic-lattices (:suite known-answers :claim "MAKE-PROBABILISTIC-HYPERLATTICE on a lattice makes a probabilistic lattice, which is a probabilistic hyperlattice")
  (expect (subtypep 'probabilistic-lattice 'probabilistic-hyperlattice))
  (expect (not (subtypep 'probabilistic-hyperlattice 'lattice)))
  (dolist (reading *readings*)
    (let ((p (make-probabilistic-hyperlattice (chain-lattice 3) *halves* :reading reading)))
      (expect (typep p 'probabilistic-lattice))
      (expect-equal reading (probability-reading p))
      (expect (valid-p p))))
  (expect-equal :least (probability-reading (height-probability (diamond-lattice)))
                :description "a probabilistic lattice made otherwise reads (A)")
  (expect-equal '((0 . 0) (1 . 1/2) (2 . 1))
                (probabilities (make-probabilistic-hyperlattice (chain-lattice 3) *halves*))))
