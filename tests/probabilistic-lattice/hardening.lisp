;;;; tests/probabilistic-lattice/hardening.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/probabilistic-lattice-test)

;;; Malformed input must end in a HYPERLATTICE-ERROR, or a TYPE-ERROR for an
;;; argument of the wrong type, never in a crash elsewhere or a silent wrong
;;; answer.  Every condition's report must print.

(defparameter +strangers+ (list :nonsense "string" 1.5 '(1 . 2) #(9) -1 nil))

(defun reports-p (condition)
  "True when CONDITION's report prints as a non-empty string."
  (plusp (length (princ-to-string condition))))

(deftest strangers-are-not-elements
    (:suite hardening :claim "Every function that takes an element signals NOT-AN-ELEMENT for an object outside the carrier")
  (let* ((b2 (boolean-lattice 2))
         (p (height-probability b2)))
    (dolist (s +strangers+)
      (dolist (call (list (lambda () (pseudocomplement b2 s))
                          (lambda () (heyting-implication b2 s 0))
                          (lambda () (heyting-implication b2 0 s))
                          (lambda () (regular-p b2 s))
                          (lambda () (refutation-join b2 s 0))
                          (lambda () (refutation-join b2 0 s))
                          (lambda () (probability p s))))
        (expect-signals not-an-element (funcall call))))))

(deftest lattices-only
    (:suite hardening :claim "Functions that need a lattice signal TYPE-ERROR for anything else")
  (let ((h (lashkenari-davvaz-hyperlattice)))
    (dolist (call (list (lambda (x) (modular-p x)) (lambda (x) (boolean-p x))
                        (lambda (x) (uniquely-complemented-p x))
                        (lambda (x) (pseudocomplement x :a)) (lambda (x) (pseudocomplemented-p x))
                        (lambda (x) (heyting-implication x :a :a)) (lambda (x) (heyting-p x))
                        (lambda (x) (regular-p x :a)) (lambda (x) (regular-elements x))
                        (lambda (x) (refutation-join x :a :a)) (lambda (x) (refutation-lattice x))
                        (lambda (x) (stone-p x))
                        (lambda (x) (make-probabilistic-lattice x (constantly 0)))
                        (lambda (x) (probability-valuation-p x (constantly 0)))
                        (lambda (x) (height-probability x)) (lambda (x) (l-probabilistic-p x))))
      (expect-signals type-error (funcall call h))
      (expect-signals type-error (funcall call 42))))
  (expect-signals type-error (probability (boolean-lattice 1) 0)
                  :description "PROBABILITY needs a probabilistic lattice")
  (expect-signals type-error (probabilities (boolean-lattice 1)))
  (expect-signals type-error (make-probabilistic-lattice (boolean-lattice 1) 1/2)
                  :description "a probability is a function or an alist")
  (expect-signals type-error (probability-valuation-p (boolean-lattice 1) #(0 1))))

(deftest bad-probabilities
    (:suite hardening :claim "Probabilities that are not rationals, and malformed alists, signal HYPERLATTICE-ERROR")
  (let ((c2 (chain-lattice 2)))
    (dolist (probability (list (lambda (x) (if (zerop x) 0 1.0))
                               (lambda (x) (if (zerop x) 0 :one))
                               (lambda (x) (if (zerop x) 0 #c(1 1)))
                               '((0 . 0))
                               '((0 . 0) . ((1 . 1) . 2))
                               '((0 . 0) 1)
                               '()))
      (dolist (call (list (lambda () (make-probabilistic-lattice c2 probability))
                          (lambda () (probability-valuation-p c2 probability))))
        (handler-case (progn (funcall call) (expect nil "no error was signalled"))
          (hyperlattice-error (c)
            (expect (reports-p c))))))))

(deftest refusals
    (:suite hardening :claim "Undefined pseudocomplements, implications, refutation joins and height probabilities signal HYPERLATTICE-ERROR with a report")
  (dolist (call (list (lambda () (pseudocomplement (diamond-lattice) :a))
                      (lambda () (regular-elements (diamond-lattice)))
                      (lambda () (stone-p (diamond-lattice)))
                      (lambda () (refutation-lattice (diamond-lattice)))
                      (lambda () (heyting-implication (pentagon-lattice) :b :a))
                      (lambda () (refutation-join (pentagon-lattice) :a :c))
                      (lambda () (refutation-join (pentagon-lattice) :c :a))
                      (lambda () (height-probability (pentagon-lattice)))
                      (lambda () (height-probability (chain-lattice 1)))))
    (handler-case (progn (funcall call) (expect nil "no error was signalled"))
      (hyperlattice-error (c)
        (expect (reports-p c)))))
  (handler-case (make-probabilistic-lattice (chain-lattice 2) '((0 . 0) (1 . 1/2)))
    (axiom-violation (c)
      (expect (search "P(0) = 0 and P(1) = 1" (princ-to-string c))
              "the report names the axiom"))))
