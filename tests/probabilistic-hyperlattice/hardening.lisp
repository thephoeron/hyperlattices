;;;; tests/probabilistic-hyperlattice/hardening.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/probabilistic-hyperlattice-test)

(defun refusal (thunk)
  "The HYPERLATTICE-ERROR that calling THUNK signals, or NIL."
  (handler-case (progn (funcall thunk) nil)
    (hyperlattice-error (c) c)))

(defun refused-as-unbounded-p (thunk)
  "True when THUNK is refused for want of a zero or a unit, rather than by a
later error."
  (let ((c (refusal thunk)))
    (and c (not (typep c 'not-an-element))
         (search "so it carries no probability" (princ-to-string c))
         t)))

(deftest refusals-of-probabilistic-hyperlattices (:suite hardening :claim "Unbounded hyperlattices, unknown readings and bad probabilities signal HYPERLATTICE-ERROR; non-hyperlattices signal TYPE-ERROR")
  (let ((h (upset-chain-3)))
    ;; Example 3 of Soltani Lashkenari and Davvaz has no unit.
    (expect (refused-as-unbounded-p
             (lambda () (make-probabilistic-hyperlattice (lashkenari-davvaz-hyperlattice) (constantly 0)))))
    (expect (refused-as-unbounded-p
             (lambda () (hyper-valuation-p (lashkenari-davvaz-hyperlattice) (constantly 0)))))
    (dolist (reading '(:most :all nil 1))
      (expect-signals hyperlattice-error (make-probabilistic-hyperlattice h *halves* :reading reading))
      (expect-signals hyperlattice-error (hyper-valuation-p h *halves* :reading reading))
      (expect-signals hyperlattice-error
        (make-probabilistic-hyperlattice (chain-lattice 3) *halves* :reading reading)))
    (dolist (probability (list '((0 . 0) (1 . 0.5) (2 . 1)) '((0 . 0) (2 . 1)) '((0 . 0) 7)
                               '((0 . 0) (1 . 1/2) (2 . 1) . 4)))
      (expect-signals hyperlattice-error (make-probabilistic-hyperlattice h probability)))
    (expect-signals type-error (make-probabilistic-hyperlattice h 42))
    (expect-signals type-error (hyper-valuation-p h 42))
    (expect-signals type-error (make-probabilistic-hyperlattice
                                (make-superlattice '(0 1) (lambda (a b) (list (max a b)))
                                                   (lambda (a b) (list (min a b))))
                                *halves*))
    (expect-signals type-error (probability-reading (chain-lattice 2)))
    (expect-signals not-an-element
      (probability (make-probabilistic-hyperlattice h *halves*) 3))))
