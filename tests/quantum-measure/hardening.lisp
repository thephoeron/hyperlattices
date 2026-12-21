;;;; tests/quantum-measure/hardening.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/quantum-measure-test)

(defun refusal (thunk)
  "The HYPERLATTICE-ERROR that calling THUNK signals, or NIL."
  (handler-case (progn (funcall thunk) nil)
    (hyperlattice-error (c) c)))

(defun refused-with-p (text thunk)
  "True when THUNK is refused with a HYPERLATTICE-ERROR whose report contains
TEXT."
  (let ((c (refusal thunk)))
    (and c (search text (princ-to-string c)) t)))

(deftest refusals-of-quantum-measures (:suite hardening :claim "Unbounded hyperlattices, unknown readings and bad measures signal HYPERLATTICE-ERROR; non-hyperlattices signal TYPE-ERROR")
  (let ((b2 (boolean-lattice 2))
        (good '((0 . 0) (1 . 4) (2 . 1) (3 . 1))))
    ;; Example 3 of Soltani Lashkenari and Davvaz has no unit.
    (expect (refused-with-p "so it carries no quantum measure"
                            (lambda () (make-quantum-measure-hyperlattice (lashkenari-davvaz-hyperlattice)
                                                                          (constantly 0)))))
    (expect (refused-with-p "so it carries no quantum measure"
                            (lambda () (make-decoherence-hyperlattice (lashkenari-davvaz-hyperlattice)
                                                                      (constantly 0)))))
    (dolist (reading '(:bound :most nil 1))
      (expect-signals hyperlattice-error (make-quantum-measure-hyperlattice b2 good :reading reading))
      (expect-signals hyperlattice-error (quantum-measure-p b2 good :reading reading)))
    (dolist (measure (list '((0 . 0) (1 . 4.0) (2 . 1) (3 . 1)) '((0 . 0) (1 . 4) (3 . 1))
                           '((0 . 0) 7) '((0 . 0) (1 . 4) (2 . 1) (3 . 1) . 4) '((0 . 0) (1 . #C(1 1)) (2 . 1) (3 . 1))))
      (expect-signals hyperlattice-error (make-quantum-measure-hyperlattice b2 measure)))
    (expect-signals hyperlattice-error (make-decoherence-hyperlattice b2 (lambda (x y) (declare (ignore x y)) 0.5)))
    (expect-signals hyperlattice-error (make-decoherence-hyperlattice b2 '(((0 . 0) . 0))))
    (expect-signals type-error (make-quantum-measure-hyperlattice b2 42))
    (expect-signals type-error (quantum-measure-p b2 42))
    (expect-signals type-error (make-decoherence-hyperlattice b2 42))
    (expect-signals type-error (make-quantum-measure-hyperlattice
                                (make-superlattice '(0 1) (lambda (a b) (list (max a b)))
                                                   (lambda (a b) (list (min a b))))
                                '((0 . 0) (1 . 1))))
    (expect-signals type-error (measure-reading b2))
    (expect-signals type-error (decoherence (make-quantum-measure-hyperlattice b2 good) 1 2))
    (expect-signals not-an-element (quantum-measure (make-quantum-measure-hyperlattice b2 good) 4))))

(deftest refusals-of-interference (:suite hardening :claim "INTERFERENCE refuses no elements, the zero, and elements that are not disjoint, naming them")
  (let ((q (make-quantum-measure-hyperlattice (boolean-lattice 2) '((0 . 0) (1 . 4) (2 . 1) (3 . 1)))))
    (expect (refused-with-p "at least one element" (lambda () (interference q))))
    (expect (refused-with-p "is the zero" (lambda () (interference q 0 1))))
    (expect (refused-with-p "not disjoint" (lambda () (interference q 1 3))))
    (expect-signals not-an-element (interference q 1 8))))
