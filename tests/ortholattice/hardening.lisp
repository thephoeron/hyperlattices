;;;; tests/ortholattice/hardening.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/ortholattice-test)

(defun refusal (thunk)
  "The HYPERLATTICE-ERROR that calling THUNK signals, or NIL."
  (handler-case (progn (funcall thunk) nil)
    (hyperlattice-error (c) c)))

(defun refused-with-p (text thunk)
  "True when THUNK is refused with a HYPERLATTICE-ERROR whose report contains
TEXT."
  (let ((c (refusal thunk)))
    (and c (search text (princ-to-string c)) t)))

(deftest refusals-of-ortholattices (:suite hardening :claim "A map that misses an element or leaves the lattice signals HYPERLATTICE-ERROR, and something that is no map or no ortholattice signals TYPE-ERROR")
  (let ((b1 (boolean-lattice 1)))
    (expect-signals hyperlattice-error (make-ortholattice b1 '((0 . 1))))
    (expect-signals hyperlattice-error (make-ortholattice b1 '((0 . 1) 1)))
    (expect-signals not-an-element (make-ortholattice b1 '((0 . 1) (1 . 7))))
    (expect-signals type-error (make-ortholattice b1 42))
    (expect-signals type-error (make-orthomodular-lattice b1 42))
    (expect-signals type-error (orthocomplement b1 0))
    (expect-signals type-error (blocks (make-ortholattice b1 '((0 . 1) (1 . 0)))))
    (expect-signals not-an-element (orthocomplement (horizontal-lattice 1) 2))
    (let ((unchecked (make-ortholattice (boolean-lattice 2) #'identity :check nil)))
      (expect (not (valid-p unchecked)) "an unchecked ortholattice keeps the map it was given"))))

(deftest refusals-of-pastings (:suite hardening :claim "PASTED-LATTICE names what is wrong with its blocks, and refuses loops of three and four blocks, which paste to no lattice, while a loop of five is accepted")
  (flet ((refused (text &rest blocks)
           (expect (refused-with-p text (lambda () (pasted-lattice blocks)))
                   (format nil "~S is refused with ~S" blocks text))))
    (expect (refused-with-p "non-empty list" (lambda () (pasted-lattice '()))))
    (expect (refused-with-p "non-empty list" (lambda () (pasted-lattice '(a b)))))
    (refused "non-empty list" '(a b . c))
    (refused "at least two atoms" '(a))
    (refused "repeats an atom" '(a b a))
    (refused "can't name an atom" '(:top b c))
    (refused "can't name an atom" '((a) b c))
    (refused "more than one atom" '(a b c) '(a b d))
    (refused "at least three" '(a b) '(b c d))
    (refused "no" '(a b c) '(c d e) '(e f a))
    (refused "no" '(a b c) '(c d e) '(e f g) '(g h a)))
  (let ((loop-of-five (pasted-lattice '((a b c) (c d e) (e f g) (g h i) (i j a)))))
    (expect-equal 22 (cardinality loop-of-five) :description "0, 1, 10 atoms and 10 coatoms")
    (expect-equal 5 (length (blocks loop-of-five)))
    (expect (valid-p loop-of-five)))
  (expect-equal 6 (cardinality (pasted-lattice '((a b) (c d))))
                :description "blocks of two that share nothing make MO2")
  (expect-signals type-error (horizontal-lattice 0)))
