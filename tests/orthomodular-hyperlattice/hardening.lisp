;;;; tests/orthomodular-hyperlattice/hardening.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/orthomodular-hyperlattice-test)

(defun without-a-unit ()
  "A hyperlattice on 0 < a, 0 < b whose meet has no unit, not checked."
  (make-hyperlattice '(0 a b) (lambda (x y) (remove-duplicates (list x y)))
                     (lambda (x y) (if (eql x y) x 0))
                     :check nil))

(deftest refusals-of-hyperlattices (:suite hardening :claim "A meet with no unit, a map that is not to elements, and an element of another structure signal HYPERLATTICE-ERROR; an argument of another type signals TYPE-ERROR")
  (let ((h (upset-hyperlattice (horizontal-lattice 2))))
    (expect (refused-with-p "has no unit"
                            (lambda () (make-orthomodular-hyperlattice (without-a-unit) #'identity))))
    (expect-signals hyperlattice-error (make-orthomodular-hyperlattice h (constantly 7)))
    (expect-signals hyperlattice-error (make-orthomodular-hyperlattice h '((1 . -1))))
    (expect-signals type-error (make-orthomodular-hyperlattice h 42))
    (expect-signals not-an-element (orthocomplement h 7))
    (expect-signals not-an-element (orthogonal-p h 1 7))
    (expect-signals not-an-element (commutes-p h 7 1))
    (expect-signals not-single-valued (join h 1 1))
    (expect-signals type-error (meet-lattice (upset-hyperlattice (boolean-lattice 2))))
    (expect-signals type-error (blocks h))))

(deftest meets-with-no-lattice (:suite hardening :claim "Asking for the lattice of a meet in which two elements have no least upper bound signals HYPERLATTICE-ERROR and names them, also where the meet gives no order")
  ;; 0 < a, b < c, d < 1 with a and b both below c and d.
  (let* ((above '((0 0 a b c d 1) (a a c d 1) (b b c d 1) (c c 1) (d d 1) (1 1)))
         (h (make-orthomodular-hyperlattice
             (make-hyperlattice '(0 a b c d 1) (constantly '(1))
                                (lambda (x y)
                                  (cond ((member y (cdr (assoc x above))) x)
                                        ((member x (cdr (assoc y above))) y)
                                        (t 0)))
                                :check nil)
             '((0 . 1) (a . d) (b . c) (c . b) (d . a) (1 . 0))
             :check nil)))
    (expect (refused-with-p "have no least upper bound" (lambda () (meet-lattice h)))))
  ;; 0 < 2 < 3 < 4 < 1, except that 2 <= 4 fails, so <= isn't transitive.
  (let ((h (make-orthomodular-hyperlattice
            (make-hyperlattice '(0 2 3 4 1) (constantly '(1))
                               (lambda (x y)
                                 (if (subsetp '(2 4) (list x y))
                                     0
                                     (find-if (lambda (z) (member z (list x y))) '(0 2 3 4 1))))
                               :check nil)
            #'identity :check nil)))
    (expect (refused-with-p "2 and 3 have no least upper bound" (lambda () (meet-lattice h))))))

(deftest refusals-of-superpositions (:suite hardening :claim "SUPERPOSITION-HYPERLATTICE refuses a lattice that is not modular, checked or not, and names a triple; N5 and two unrelated blocks of three atoms are such lattices")
  (dolist (l (list (pentagon-lattice) (pasted-lattice '((a b c) (d e f)))))
    (dolist (check '(t nil))
      (expect (refused-with-p "is not modular" (lambda () (superposition-hyperlattice l :check check)))))))
