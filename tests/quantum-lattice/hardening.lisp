;;;; tests/quantum-lattice/hardening.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/quantum-lattice-test)

(deftest refusals-of-states (:suite hardening :claim "A state that is not a map to rationals signals HYPERLATTICE-ERROR, and something that is no map, or a lattice with no orthocomplement, signals TYPE-ERROR")
  (let ((mo2 (horizontal-lattice 2)))
    (dolist (state (list (constantly 0.5) (constantly #C(0 1)) '((1 . 1/2)) '(1 2)))
      (expect-signals hyperlattice-error (make-quantum-lattice mo2 state)))
    (expect-signals type-error (make-quantum-lattice mo2 42))
    (expect-signals type-error (state-p mo2 42))
    (expect-signals type-error (make-quantum-lattice (boolean-lattice 2) (constantly 0)))
    (expect-signals type-error (find-state (boolean-lattice 2)))
    (expect-signals not-an-element (probability (find-state mo2) 7))
    (expect-signals type-error (decoherence (find-state mo2) 1 2))))

(deftest refusals-of-mixtures (:suite hardening :claim "A weight outside 0 to 1, and states of two lattices, signal HYPERLATTICE-ERROR")
  (let ((s (find-state (horizontal-lattice 2))))
    (dolist (weight '(-1 3/2 0.5 nil))
      (expect-signals hyperlattice-error (mix-states s s weight)))
    (expect (refused-with-p "not states of one lattice"
                            (lambda () (mix-states s (find-state (horizontal-lattice 3)) 1/2))))
    ;; The same elements and order, but 1 is paired with 2.
    (let ((other (make-orthomodular-lattice
                  (horizontal-lattice 2)
                  '((:bottom . :top) (1 . 2) (2 . 1) (-1 . -2) (-2 . -1) (:top . :bottom)))))
      (expect (refused-with-p "not states of one lattice"
                              (lambda () (mix-states s (find-state other) 1/2))))
      ;; The elements of MO3, ordered as the subsets of three atoms.
      (let* ((mo3 (horizontal-lattice 3))
             (subsets '((:bottom . 0) (1 . 1) (-1 . 6) (2 . 2) (-2 . 5) (3 . 4) (-3 . 3) (:top . 7)))
             (cube (make-orthomodular-lattice
                    (lattice-from-order (elements mo3)
                                        (lambda (x y)
                                          (zerop (logandc2 (cdr (assoc x subsets))
                                                           (cdr (assoc y subsets))))))
                    (lambda (x) (orthocomplement mo3 x)))))
        (expect (refused-with-p "not states of one lattice"
                                (lambda () (mix-states (find-state mo3) (find-state cube) 1/2)))))
      ;; As many elements, with other names.
      (expect (refused-with-p "not states of one lattice"
                              (lambda ()
                                (mix-states s (find-state (pasted-lattice '((a b) (c d)))) 1/2)))))))

(deftest refusals-of-contexts (:suite hardening :claim "ESTIMATE-STATE names what is wrong with a context, and refuses a lattice with no state")
  (let ((mo2 (horizontal-lattice 2)))
    (flet ((refused (text &rest contexts)
             (expect (refused-with-p text (lambda () (estimate-state mo2 contexts)))
                     (format nil "~S is refused with ~S" contexts text))))
      (refused "non-empty list")
      (refused "must be an alist" 1)
      (refused "must be an alist" '())
      (refused "must be an alist" '((1 . 1) . 2))
      (refused "must be an alist" '(1 -1))
      (refused "must be an alist" '((1 . 1/2) (-1 . 1/2)))
      (refused "must be an alist" '((1 . -1) (-1 . 1)))
      (refused "can't be an outcome" '((:bottom . 1) (:top . 1)))
      (refused "not orthogonal" '((1 . 1) (2 . 1)))
      (refused "some outcome is missing" '((1 . 1)))
      (refused "has no counts" '((1 . 0) (-1 . 0))))
    (expect-signals not-an-element (estimate-state mo2 '(((7 . 1))))))
  (multiple-value-bind (points lines) (affine-plane-blocks)
    (expect (refused-with-p "has no state"
                            (lambda ()
                              (estimate-state (pasted-lattice (append points lines) :check nil)
                                              (list (mapcar (lambda (a) (cons a 1)) (first points)))))))))

(deftest refusals-of-projectors (:suite hardening :claim "BORN-LATTICE and REPRESENTING-DENSITY-MATRIX name what is wrong with the projectors or the density matrix")
  (let ((mo2 (horizontal-lattice 2))
        (mixed (bloch-matrix 0 0 0)))
    (flet ((refused (text projectors &optional (density mixed))
             (expect (refused-with-p text (lambda () (born-lattice mo2 projectors density)))
                     (format nil "refused with ~S" text)))
           (with (atom matrix)
             (acons atom matrix (remove atom *z-and-x* :key #'car))))
      (refused "No projector is given" (rest *z-and-x*))
      (refused "must be a square array" (with -2 42))
      (refused "must be a square array" (with -2 (vector 1 0)))
      (refused "must be a square array" (with 1 (make-array '(2 1) :initial-element 0)))
      (refused "must be a square array" (with 2 (matrix '((0.5 0.5) (0.5 0.5)))))
      (refused "has size 3" (with 2 (projector-on '(1 1 0))))
      (refused "not a non-zero projector" (with 2 mixed))
      (refused "not a non-zero projector" (with 2 (matrix '((0 0) (0 0)))))
      (refused "not a non-zero projector" (with 2 (matrix '((1 1) (0 0)))))
      (refused "do not sum to the identity" (with 2 (projector-on '(1 2))))
      ;; One basis for both blocks: the atoms 1 and 2 get one projector.
      (refused "not ordered" (axis-projectors '(0 0 1) '(0 0 1)))
      (dolist (density (list 42 (projector-on '(1 1 0)) (matrix '((1 0) (0 1)))
                             (matrix '((1/2 1/2) (0 1/2))) (matrix '((3/2 0) (0 -1/2)))))
        (refused "not a density matrix" *z-and-x* density))
      (expect-signals type-error (born-lattice mo2 42 mixed))
      (expect (refused-with-p "has no atoms"
                              (lambda ()
                                (born-lattice (make-orthomodular-lattice (boolean-lattice 0) '((0 . 0)))
                                              '() mixed))))
      (expect-signals type-error (representing-density-matrix mo2 *z-and-x*))
      (expect (refused-with-p "No projector is given"
                              (lambda () (representing-density-matrix (find-state mo2) '())))))))

(deftest refusals-of-decoherence (:suite hardening :claim "A functional that is not a map to complex rationals signals HYPERLATTICE-ERROR, and so does conditioning on an element of probability 0")
  (let ((mo2 (horizontal-lattice 2)))
    (expect-signals hyperlattice-error
                    (make-decoherence-quantum-lattice mo2 (lambda (x y) (declare (ignore x y)) 0.5)))
    (expect-signals hyperlattice-error (make-decoherence-quantum-lattice mo2 '(((1 . 1) . 1))))
    (expect-signals type-error (make-decoherence-quantum-lattice mo2 42))
    (let ((up (born-lattice mo2 *z-and-x* (bloch-matrix 0 0 1))))
      (expect (refused-with-p "has probability 0"
                              (lambda () (conditional-quasiprobability up 1 -1))))
      (expect (refused-with-p "has probability 0"
                              (lambda () (conditional-quasiprobability up 1 :bottom))))
      (expect-signals not-an-element (conditional-quasiprobability up 7 1)))
    (let ((unchecked (make-decoherence-quantum-lattice
                      mo2 (lambda (x y) (if (eql x y) -1 0)) :check nil)))
      (expect (not (strongly-positive-p unchecked))
              "an unchecked functional answers for itself"))))

;;; The linear programs behind FIND-STATE and ESTIMATE-STATE, asked directly
;;; for cases that no lattice gives them.

(deftest linear-programs (:suite hardening :claim "The exact linear program solves rows with a negative right-hand side and repeated rows, certifies rows that have no solution x >= 0, and signals an error when nothing bounds the objective")
  (flet ((solve (rows objective)
           (multiple-value-list
            (hyperlattices/quantum-lattice::%linear-program
             (mapcar (lambda (row) (coerce row 'simple-vector)) rows)
             (length objective) (coerce objective 'simple-vector)))))
    ;; Least x + 2y with -x - y = -3: x = 3.
    (expect (equalp '(#(3 0) 3) (subseq (solve '((-1 -1 -3)) '(1 2)) 0 2)))
    ;; The same row twice, and one that is their sum.
    (expect (equalp '(#(0 3) 3) (subseq (solve '((1 1 3) (1 1 3) (2 2 6)) '(2 1)) 0 2)))
    ;; -x - y = 0 leaves only 0, with nothing to pivot on in phase one.
    (expect (equalp '(#(0 0) 0) (subseq (solve '((-1 -1 0)) '(1 1)) 0 2)))
    ;; 0 = 0 tells nothing.
    (expect (equalp '(#(1) 1) (subseq (solve '((0 0) (1 1)) '(1)) 0 2)))
    ;; x + y = 1 and x + y + z = 0 with x, y, z >= 0.
    (let* ((rows '((1 1 0 1) (1 1 1 0)))
           (answer (solve rows '(0 0 0)))
           (combined (loop for k below 4
                           collect (loop for row in rows
                                         for y across (third answer)
                                         sum (* y (nth k row))))))
      (expect-equal '(nil nil) (subseq answer 0 2))
      (expect (and (every #'minusp (last combined)) (notany #'minusp (butlast combined)))
              "the certificate combines the rows into one with no solution"))
    (expect-signals error (solve '((1 -1 0)) '(-1 0)))))
