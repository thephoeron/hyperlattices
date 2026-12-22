;;;; tests/quantum-hyperlattice/models.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/quantum-hyperlattice-test)

;;; The tests of quantum hyperlattices.  The references are the ortholattice
;;; models of the 1.4.0 tests, and quantum mechanics on exact matrices.

(defsuite all :parent hyperlattices-test:all
  :documentation "The tests of quantum hyperlattices and their decoherence functionals.")
(defsuite known-answers :parent all
  :documentation "Fixed examples, worked by hand.")
(defsuite roadmap-checks :parent all
  :documentation "The checks of ROADMAP.md, milestone 1.5.0, that concern states.")
(defsuite hardening :parent all
  :documentation "Malformed input and refusals.")

(defun class-name-of (object)
  "The name of the class of OBJECT."
  (class-name (class-of object)))

(defun orthogonal-join-excess (h)
  "The pairs ((x y) z), with x <= y' and z in x v y, for which D(z, z) is not
D(z, x) + D(z, y) in the decoherence hyperlattice H, and the number of such
triples looked at."
  (let ((wrong '())
        (count 0))
    (dolist (x (elements h))
      (dolist (y (elements h))
        (when (orthogonal-p h x y)
          (dolist (z (join-set h x y))
            (incf count)
            (unless (= (decoherence h z z) (+ (decoherence h z x) (decoherence h z y)))
              (push (list (list x y) z) wrong))))))
    (values wrong count)))

(defun qubit-grid (steps)
  "The Bloch vectors (x y z) with coordinates K/STEPS and length at most 1."
  (let ((coordinates (loop for k from (- steps) to steps collect (/ k steps))))
    (loop for x in coordinates
          nconc (loop for y in coordinates
                      nconc (loop for z in coordinates
                                  when (<= (+ (* x x) (* y y) (* z z)) 1)
                                    collect (list x y z))))))
