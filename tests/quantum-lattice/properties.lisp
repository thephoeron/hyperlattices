;;;; tests/quantum-lattice/properties.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/quantum-lattice-test)

;;; Laws on drawn states and counts.

(defun drawn-unit-vector (a b c d)
  "A rational vector (x y z) of length 1 from four integers, not all 0: the
image of the z axis under the rotation of the quaternion a + bi + cj + dk."
  (let ((n (+ (* a a) (* b b) (* c c) (* d d))))
    (list (/ (* 2 (+ (* b d) (* a c))) n)
          (/ (* 2 (- (* c d) (* a b))) n)
          (/ (+ (* a a) (- (* b b)) (- (* c c)) (* d d)) n))))

(deftest a-qubit-comes-back-from-d
    (:suite properties :trials 60 :evidence (:max-failure-rate 1/20)
     :claim "For a drawn density matrix of a qubit and drawn measurement axes, D has the Born values, and gives the matrix back uniquely unless the axes are parallel")
  (with-factors ((a (integers 1 5)) (b (integers -5 5)) (c (integers -5 5)) (d (integers -5 5))
                 (e (integers 1 5)) (f (integers -5 5)) (g (integers -5 5)) (h (integers -5 5))
                 (length (integers 0 6)))
    (let* ((axis (drawn-unit-vector a b c d))
           (r (mapcar (lambda (v) (* v (/ length 6))) (drawn-unit-vector e f g h)))
           (projectors (axis-projectors '(0 0 1) axis))
           (density (apply #'bloch-matrix r)))
      (if (= 1 (abs (third axis)))
          (expect (refusal (lambda () (born-lattice (horizontal-lattice 2) projectors density)))
                  "parallel axes give one context, not two")
          (let ((l (born-lattice (horizontal-lattice 2) projectors density)))
            (expect-equal (state-of-qubit r '(0 0 1)) (probability l 1))
            (expect-equal (state-of-qubit r axis) (probability l 2))
            (expect-equal '() (wrong-pairs l projectors density))
            (multiple-value-bind (matrix status) (representing-density-matrix l projectors)
              (expect-equal :unique status)
              (expect (matrix= density matrix))))))))

(deftest the-nearest-state-to-two-contexts
    (:suite properties :trials 60 :evidence (:max-failure-rate 1/20)
     :claim "For drawn counts in two contexts that share only the outcome c, the nearest state is a state, is nowhere further from a frequency than the difference returned, and that difference is half the distance between the two frequencies of c")
  (with-factors ((a (integers 0 9)) (b (integers 0 9)) (c1 (integers 1 9))
                 (c2 (integers 1 9)) (d (integers 0 9)) (e (integers 0 9)))
    (let ((contexts (list (list (cons 'a a) (cons 'b b) (cons 'c c1))
                          (list (cons 'c c2) (cons 'd d) (cons 'e e)))))
      (multiple-value-bind (s difference)
          (estimate-state (pasted-lattice '((a b c) (c d e))) contexts)
        (expect (valid-p s))
        (expect-equal (/ (abs (- (/ c1 (+ a b c1)) (/ c2 (+ c2 d e)))) 2) difference)
        (expect-equal difference
                      (loop for context in contexts
                            for total = (reduce #'+ context :key #'cdr)
                            maximize (loop for (x . count) in context
                                           maximize (abs (- (probability s x) (/ count total))))))))))

(deftest states-are-convex
    (:suite properties :trials 60 :evidence (:max-failure-rate 1/20)
     :claim "A drawn mixture of two decoherence functionals satisfies every axiom and is the functional of the mixed density matrix")
  (with-factors ((a (integers 1 4)) (b (integers -4 4)) (c (integers -4 4)) (d (integers -4 4))
                 (e (integers 1 4)) (f (integers -4 4)) (g (integers -4 4)) (h (integers -4 4))
                 (weight (integers 0 8)))
    (let* ((w (/ weight 8))
           (r (drawn-unit-vector a b c d))
           (s (drawn-unit-vector e f g h))
           (mo2 (horizontal-lattice 2))
           (mixed (mix-states (born-lattice mo2 *z-and-x* (apply #'bloch-matrix r))
                              (born-lattice mo2 *z-and-x* (apply #'bloch-matrix s))
                              w)))
      (expect (valid-p mixed))
      (expect-equal '() (wrong-pairs mixed *z-and-x*
                                     (apply #'bloch-matrix
                                            (mapcar (lambda (u v) (+ (* w u) (* (- 1 w) v))) r s)))))))
