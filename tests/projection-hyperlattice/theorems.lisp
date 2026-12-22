;;;; tests/projection-hyperlattice/theorems.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/projection-hyperlattice-test)

;;; Check 4 of ROADMAP.md, milestone 1.6.0: the arithmetic that Theorems 3, 4
;;; and 5 rest on.  These tests ask nothing of the library.

(defun kronecker (a b)
  "The tensor product of the square matrices A and B."
  (let ((m (array-dimension a 0)) (n (array-dimension b 0)))
    (matrix (loop for i below (* m n)
                  collect (loop for j below (* m n)
                                collect (* (aref a (floor i n) (floor j n))
                                           (aref b (mod i n) (mod j n))))))))

(defparameter *hadamard* (matrix '((#C(1/2 1/2) #C(1/2 1/2)) (#C(1/2 1/2) #C(-1/2 -1/2))))
  "The Hadamard gate times exp(i pi/4), whose entries are complex rationals.")

(defparameter *phase* (matrix '((1 0) (0 #C(0 1)))) "The gate S.")

(defun on-qubit (gate k n)
  "The 2 by 2 GATE on qubit K of N."
  (let ((one (matrix '((1 0) (0 1)))))
    (reduce #'kronecker (loop for j below n collect (if (= j k) gate one)))))

(defun controlled-not (controls target n)
  "X on the qubit TARGET of N when every one of CONTROLS is 1."
  (flet ((one-p (index k) (logbitp (- n 1 k) index)))
    (matrix (loop for i below (expt 2 n)
                  collect (loop for j below (expt 2 n)
                                collect (if (= i (if (every (lambda (k) (one-p j k)) controls)
                                                     (logxor j (ash 1 (- n 1 target)))
                                                     j))
                                            1 0))))))

(deftest check-4-a-gate-of-infinite-order
    (:suite roadmap-checks
     :claim "A product of eight gates of the exact universal set on three qubits is unitary with |tr U|^2 = 1/2, no integer, so no power of it is a phase")
  (let* ((u (times (controlled-not '(0) 1 3) (controlled-not '(1 2) 0 3) (controlled-not '(2) 1 3)
                   (controlled-not '(0) 2 3) (controlled-not '(1) 2 3) (on-qubit *phase* 0 3)
                   (controlled-not '(2) 1 3) (on-qubit *hadamard* 0 3)))
         (adjoint (matrix (loop for i below 8
                                collect (loop for j below 8 collect (conjugate (aref u j i))))))
         (trace (matrix-trace u)))
    (expect (matrix-equal-p (times u adjoint) (matrix (loop for i below 8
                                                            collect (loop for j below 8
                                                                          collect (if (= i j) 1 0))))))
    (expect-equal 1/2 (* trace (conjugate trace)))))

(deftest check-4-three-steps-of-a-qubit
    (:suite roadmap-checks :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "Every entry of W = SH and of W W has modulus squared 1/2 and W W W is a phase, and two steps with the columns of Theorem 4 have the first entry it says")
  (with-factors ((a (integers -20 20)) (b (integers -20 20)) (c (integers -20 20)) (d (integers -20 20)))
    (let* ((w (times *phase* *hadamard*))
           (w2 (times w w))
           (w3 (times w2 w)))
      (dolist (m (list w w2))
        (dotimes (k 4)
          (let ((x (row-major-aref m k))) (expect-equal 1/2 (* x (conjugate x))))))
      (expect (and (zerop (aref w3 0 1)) (zerop (aref w3 1 0)) (= (aref w3 0 0) (aref w3 1 1)))))
    (flet ((columns (p q)
             (matrix (list (list (complex 1/2 p) (complex 1/2 q))
                           (list (complex 1/2 (- p)) (complex 1/2 (- q)))))))
      (let ((a (/ a 7)) (b (/ b 7)) (c (/ c 7)) (d (/ d 7)))
        (let ((both (times (columns c d) (columns a b))))
          (expect-equal (+ 1/2 (* #C(0 1/2) (+ c d)) (* a (- d c))) (aref both 0 0))
          (expect-equal (+ 1/2 (* #C(0 1/2) (+ c d)) (* b (- d c))) (aref both 0 1)))))))

(defparameter *prime* 1000033
  "A prime that is 1 modulo 4, so that -1 has a square root modulo it.")

(defun power (base exponent)
  "BASE to EXPONENT modulo *PRIME*."
  (let ((result 1))
    (loop while (plusp exponent)
          do (when (oddp exponent) (setf result (mod (* result base) *prime*)))
             (setf base (mod (* base base) *prime*)
                   exponent (ash exponent -1)))
    result))

(defun root-of-minus-one ()
  "A square root of -1 modulo *PRIME*."
  (loop for a from 2
        for r = (power a (floor (1- *prime*) 4))
        when (= (mod (* r r) *prime*) (1- *prime*)) return r))

(defun orthogonal-form-dimension (n prng)
  "At least the dimension of the space of bilinear forms B on N by N matrices with
B(p, q) = 0 for orthogonal rays p and q. Each drawn pair of rays gives one
equation, and they are solved modulo a prime, where the rank can only fall."
  (let* ((size (expt n 4))
         (root (root-of-minus-one))
         (rows (make-array size :initial-element nil))
         (rank 0))
    (flet ((residue (x) (mod (+ (realpart x) (* root (imagpart x))) *prime*))
           (ray () (loop for v = (loop repeat n collect (drawn-number prng 2))
                         unless (every #'zerop v) return v)))
      (loop repeat (+ size 30)
            do (let* ((u (ray))
                      (r (ray))
                      (v (mapcar (lambda (a b) (- (* (scalar-product u u) a) (* (scalar-product u r) b)))
                                 r u))
                      (row (coerce (loop for a in u
                                         nconc (loop for b in u
                                                     nconc (loop for c in v
                                                                 nconc (loop for d in v
                                                                             collect (residue (* a (conjugate b) c (conjugate d)))))))
                                   'simple-vector)))
                 (dotimes (c size)
                   (let ((value (svref row c))
                         (pivot (svref rows c)))
                     (cond ((zerop value))
                           (pivot
                            (loop for j from c below size
                                  do (setf (svref row j)
                                           (mod (- (svref row j) (* value (svref pivot j))) *prime*))))
                           (t
                            (let ((inverse (power value (- *prime* 2))))
                              (setf (svref rows c)
                                    (map 'simple-vector (lambda (x) (mod (* inverse x) *prime*)) row)))
                            (incf rank)
                            (return))))))))
    (- size rank)))

(deftest check-4-forms-that-vanish-on-orthogonal-rays
    (:suite roadmap-checks
     :claim "In dimensions 2, 3 and 4 the bilinear forms that are 0 on orthogonal rays have at most 2 n^2 - 1 dimensions, which is the number that tr(A q p) + tr(C p q) gives")
  (let ((prng (make-prng 20261222)))
    (dolist (n '(2 3 4))
      (expect-equal (1- (* 2 n n)) (orthogonal-form-dimension n prng)))))
