;;;; tests/projection-hyperlattice/known-answers.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/projection-hyperlattice-test)

(deftest a-qubit
    (:suite known-answers
     :claim "On the projections of a qubit the join of |0> and |1> holds |+>, |+i> and 1, and neither 0, |0> nor |1>, and the lattice of the meet has their span")
  (let* ((h (make-projection-hyperlattice 2))
         (l (meet-lattice h)))
    (flet ((ray (a b) (projection-onto h (list (list a b)))))
      (let ((zero (ray 1 0)) (one (ray 0 1)) (plus (ray 1 1)))
        (dolist (z (list plus (ray 1 #C(0 1)) (ray 3 -4) (top h)))
          (expect (in-join-p h z zero one)))
        (dolist (z (list zero one (bottom h)))
          (expect (not (in-join-p h z zero one))))
        (expect (equal-elements-p h one (orthocomplement h zero)))
        (expect (not (equal-elements-p h one plus)))
        (expect (equal-elements-p l (top l) (join l zero one)))
        (expect (equal-elements-p l (first (join-set l zero plus)) (top l)))
        (expect (in-join-p l (top l) zero one))
        (expect (not (in-join-p l plus zero one)))
        (expect (equal-elements-p h (bottom h) (meet h zero plus)))
        (expect-equal 1 (length (meet-set h zero plus)))
        (expect (and (orthogonal-p h zero one) (not (orthogonal-p h zero plus))))
        (expect (and (commutes-p h zero one) (not (commutes-p h zero plus))))
        (expect (matrix-equal-p (matrix '((1/2 1/2) (1/2 1/2))) (projection-matrix plus)))
        (expect-equal '((1 #C(0 1))) (projection-basis (ray #C(0 2) -2)))))))

(deftest joins-that-can-be-listed
    (:suite known-answers
     :claim "The join is a list only with 0, where it holds the other element alone, and for a ray with itself, where it holds that ray and 0; every other join is infinite")
  (dolist (h (list (make-projection-hyperlattice 1) (make-projection-hyperlattice '(2 2))))
    (let* ((n (height h))
           (ray (projection-onto h (list (loop for j below n collect 1)))))
      (flet ((same (list set)
               (and (= (length list) (length set))
                    (every (lambda (x) (some (lambda (y) (equal-elements-p h x y)) set)) list))))
        (expect (same (list (top h)) (join-set h (bottom h) (top h))))
        (expect (same (list ray) (join-set h ray (bottom h))))
        (expect (equal-elements-p h ray (join h ray (bottom h))))
        (expect (equal-elements-p h (bottom h) (join h (bottom h) (bottom h))))
        (expect (same (list (bottom h) ray) (join-set h ray ray)))
        (expect (= 2 (length (handler-case (join h ray ray)
                               (infinite-join () '())
                               (not-single-valued ()
                                 (join-set h ray ray)))))))
      (when (< 1 n)
        (expect-signals infinite-join (join-set h (top h) (top h)))
        (expect-signals infinite-join (join h ray (top h)))
        (expect-signals not-single-valued (join h ray (orthocomplement h ray)))
        (expect (search "infinitely many"
                        (handler-case (join h ray (top h))
                          (infinite-join (condition) (princ-to-string condition)))))))))

(deftest laws-that-hold-by-theorem
    (:suite known-answers
     :claim "Every projection hyperlattice is bounded and strong, its lattice is modular and orthomodular, and it is Boolean and distributive in dimension 1 only, with a witness elsewhere")
  (dolist (factors '(1 2 (1 1) (3) (2 2) (1 3 2)))
    (let* ((h (make-projection-hyperlattice factors))
           (l (make-projection-lattice factors))
           (trivial (= 1 (height l))))
      (expect (and (bounded-p h) (strong-p h) (konstantinidou-mittas-p h) (strong-p l)))
      (expect (and (modular-p l) (orthomodular-p l)))
      (expect-equal (reduce #'* (factor-dimensions h)) (height h))
      (expect-equal trivial (boolean-p l))
      (expect (eq l (meet-lattice l)))
      (expect-equal 'projection-lattice (class-name (class-of (meet-lattice h))))
      (expect-equal 'projection-hyperlattice (class-name (class-of (superposition-hyperlattice l))))
      (expect-equal (factor-dimensions h) (factor-dimensions (superposition-hyperlattice l)))
      (multiple-value-bind (verdict witness) (distributive-p l)
        (expect-equal trivial verdict)
        (unless trivial
          (destructuring-bind (x y z) witness
            (expect (not (equal-elements-p l (meet l x (join l y z))
                                           (join l (meet l x y) (meet l x z)))))))))))

(deftest sixty-four-qubits
    (:suite known-answers
     :claim "On 64 qubits the GHZ ray is in the join of |0...0> and |1...1>, |+...+> is not, and ranks, orthocomplements and streams are exact")
  (let* ((h (make-projection-hyperlattice (make-list 64 :initial-element 2)))
         (l (meet-lattice h))
         (zeros (qubits 64 '(1 0)))
         (ones (qubits 64 '(0 1)))
         (ghz-vector (superpose h '(1 1) (list zeros ones)))
         (x (projection-onto h (list zeros)))
         (y (projection-onto h (list ones)))
         (ghz (projection-onto h (list ghz-vector)))
         (plus (projection-onto h (list (qubits 64 '(1 1))))))
    (expect (in-join-p h ghz x y))
    (expect (not (in-join-p h plus x y)))
    (expect (leq h ghz (join l x y)))
    (expect-equal 2 (projection-rank (join l x y)))
    (expect-equal (- (expt 2 64) 3)
                  (projection-rank (orthocomplement h (join l plus (join l x y)))))
    (expect (equal-elements-p h (top h) (join l (orthocomplement h ghz) plus)))
    (expect (equal-elements-p h (bottom h) (meet h (orthocomplement h x) x)))
    (expect-equal (make-list 63 :initial-element 2) (cut-sizes (canonical-form ghz-vector)))
    (let ((octets (octets-of (lambda (sink) (write-element h (orthocomplement h ghz) sink)))))
      (expect (equal-elements-p h (orthocomplement h ghz) (read-element h (source-of octets)))))))

(deftest long-numbers-in-a-stream
    (:suite known-answers
     :claim "Numbers of more than seven bits take more octets and come back exactly")
  (let ((basis (encode-basis 'tensor-train '(3) '((1/1000 #C(-300 5/129) 123456789012345678901234567890)))))
    (expect-equal (decode-basis basis)
                  (decode-basis (read-basis 'tensor-train
                                            (source-of (octets-of (lambda (sink) (write-basis basis sink)))))))
    ;; Format 1, one factor, of dimension 3, and one vector; then -1/2 and 0.
    (expect-equal '(1 1 1 1 1 2 0 1)
                  (octets-of (lambda (sink) (write-basis (encode-basis 'tensor-train '(1) '((-1/2))) sink))))))

(deftest printing
    (:suite known-answers
     :claim "Structures, projections, trains and indexes print their size and factors, and repeated factors as a power")
  (let ((h (make-projection-hyperlattice '(2 2 3))))
    (flet ((prints (text object) (expect (search text (princ-to-string object)) text)))
      (prints "on 2^2x3" h)
      (prints "of rank 11 on 2^2x3" (orthocomplement h (projection-onto h (list (loop for j below 12 collect j)))))
      (prints "1 vector in 2^2x3" (product-vector h '((1 0) (1 0) (1 0 0))))
      (prints "of 0 on 2^2x3" (make-projection-index h)))))

(deftest an-index-of-a-qubit
    (:suite known-answers
     :claim "An index stores each projection once, never moves it, answers for the order by position, and gives the covers of what it holds")
  (let* ((h (make-projection-hyperlattice 2))
         (index (make-projection-index h))
         (zero (projection-onto h '((1 0))))
         (plus (projection-onto h '((1 1))))
         (positions (mapcar (lambda (x) (nth-value 0 (store-element index x)))
                            (list zero (top h) plus (bottom h) (orthocomplement h zero)))))
    (expect-equal '(0 1 2 3 4) positions)
    (expect-equal '(0 nil) (multiple-value-list (store-element index (projection-onto h '((#C(0 5) 0))))))
    (expect-equal 5 (cardinality index))
    (expect-equal '(0 1 2 3 4) (elements index))
    (expect-equal 2 (stored-position index plus))
    (expect-equal nil (stored-position index (orthocomplement h plus)))
    (expect (equal-elements-p h plus (stored-element index 2)))
    (expect (eq h (index-structure index)))
    (expect (and (leq index 3 0) (lt index 0 1) (leq index 2 2) (not (lt index 2 2)) (not (leq index 0 4))))
    (expect (and (equal-elements-p index 1 1) (not (equal-elements-p index 1 2))))
    (expect (null (set-exclusive-or '((3 . 0) (3 . 2) (3 . 4) (0 . 1) (2 . 1) (4 . 1))
                                    (covers index) :test #'equal)))))
