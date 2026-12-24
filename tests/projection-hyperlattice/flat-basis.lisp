;;;; tests/projection-hyperlattice/flat-basis.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/projection-hyperlattice-test)

;;; Lists of vectors with every entry. The tests of the other files draw one of both encodings,
;;; so what is here is only what a flat basis does in its own way: numbers that just fit a
;;; machine word or just don't, matrices on more values than it makes one matrix of, and many
;;; factors.

(defsuite flat-bases :parent all
  :documentation "The checks of ROADMAP.md, milestone 2.3.0, on flat bases.")

(defun number-near (prng limit)
  "A Gaussian integer with parts that are 0, small, or up to 2 away from LIMIT or -LIMIT."
  (flet ((part ()
           (ecase (prng-below prng 4)
             (0 0)
             (1 (- (prng-below prng 7) 3))
             (2 (+ limit (- (prng-below prng 5) 2)))
             (3 (- (+ limit (- (prng-below prng 5) 2)))))))
    (complex (part) (if (zerop (prng-below prng 2)) (part) 0))))

(defun vector-near (prng width limit)
  "A list of WIDTH numbers near LIMIT, divided by a small one half of the time."
  (let ((divisor (if (zerop (prng-below prng 2)) 1 (1+ (prng-below prng 6)))))
    (loop repeat width collect (/ (number-near prng limit) divisor))))

(defun same-numbers-p (first second)
  "True when two lists of vectors hold the same numbers, that is when each difference is 0. ABCL
1.9.2 returns -2147483648 as a bignum for (* 2147483648 -1), and there EQL and = tell that from the
fixnum."
  (flet ((same-p (x y) (zerop (- x y))))
    (and (= (length first) (length second))
         (every (lambda (a b) (and (= (length a) (length b)) (every #'same-p a b))) first second))))

(defun limits ()
  "Numbers near which something changes in a machine word, or in the library."
  ;; Not near 2^61 and 2^62 in Clasp 3.0.1. In CI, fractions with numbers at the end of its
  ;; fixnums came out wrong in ROW-ECHELON, the arithmetic on lists that checks the library here,
  ;; such as one with the wrong sign for -2305843009213693952/-3. The library's own results were
  ;; right each time: they are those of SBCL.
  (one-of (loop for bits in '(13 14 15 29 30 31 43 44 45 46 59 60 #-clasp 61 #-clasp 62 63 64 90)
                collect (expt 2 bits))))

(deftest check-numbers-of-any-size
    (:suite flat-bases :trials 400 :evidence (:max-failure-rate 1/100)
     :claim "Vectors with entries near the limits of machine words come back, and their inner products, sums, tensor products, canonical forms and images under matrices with entries near such limits are those of the lists")
  (with-factors ((limit (limits)) (other (limits)) (seed (integers 0 1000000)))
    (let* ((prng (make-prng seed))
           (us (loop repeat 2 collect (vector-near prng 8 limit)))
           (vs (loop repeat 2 collect (vector-near prng 8 other)))
           (u (encode-basis 'flat-basis '(2 2 2) us))
           (v (encode-basis 'flat-basis '(2 2 2) vs))
           (sums (matrix (loop repeat 2 collect (vector-near prng 2 other)))))
      (expect (same-numbers-p us (decode-basis u)))
      (expect (same-numbers-p us (decode-basis (read-basis 'flat-basis
                                                           (source-of
                                                            (octets-of (lambda (sink)
                                                                         (write-basis u sink))))))))
      (expect (matrix-equal-p (matrix (loop for a in us
                                            collect (loop for b in vs collect (scalar-product a b))))
                              (inner-products u v)))
      (expect (matrix-equal-p (matrix (loop for a in us
                                            collect (loop for b in us collect (scalar-product a b))))
                              (inner-products u u)))
      (expect (same-numbers-p (loop for i below 2
                                    collect (mapcar (lambda (a b)
                                                      (+ (* (aref sums i 0) a) (* (aref sums i 1) b)))
                                                    (first us) (second us)))
                              (decode-basis (combine-basis sums u))))
      (expect (same-numbers-p (loop for a in us
                                    append (loop for b in vs
                                                 collect (loop for x in a
                                                               append (loop for y in b
                                                                            collect (* x y)))))
                              (decode-basis (tensor-basis u v))))
      (expect (same-numbers-p (row-echelon us 8) (decode-basis (canonical-form u))))
      (dolist (terms (list (list (list (cons 1 (matrix (loop repeat 2
                                                             collect (vector-near prng 2 other))))))
                           (list (list (cons 2 (matrix `((,(number-near prng other) 0)
                                                         (0 ,(number-near prng other)))))))
                           (list '()
                                 (list (cons 0 (matrix '((0 0) (0 1))))
                                       (cons 2 (matrix (loop repeat 2
                                                             collect (vector-near prng 2 3)))))
                                 (list (cons 1 (matrix (loop repeat 2
                                                             collect (vector-near prng 2 other))))))))
        (let ((whole (whole-matrix '(2 2 2) terms)))
          (expect (same-numbers-p (mapcar (lambda (a) (matrix-image whole a)) us)
                                  (decode-basis (transform-basis (make-linear-map '(2 2 2) terms)
                                                                 u)))))))))

(deftest numbers-grow-out-of-words-and-back
    (:suite flat-bases
     :claim "200 turns with the matrix ((1 2) (-2 1)) on each of three qubits, and 200 back, give 5^600 times the vector, through numbers of more than 64 bits")
  (let* ((factors '(2 2 2))
         (start '(1 0 0 2 0 #C(0 1) 0 0))
         (basis (encode-basis 'flat-basis factors (list start)))
         (largest 0))
    (flet ((turn (matrix times)
             (loop repeat times
                   do (dotimes (k 3)
                        (setf basis (transform-basis (make-linear-map factors (list (list (cons k matrix))))
                                                     basis)))
                      (setf largest (max largest
                                         (reduce #'max (first (decode-basis basis))
                                                 :key (lambda (x) (abs (realpart x)))))))))
      (turn (matrix '((1 2) (-2 1))) 200)
      (turn (matrix '((1 -2) (2 1))) 200)
      (expect (< (expt 2 200) largest))
      (expect-equal (list (mapcar (lambda (x) (* (expt 5 600) x)) start)) (decode-basis basis)))))

(deftest a-common-divisor-makes-room
    (:suite flat-bases
     :claim "101 Hadamard matrices in turn on each of two qubits, whose numbers grow to 2^101 and have the divisor 2^50, act as one on each, and the trace is 2^202")
  (let* ((h (make-projection-hyperlattice '(2 2) :encoding 'flat-basis))
         (state (make-projection-quantum-hyperlattice h '((1 3 #C(0 1) 0 2))))
         (hadamard (make-linear-map 2 (list (list (cons 0 (matrix '((1 1) (1 -1))))))))
         (once (list (list hadamard 0) (list hadamard 1))))
    (multiple-value-bind (after trace)
        (transform-in-turn (loop repeat 101 append once) state)
      (expect-equal (expt 2 202) trace)
      (expect (equal-states-p (transform-in-turn once state) after)))))

(deftest check-flat-states-on-many-qubits
    (:suite flat-bases :trials 60 :evidence (:max-failure-rate 1/20)
     :claim "Up to 40 drawn maps in turn on 6 to 12 qubits take a basis vector to the state whose probabilities, draws and reduced states are those of the table of its entries, with the trace of that table, and to the very basis and weights that a tensor train has")
  (with-factors ((count (integers 6 12)) (length (integers 0 40)) (seed (integers 0 1000000)))
    (let* ((prng (make-prng seed))
           (factors (make-list count :initial-element 2))
           (place (drawn-start prng count))
           (table (let ((table (make-hash-table))) (setf (gethash place table) 1) table))
           (terms (loop repeat length
                        collect (let ((terms (drawn-far-terms prng count t)))
                                  (setf table (table-image terms table count))
                                  terms)))
           (maps (drawn-maps prng terms count))
           (trace (table-product table table)))
      (destructuring-bind (flat train)
          (loop for encoding in '(flat-basis tensor-train)
                collect (let ((h (make-projection-hyperlattice factors :encoding encoding)))
                          (make-projection-quantum-hyperlattice
                           h (product-vector h (loop for bit from (1- count) downto 0
                                                     collect (if (logbitp bit place) '(0 1) '(1 0)))))))
        (observe :entries (hash-table-count table))
        (if (zerop trace)
            (expect-signals hyperlattice-error (transform-in-turn maps flat))
            (multiple-value-bind (after weight) (transform-in-turn maps flat)
              (let ((same (transform-in-turn maps train))
                    (all (loop for k below count collect k)))
                (expect-equal trace weight)
                (expect-equal (projection-basis (state-support same))
                              (projection-basis (state-support after)))
                (expect-equal (schmidt-ranks same) (schmidt-ranks after))
                (let* ((places (sort (loop for place being the hash-keys of table collect place) #'<))
                       (shares (loop for place in places
                                     for x = (gethash place table)
                                     collect (/ (* x (conjugate x)) trace)))
                       (number (reduce #'lcm shares :key #'denominator)))
                  (expect-equal (loop for place in places
                                      for share in shares
                                      collect (cons (loop for k in all
                                                          collect (ldb (byte 1 (- count 1 k)) place))
                                                    (* number share)))
                                (draw-values after all number #'exact-shares)))
                (let ((positions (sort (drawn-qubits prng count (1+ (prng-below prng (1- count)))) #'<)))
                  (when (<= (length positions) 5)
                    (expect (matrix-equal-p (density-matrix (reduced-state same positions))
                                            (density-matrix (reduced-state after positions)))))))))))))

(deftest a-map-on-many-values
    (:suite flat-bases
     :claim "X on the last of 9 qubits when the 8 others are 1, which has 512 values, changes the last two entries of a vector, and a map without terms gives 0")
  (let* ((factors (make-list 9 :initial-element 2))
         (vector (loop for k below 512 collect (complex (- k 200) (mod k 3))))
         (basis (encode-basis 'flat-basis factors (list vector)))
         (map (make-linear-map factors (controlled-x '(0 1 2 3 4 5 6 7) 8))))
    (expect-equal (list (append (subseq vector 0 510) (reverse (nthcdr 510 vector))))
                  (decode-basis (transform-basis map basis)))
    (expect-equal (list (make-list 512 :initial-element 0))
                  (decode-basis (transform-basis (make-linear-map factors '()) basis)))
    (expect-equal (list vector) (decode-basis basis))))

(deftest flat-bases-print-and-refuse
    (:suite flat-bases
     :claim "A flat basis prints its number of vectors and its factors; a space of more than 2^30 dimensions, a vector of another length, a number that is not exact and a stream of another format are refused")
  (let ((basis (encode-basis 'flat-basis '(2 2 3) (list (loop for k below 12 collect k)))))
    (expect (search "1 vector in 2^2x3>" (princ-to-string basis)))
    (expect-equal '(2 3) (cut-sizes (encode-basis 'flat-basis '(2 2 3)
                                                  (list '(1 0 0 0 1 0 0 0 1 0 0 0)))))
    (expect-equal 0 (basis-size (canonical-form (encode-basis 'flat-basis '(2) '((0 0)))))))
  (let ((many (make-list 31 :initial-element 2)))
    (expect-signals hyperlattice-error
      (encode-product 'flat-basis many (make-list 31 :initial-element '(1 0))))
    (expect-signals hyperlattice-error (encode-basis 'flat-basis many '()))
    (let ((half (encode-basis 'flat-basis (make-list 16 :initial-element 2) '())))
      (expect-signals hyperlattice-error (tensor-basis half half))))
  (dolist (vector '((1 0 0) (1 0.5) (1) (:a 1)))
    (expect-signals hyperlattice-error (encode-basis 'flat-basis '(2) (list vector)))
    (expect-signals hyperlattice-error (encode-product 'flat-basis '(1 2) (list '(1) vector))))
  (dolist (octets '((9) (1 0) (1 1 0 0) (1 1 2 1 2 0)))
    (expect-signals hyperlattice-error (read-basis 'flat-basis (source-of octets))))
  (expect-signals hyperlattice-error
    (transform-basis (make-linear-map '(3) '(())) (encode-basis 'flat-basis '(2) '((1 0)))))
  (expect-signals hyperlattice-error
    (tensor-product (make-projection-hyperlattice 2 :encoding 'flat-basis)
                    (make-projection-hyperlattice 2))))
