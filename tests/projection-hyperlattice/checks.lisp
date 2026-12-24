;;;; tests/projection-hyperlattice/checks.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/projection-hyperlattice-test)

;;; The checks of ROADMAP.md, milestone 1.6.0, that concern projections alone.

(deftest check-1-the-laws
    (:suite roadmap-checks :trials 300 :evidence (:max-failure-rate 1/50)
     :claim "On drawn subspaces the superposition join and the meet satisfy the postulate of 1.5.0 without the word finite, and for associativity the witness of the proof is in both joins")
  (with-factors ((encoding (encodings))
                 (system (systems 3)) (seed (integers 0 1000000)))
    (destructuring-bind (factors width spaces) system
      (let ((h (make-projection-hyperlattice factors :encoding encoding))
            (l (make-projection-lattice factors :encoding encoding))
            (prng (make-prng seed)))
        (destructuring-bind (x y w) (mapcar (lambda (space) (projection-onto h space)) spaces)
          (expect (in-join-p h x x x) "x is in x join x")
          (expect (in-join-p h (join l x y) x y) "the span is in the join")
          (expect (eq (in-join-p h y x y) (leq h x y)) "strong")
          (expect (equal-elements-p h x (meet h x (join l x y))) "absorption at the span")
          (expect (in-join-p h x x (meet h x y)) "absorption of the meet")
          ;; z in u join w for a u in x join y
          (let* ((u (drawn-in-join prng (range-of x) (range-of y) width))
                 (z (drawn-in-join prng u (range-of w) width))
                 (u (projection-onto h u))
                 (z (projection-onto h z))
                 (v (associativity-witness h x y w z)))
            (expect (in-join-p h u x y))
            (expect (in-join-p h z u w))

            (expect (in-join-p h v y w) "v is in y join w")
            (expect (in-join-p h z x v) "z is in x join v")))))))

(deftest check-1-a-qubit-along-two-axes
    (:suite roadmap-checks
     :claim "The six subspaces of a qubit along z and x have the order, orthocomplement, meets and hyperjoins of the superposition hyperlattice on MO2 of 1.5.0")
  (let* ((finite (superposition-hyperlattice (horizontal-lattice 2)))
         (h (make-projection-hyperlattice 2))
         (pairs (list (cons :bottom (bottom h)) (cons :top (top h))
                      (cons 1 (projection-onto h '((1 0)))) (cons -1 (projection-onto h '((0 1))))
                      (cons 2 (projection-onto h '((1 1)))) (cons -2 (projection-onto h '((1 -1)))))))
    (loop for (a . x) in pairs
          do (expect (equal-elements-p h (cdr (assoc (orthocomplement finite a) pairs))
                                       (orthocomplement h x)))
             (loop for (b . y) in pairs
                   do (expect-equal (leq finite a b) (leq h x y))
                      (expect (equal-elements-p h (cdr (assoc (meet finite a b) pairs)) (meet h x y)))
                      (expect-equal (and (commutes-p finite a b) t) (commutes-p h x y))
                      (loop for (c . z) in pairs
                            do (expect-equal (and (in-join-p finite c a b) t) (in-join-p h z x y))
                               (expect-equal (and (member c (join-set finite a b)) t)
                                             (and (in-join-p finite c a b) t)))))))

(deftest check-2-against-echelon-forms
    (:suite roadmap-checks :trials 300 :evidence (:max-failure-rate 1/50)
     :claim "On drawn subspaces of up to four factors, tensor trains give the span, meet, orthocomplement, order, commutation, hyperjoin, equality and projector of echelon forms computed without them")
  (with-factors ((encoding (encodings))
                 (system (systems 3 :max-dimension 16)))
    (destructuring-bind (factors width spaces) system
      (let* ((h (make-projection-hyperlattice factors :encoding encoding))
             (l (make-projection-lattice factors :encoding encoding))
             (models (mapcar (lambda (space) (row-echelon space width)) spaces))
             (elements (mapcar (lambda (space) (projection-onto h space)) spaces)))
        (loop for a in models
              for x in elements
              do (expect-equal a (range-of x))
                 (expect-equal (length a) (projection-rank x))
                 (expect-equal (space-perp a width) (range-of (orthocomplement h x)))
                 (expect (equal-elements-p h (orthocomplement h x)
                                           (projection-onto h (space-perp a width)))
                         "an orthocomplement is the projection made from its own basis")
                 (expect (matrix-equal-p (space-projector a width) (projection-matrix x)))
                 (loop for b in models
                       for y in elements
                       for span = (space-span a b width)
                       do (expect-equal span (range-of (join l x y)))
                          (expect-equal (space-meet a b width) (range-of (meet h x y)))
                          (expect-equal (equal span b) (leq h x y))
                          (expect-equal (and (equal span b) (not (equal a b))) (lt h x y))
                          (expect-equal (equal a b) (equal-elements-p h x y))
                          (expect-equal (equal a b) (= (element-key h x) (element-key h y)))
                          (expect-equal (equal span b) (orthogonal-p h x (orthocomplement h y)))
                          (let ((p (space-projector a width)) (q (space-projector b width)))
                            (expect-equal (matrix-equal-p (times p q) (times q p))
                                          (commutes-p h x y)))
                          (loop for c in models
                                for z in elements
                                do (expect-equal (in-space-join-p c a b width)
                                                 (in-join-p h z x y)))))))))

(deftest check-2-a-round-trip
    (:suite roadmap-checks :trials 300 :evidence (:max-failure-rate 1/50)
     :claim "A drawn projection and a drawn list of vectors come back from their streams, a decoded basis is the list it was made from, and the canonical form does not depend on the vectors given")
  (with-factors ((encoding (encodings))
                 (system (systems 2)))
    (destructuring-bind (factors width (space other)) system
      (let* ((h (make-projection-hyperlattice factors :encoding encoding))
             (x (projection-onto h space))
             (octets (octets-of (lambda (sink) (write-element h x sink)))))
        (expect (every (lambda (octet) (typep octet '(unsigned-byte 8))) octets))
        (expect (equal-elements-p h x (read-element h (source-of octets))))
        (let ((basis (encode-basis encoding factors other)))
          (expect-equal (length other) (basis-size basis))
          (expect-equal other (decode-basis basis))
          (expect-equal other
                        (decode-basis (read-basis encoding
                                                  (source-of (octets-of (lambda (sink) (write-basis basis sink)))))))
          (expect (basis-equal-p (canonical-form basis)
                                 (canonical-form (encode-basis encoding factors
                                                               (row-echelon other width))))))))))

(deftest check-2-operations-of-an-encoding
    (:suite roadmap-checks :trials 300 :evidence (:max-failure-rate 1/50)
     :claim "Appending, combining, inner products and tensor products of drawn trains are those of the lists of numbers they encode")
  (with-factors ((encoding (encodings))
                 (system (systems 2 :max-dimension 6)) (seed (integers 0 1000000)))
    (destructuring-bind (factors width (as bs)) system
      (let ((a (encode-basis encoding factors as))
            (b (encode-basis encoding factors bs))
            (prng (make-prng seed)))
        (expect-equal (append as bs) (decode-basis (append-bases a b)))
        (let ((products (inner-products a b)))
          (expect-equal (list (length as) (length bs)) (array-dimensions products))
          (expect (loop for u in as
                        for i from 0
                        always (loop for v in bs
                                     for j from 0
                                     always (= (scalar-product u v) (aref products i j))))))
        (let ((weights (loop repeat 2 collect (drawn-vector prng (length as) 3))))
          (expect-equal (loop for row in weights
                              collect (loop for j below width
                                            collect (loop for c in row
                                                          for v in as
                                                          sum (* c (nth j v)))))
                        (decode-basis (combine-basis (matrix-of-rows weights (length as)) a))))
        (let ((product (tensor-basis a b)))
          (expect-equal (append factors factors) (factor-dimensions product))
          (expect-equal (loop for u in as
                              nconc (loop for v in bs
                                          collect (loop for p in u
                                                        nconc (loop for q in v collect (* p q)))))
                        (decode-basis product)))))))

(deftest check-2-product-vectors
    (:suite roadmap-checks :trials 300 :evidence (:max-failure-rate 1/50)
     :claim "A product vector is the vector of the products of the entries, and a superposition of encoded and listed vectors is their sum")
  (with-factors ((encoding (encodings))
                 (seed (integers 0 1000000)))
    (let* ((prng (make-prng seed))
           (factors (nth (prng-below prng 8) *factorizations*))
           (width (reduce #'* factors))
           (h (make-projection-hyperlattice factors :encoding encoding))
           (parts (mapcar (lambda (d) (drawn-vector prng d 3)) factors))
           (whole (reduce (lambda (u v) (loop for p in u nconc (loop for q in v collect (* p q)))) parts))
           (listed (drawn-vector prng width 3)))
      (expect-equal (list whole) (decode-basis (product-vector h parts)))
      (expect-equal (list (mapcar (lambda (p q) (- (* 2 p) (* #C(0 1) q))) whole listed))
                    (decode-basis (superpose h '(2 #C(0 -1)) (list (product-vector h parts) listed)))))))

(deftest an-index-agrees-with-the-order
    (:suite roadmap-checks :trials 300 :evidence (:max-failure-rate 1/50)
     :claim "An index of drawn projections holds each of them once, and its order is theirs in every pair")
  (with-factors ((encoding (encodings))
                 (system (systems 9 :max-dimension 6)))
    (destructuring-bind (factors width spaces) system
      (let* ((h (make-projection-hyperlattice factors :encoding encoding))
             (index (make-projection-index h))
             (models (mapcar (lambda (space) (row-echelon space width)) spaces))
             (positions (mapcar (lambda (space) (nth-value 0 (store-element index (projection-onto h space))))
                                spaces)))
        (expect-equal (length (remove-duplicates models :test #'equal)) (cardinality index))
        (loop for a in models
              for i in positions
              do (expect-equal a (range-of (stored-element index i)))
                 (loop for b in models
                       for j in positions
                       do (expect-equal (equal a b) (= i j))
                          (expect-equal (equal b (space-span a b width)) (leq index i j))))
        (dolist (cover (covers index))
          (expect (lt index (car cover) (cdr cover)))
          (expect (notany (lambda (k) (and (lt index (car cover) k) (lt index k (cdr cover))))
                          (elements index))))))))
