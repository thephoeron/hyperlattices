;;;; tests/projection-hyperlattice/composites.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/projection-hyperlattice-test)

;;; Composites, against Kronecker products and partial traces written out.

(defun partial-trace (matrix factors positions)
  "The partial trace of MATRIX over the factors not in POSITIONS, summed entry by
entry over the digits of rows and columns that agree in them."
  (labels ((digits (index)
             (let ((digits '()))
               (dolist (d (reverse factors) digits)
                 (multiple-value-bind (rest digit) (floor index d)
                   (push digit digits)
                   (setf index rest)))))
           (kept (digits)
             (let ((index 0))
               (dolist (k positions index)
                 (setf index (+ (nth k digits) (* index (nth k factors)))))))
           (traced (digits)
             (loop for digit in digits
                   for k from 0
                   unless (member k positions) collect digit)))
    (let* ((n (reduce #'* (mapcar (lambda (k) (nth k factors)) positions)))
           (result (make-array (list n n) :initial-element 0)))
      (dotimes (row (array-dimension matrix 0) result)
        (dotimes (column (array-dimension matrix 1))
          (let ((r (digits row)) (c (digits column)))
            (when (equal (traced r) (traced c))
              (incf (aref result (kept r) (kept c)) (aref matrix row column)))))))))

(defparameter *two-qubits* (make-projection-hyperlattice '(2 2)) "The events of two qubits.")

(defparameter *bell*
  (make-projection-quantum-hyperlattice *two-qubits* '((1 1 0 0 1)))
  "The Bell state (|00> + |11>)/sqrt 2.")

(defun spin-event (cosine sine)
  "The event \"up\" of a qubit along the axis with COSINE along z and SINE along x."
  (projection-onto (make-projection-hyperlattice 2)
                   (if (= -1 cosine) '((0 1)) (list (list (+ 1 cosine) sine)))))

(defun correlation (state first second)
  "The mean product of the outcomes 1 and -1 of FIRST and SECOND, axes given as
lists of a cosine and a sine, in the STATE of two qubits."
  (let ((h (make-projection-hyperlattice 2))
        (p (apply #'spin-event first))
        (q (apply #'spin-event second)))
    (flet ((value (x y) (probability state (tensor-product x y))))
      (+ (value p q)
         (value (orthocomplement h p) (orthocomplement h q))
         (- (value p (orthocomplement h q)))
         (- (value (orthocomplement h p) q))))))

(deftest check-5-a-bell-state
    (:suite roadmap-checks
     :claim "The Bell state has correlations a.b between axes in the z-x plane, a CHSH value of 82/29 at rational axes, below 2 sqrt 2 and above 2, and gives each qubit the state 1/2")
  (let ((z '(1 0)) (x '(0 1)) (u '(20/29 21/29)) (v '(20/29 -21/29)))
    (dolist (a (list z x u v '(-1 0)))
      (dolist (b (list z x u v '(3/5 4/5)))
        (expect-equal (+ (* (first a) (first b)) (* (second a) (second b)))
                      (correlation *bell* a b))))
    (let ((chsh (+ (correlation *bell* z u) (correlation *bell* z v)
                   (correlation *bell* x u) (- (correlation *bell* x v)))))
      (expect-equal 82/29 chsh)
      (expect (< 4 (* chsh chsh) 8))))
  (let ((half (make-projection-quantum-hyperlattice (make-projection-hyperlattice 2)
                                                    (matrix '((1/2 0) (0 1/2))))))
    (expect (equal-states-p half (reduced-state *bell* '(0))))
    (expect (equal-states-p half (reduced-state *bell* '(1))))
    (expect (equal-states-p *bell* (reduced-state *bell* '(0 1))))
    ;; The parts do not determine the whole.
    (expect (not (equal-states-p *bell* (tensor-product half half)))))
  (expect-equal '(2) (schmidt-ranks *bell*))
  (expect-equal '(1) (schmidt-ranks (projection-onto *two-qubits* '((1 1 1 1))))))

(deftest check-5-an-entangled-event-in-a-join
    (:suite known-answers
     :claim "The Bell ray is in the join of |00> and |11>, is below no product event but 1 (x) 1, and tells the Bell state from the mixture of |00> and |11> that has the same probabilities along z")
  (let* ((h (make-projection-hyperlattice 2))
         (zero (projection-onto h '((1 0))))
         (one (projection-onto h '((0 1))))
         (both-zero (tensor-product zero zero))
         (both-one (tensor-product one one))
         (event (state-support *bell*))
         (mixture (make-projection-quantum-hyperlattice *two-qubits* '((1/2 1 0 0 0) (1/2 0 0 0 1)))))
    (expect (equal-elements-p *two-qubits* both-zero (projection-onto *two-qubits* '((1 0 0 0)))))
    (expect (in-join-p *two-qubits* event both-zero both-one))
    (dolist (x (list zero one (projection-onto h '((1 1)))))
      (expect (not (leq *two-qubits* event (tensor-product x (top h)))))
      (expect (not (leq *two-qubits* event (tensor-product (top h) x)))))
    (expect (leq *two-qubits* event (tensor-product (top h) (top h))))
    (dolist (x (list zero one))
      (dolist (y (list zero one))
        (expect-equal (probability mixture (tensor-product x y))
                      (probability *bell* (tensor-product x y)))))
    (expect-equal '(1 1/2) (list (probability *bell* event) (probability mixture event)))
    (expect-equal '(1/2 1/4) (list (decoherence *bell* both-zero event) (decoherence mixture both-zero event)))
    ;; After |0> is found on the first qubit, the second is in |0>.
    (expect (equal-states-p (make-projection-quantum-hyperlattice h '((1 1 0)))
                            (reduced-state (conditional-state *bell* (tensor-product zero (top h))) '(1))))))

(deftest check-5-composites
    (:suite roadmap-checks :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "For two drawn systems the events p (x) q have the Kronecker products of their projectors, and in the product of two states s and D multiply, each part keeps its state, and p (x) 1 has the probability of p")
  (with-factors ((one (systems 2 :max-dimension 4)) (two (systems 2 :max-dimension 4))
                 (seed (integers 0 1000000)))
    (destructuring-bind ((factors-1 width-1 spaces-1) (factors-2 width-2 spaces-2)) (list one two)
      (let* ((prng (make-prng seed))
             (h (make-projection-hyperlattice factors-1))
             (k (make-projection-hyperlattice factors-2))
             (both (tensor-product h k))
             (s (make-projection-quantum-hyperlattice h (drawn-mixture prng width-1)))
             (r (make-projection-quantum-hyperlattice k (drawn-mixture prng width-2)))
             (state (tensor-product s r)))
        (expect-equal (append factors-1 factors-2) (factor-dimensions both))
        (expect (matrix-equal-p (kronecker (density-matrix s) (density-matrix r)) (density-matrix state)))
        (destructuring-bind ((p p*) (q q*))
            (list (mapcar (lambda (space) (projection-onto h space)) spaces-1)
                  (mapcar (lambda (space) (projection-onto k space)) spaces-2))
          (let ((product (tensor-product p q)))
            (expect (element-p both product))
            (expect (matrix-equal-p (kronecker (projection-matrix p) (projection-matrix q))
                                    (projection-matrix product)))
            (expect-equal (* (projection-rank p) (projection-rank q)) (projection-rank product))
            (expect (equal-elements-p both product
                                      (meet both (tensor-product p (top k)) (tensor-product (top h) q))))
            (expect-equal (* (probability s p) (probability r q)) (probability state product))
            (expect-equal (* (decoherence s p p*) (decoherence r q q*))
                          (decoherence state product (tensor-product p* q*))))
          (expect-equal (probability s p) (probability state (tensor-product p (top k)))))
        (let ((n (length factors-1)))
          (expect (equal-states-p s (reduced-state state (loop for i below n collect i))))
          (expect (equal-states-p r (reduced-state state (loop for i from n below (length (factor-dimensions both))
                                                               collect i)))))))))

(deftest check-5-reduced-states
    (:suite roadmap-checks :trials 300 :evidence (:max-failure-rate 1/50)
     :claim "For drawn states of up to four factors and any choice of factors to keep, the reduced state is the partial trace, and gives an event of the part what the whole gives it")
  (with-factors ((encoding (encodings))
                 (system (systems 2 :max-dimension 16)) (choice (integers 1 15)) (seed (integers 0 1000000)))
    (destructuring-bind (factors width (space other)) system
      (declare (ignore other))
      (let* ((l (make-projection-lattice factors :encoding encoding))
             (state (make-projection-quantum-hyperlattice l (drawn-mixture (make-prng seed) width)))
             (count (length factors))
             (positions (or (loop for k below count when (logbitp k choice) collect k)
                            (list (1- count))))
             (part (reduced-state state positions)))
        (expect-equal 'projection-quantum-lattice (class-name (class-of part)))
        (expect-equal (mapcar (lambda (k) (nth k factors)) positions) (factor-dimensions part))
        (expect (matrix-equal-p (partial-trace (density-matrix state) factors positions)
                                (density-matrix part)))
        (when (and (equal positions (loop for k below (length positions) collect k))
                   (< (length positions) count))
          (let* ((n (reduce #'* (factor-dimensions part)))
                 (x (projection-onto part (mapcar (lambda (v) (subseq v 0 n)) space)))
                 (rest (make-projection-lattice (nthcdr (length positions) factors)
                                                :encoding encoding)))
            (expect-equal (probability state (tensor-product x (top rest))) (probability part x))))))))

(deftest check-both-ways-to-a-part
    (:suite roadmap-checks :trials 120
     :claim "A tensor train gives the state of a part by both of its ways, with one operator for each two lists of values that stay and with vectors, for a drawn mixture of entangled vectors")
  (with-factors ((system (entangled-systems)))
    (destructuring-bind (factors width seed) system
      (let* ((prng (make-prng seed))
             (positions (or (loop for k below (length factors)
                                  when (zerop (prng-below prng 2)) collect k)
                            (list (prng-below prng (length factors)))))
             (mixture (drawn-mixture prng width))
             (state (make-projection-quantum-hyperlattice (make-projection-hyperlattice factors)
                                                          mixture))
             (expected (partial-trace (mixture-matrix mixture) factors positions)))
        (dolist (most '(0 1000))
          (let ((hyperlattices/tensor-train::*most-values-kept* most))
            (expect (matrix-equal-p expected (density-matrix (reduced-state state positions))))))))))

(deftest check-5-split-bases
    (:suite roadmap-checks :trials 300 :evidence (:max-failure-rate 1/50)
     :claim "Each vector of a drawn train is the sum of products of the two parts of a split, as numbered, and the Schmidt ranks of a drawn vector are the ranks of its matrices of coefficients")
  (with-factors ((encoding (encodings))
                 (system (systems 1 :max-dimension 16)) (cut (integers 0 100)) (seed (integers 0 1000000)))
    (destructuring-bind (factors width (space)) system
      (let ((count (length factors))
            (vector (loop with prng = (make-prng seed)
                          for v = (drawn-vector prng width 1) unless (every #'zerop v) return v)))
        (when (< 1 count)
          (let ((basis (encode-basis encoding factors space))
                (cut (1+ (mod cut (1- count)))))
            (multiple-value-bind (left right) (split-basis basis cut)
              (expect-equal (subseq factors 0 cut) (factor-dimensions left))
              (expect-equal (nthcdr cut factors) (factor-dimensions right))
              (let ((ls (decode-basis left)) (rs (decode-basis right)))
                (expect-equal space
                              (loop for i below (length space)
                                    collect (let ((sum (make-list width :initial-element 0)))
                                              (loop for r in rs
                                                    for l in (nthcdr (* i (length rs)) ls)
                                                    do (setf sum (mapcar #'+ sum (loop for a in l nconc (loop for b in r collect (* a b))))))
                                              sum)))))))
        (let ((h (make-projection-hyperlattice factors :encoding encoding)))
          (expect-equal (loop for k from 1 below count
                              for columns = (reduce #'* (nthcdr k factors))
                              collect (length (row-echelon (loop for start from 0 below width by columns
                                                                 collect (subseq vector start (+ start columns)))
                                                           columns)))
                        (schmidt-ranks (projection-onto h (list vector)))))))))

(deftest check-6-one-order
    (:suite roadmap-checks :trials 60 :evidence (:max-failure-rate 1/20)
     :claim "tr(p R q) on one qubit and tr(q S p) on another multiply to a form that is not 0 on some orthogonal pair of entangled rays, for drawn pure states R and S, while with equal orders it is 0 on all of them")
  (with-factors ((seed (integers 0 1000000)))
    (let ((prng (make-prng seed)))
      (flet ((ray (n) (loop for v = (loop repeat n collect (drawn-number prng 2))
                            unless (every #'zerop v) return v))
             (unit (i j) (let ((m (make-array '(2 2) :initial-element 0))) (setf (aref m i j) 1) m))
             (forward (density p q) (matrix-trace (times p density q)))
             (backward (density p q) (matrix-trace (times q density p))))
        (let ((r (projector-on (ray 2))) (s (projector-on (ray 2))))
          (flet ((form (second p q)
                   ;; the bilinear form that is the product on product events
                   (loop for a below 4
                         sum (loop for b below 4
                                   sum (loop for c below 4
                                             sum (loop for d below 4
                                                       sum (* (aref p a b) (aref q c d)
                                                              (forward r (unit (floor a 2) (floor b 2))
                                                                       (unit (floor c 2) (floor d 2)))
                                                              (funcall second s (unit (mod a 2) (mod b 2))
                                                                       (unit (mod c 2) (mod d 2))))))))))
            (let ((pairs (loop repeat 6
                               collect (let* ((u (ray 4)) (w (ray 4))
                                              (v (mapcar (lambda (a b) (- (* (scalar-product u u) a)
                                                                          (* (scalar-product u w) b)))
                                                         w u)))
                                         (list (projector-on u)
                                               (if (every #'zerop v) (projector-on u) (projector-on v)))))))
              (setf pairs (remove-if (lambda (pair) (apply #'matrix-equal-p pair)) pairs))
              (expect (loop for (p q) in pairs always (zerop (form #'forward p q))))
              (expect (loop for (p q) in pairs thereis (/= 0 (form #'backward p q)))))))))))

(deftest check-7-composites-of-sixty-four-qubits
    (:suite roadmap-checks
     :claim "Two registers of 32 qubits combine to 64, a GHZ state of them gives any two qubits the even mixture of |00> and |11>, and finding |0> on one qubit leaves the others in |0...0>")
  (let* ((h (make-projection-hyperlattice (make-list 32 :initial-element 2)))
         (both (tensor-product h h))
         (zeros (qubits 32 '(1 0)))
         (ones (qubits 32 '(0 1)))
         (x (projection-onto h (list zeros)))
         (y (projection-onto h (list ones)))
         (ghz (make-projection-quantum-hyperlattice
               both (superpose both '(1 1) (list (qubits 64 '(1 0)) (qubits 64 '(0 1)))))))
    (expect (equal-elements-p both (tensor-product x x) (projection-onto both (list (qubits 64 '(1 0))))))
    (expect (in-join-p both (state-support ghz) (tensor-product x x) (tensor-product y y)))
    (expect-equal (- (expt 2 64) 1) (projection-rank (orthocomplement both (tensor-product x y))))
    (expect-signals hyperlattice-error (schmidt-ranks (orthocomplement both (tensor-product x y))))
    (expect (equal-elements-p both (top both) (tensor-product (top h) (top h))))
    (expect (equal-elements-p both (bottom both) (tensor-product (top h) (bottom h))))
    (expect-equal (make-list 63 :initial-element 2) (schmidt-ranks ghz))
    (dolist (positions '((0 1) (5 40) (62 63)))
      (expect (equal-states-p (make-projection-quantum-hyperlattice *two-qubits* '((1/2 1 0 0 0) (1/2 0 0 0 1)))
                              (reduced-state ghz positions))))
    (expect (equal-states-p (make-projection-quantum-hyperlattice h zeros)
                            (reduced-state (conditional-state ghz (tensor-product x x))
                                           (loop for k from 32 below 64 collect k))))))

(defclass other-train (tensor-train) ()
  (:documentation "A tensor train under another name, for projections in two encodings."))

(deftest refusals-of-composites
    (:suite hardening
     :claim "A state with none, two kinds of join, two encodings, a projection with a structure, and positions that are no increasing list of factors signal errors, and so does a Schmidt rank of anything but a ray")
  (let ((h (make-projection-hyperlattice 2))
        (l (make-projection-lattice 2)))
    (expect-signals hyperlattice-error (tensor-product h l))
    (expect-signals hyperlattice-error (tensor-product *bell* *two-qubits*))
    (expect-signals hyperlattice-error (tensor-product *two-qubits* *bell*))
    (expect-signals hyperlattice-error (tensor-product *bell* (meet-lattice *bell*)))
    (expect-signals error (tensor-product h (top h)))
    (let ((x (projection-onto l '((1 0))))
          (y (projection-onto l '((1 0)))))
      (change-class (slot-value y 'hyperlattices/projection-hyperlattice::basis) 'other-train)
      (expect-signals hyperlattice-error (tensor-product x y)))
    (dolist (positions '(() (2) (-1) (1 0) (0 0) (0 . 1) 0 (a)))
      (expect-signals hyperlattice-error (reduced-state *bell* positions)))
    (expect-signals type-error (reduced-state *two-qubits* '(0)))
    (expect-signals hyperlattice-error (schmidt-ranks (top *two-qubits*)))
    (expect-signals hyperlattice-error (schmidt-ranks (bottom *two-qubits*)))
    (expect-signals hyperlattice-error (schmidt-ranks (reduced-state *bell* '(0))))
    (expect-equal '() (schmidt-ranks (spin-event 1 0)))
    (expect-equal 'projection-lattice (class-name (class-of (tensor-product l l))))
    (let ((state (make-projection-quantum-hyperlattice l '((1 1 0)))))
      (expect-equal 'projection-quantum-lattice (class-name (class-of (tensor-product state state)))))))
