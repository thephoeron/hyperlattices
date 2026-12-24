;;;; tests/projection-hyperlattice/wide-states.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/projection-hyperlattice-test)

;;; The matrices under the trains against sums and eliminations on lists, and maps on many
;;; qubits against vectors kept as tables of the numbers that are not 0.

(defsuite faster-maps :parent all
  :documentation "The checks of ROADMAP.md, milestone 2.3.0, on the same map.")

;;; Matrices

(defun drawn-fraction (prng)
  "A drawn rational or complex rational. Some are 0, and some have denominators of twenty
digits."
  (flet ((part ()
           (/ (- (prng-below prng 9) 4)
              (case (prng-below prng 8)
                ((0 1 2 3) 1)
                ((4 5 6) (1+ (prng-below prng 6)))
                (t (+ (expt 10 19) (prng-below prng 1000)))))))
    (case (prng-below prng 6)
      ((0 1) 0)
      ((2 3) (part))
      (t (complex (part) (part))))))

(defun drawn-rows (prng height width)
  "HEIGHT lists of WIDTH drawn numbers. Some lists depend on the ones before."
  (let ((rows '()))
    (dotimes (i height (nreverse rows))
      (push (if (and rows (zerop (prng-below prng 4)))
                (let ((c (drawn-fraction prng))
                      (other (nth (prng-below prng (length rows)) rows)))
                  (mapcar (lambda (x y) (+ (* c x) y)) (first rows) other))
                (loop repeat width collect (drawn-fraction prng)))
            rows))))

(defun rows-of-matrix (matrix)
  "The rows of MATRIX as lists."
  (loop for i below (array-dimension matrix 0)
        collect (loop for j below (array-dimension matrix 1) collect (aref matrix i j))))

(defun rows-times (a b width)
  "The product of the matrices with the lists of rows A and B, of WIDTH columns."
  (loop for row in a
        collect (reduce (lambda (u v) (mapcar #'+ u v))
                        (loop for x in row
                              for other in b
                              collect (mapcar (lambda (y) (* x y)) other))
                        :initial-value (make-list width :initial-element 0))))

(deftest check-products-of-matrices
    (:suite faster-maps :trials 300 :evidence (:max-failure-rate 1/90)
     :claim "The product of drawn matrices, with the first in one to three blocks, has the numbers of the sums of products, in lowest terms, and neither matrix is changed")
  (with-factors ((rows (integers 0 4)) (inner (integers 0 4)) (columns (integers 0 4))
                 (blocks (integers 1 3)) (seed (integers 0 1000000)))
    (let* ((prng (make-prng seed))
           (parts (loop repeat blocks collect (drawn-rows prng rows inner)))
           (left (apply #'mapcar #'append parts))
           (right (drawn-rows prng inner columns))
           (a (matrix-of-rows left (* blocks inner)))
           (b (matrix-of-rows right columns))
           (product (hyperlattices/matrices:%product a b blocks)))
      (expect-equal (list rows (* blocks columns)) (array-dimensions product))
      (expect-equal (apply #'mapcar #'append
                           (loop for part in parts collect (rows-times part right columns)))
                    (rows-of-matrix product))
      (expect-equal left (rows-of-matrix a))
      (expect-equal right (rows-of-matrix b)))))

(deftest check-eliminations
    (:suite faster-maps :trials 300 :evidence (:max-failure-rate 1/90)
     :claim "The reduced row echelon form of drawn dependent rows has the numbers and pivots of an elimination on lists, does not change its argument, and is its own form")
  (with-factors ((height (integers 0 6)) (width (integers 0 7)) (seed (integers 0 1000000)))
    (let* ((rows (drawn-rows (make-prng seed) height width))
           (matrix (matrix-of-rows rows width))
           (model (row-echelon rows width))
           (places (mapcar (lambda (row) (position 0 row :test-not #'eql)) model)))
      (multiple-value-bind (echelon pivots) (hyperlattices/matrices:%echelon matrix)
        (expect-equal model (rows-of-matrix echelon))
        (expect-equal places pivots)
        (expect-equal rows (rows-of-matrix matrix))
        (multiple-value-bind (again same-pivots) (hyperlattices/matrices:%echelon echelon)
          (expect (eq echelon again))
          (expect-equal places same-pivots))))))

(deftest a-sum-with-a-product
    (:suite known-answers
     :claim "S + X Y is right when any of them is 0 or 1")
  (let ((numbers (list 0 1 -1 2 1/3 #C(0 1) #C(1/2 -3))))
    (dolist (s numbers)
      (dolist (x numbers)
        (dolist (y numbers)
          ;; Through FUNCALL, so that this is the function and not its inline copy.
          (expect-equal (+ s (* x y))
                        (funcall (fdefinition 'hyperlattices/matrices:%plus-product) s x y)))))))

(deftest matrices-of-other-array-types
    (:suite known-answers
     :claim "Adjustable, displaced and specialized arrays are multiplied and reduced like any other")
  (let ((numbers (make-array 6 :element-type '(unsigned-byte 8) :initial-contents '(9 9 1 2 3 4))))
    (dolist (a (list (make-array '(2 2) :element-type '(unsigned-byte 8)
                                        :initial-contents '((1 2) (3 4)))
                     (make-array '(2 2) :adjustable t :initial-contents '((1 2) (3 4)))
                     (make-array '(2 2) :element-type '(unsigned-byte 8)
                                        :displaced-to numbers :displaced-index-offset 2)))
      (expect-equal '((7 10) (15 22)) (rows-of-matrix (hyperlattices/matrices:%product a a)))
      (expect-equal '((1 0) (0 1)) (rows-of-matrix (hyperlattices/matrices:%echelon a)))
      (expect-equal '((2) (4)) (rows-of-matrix (hyperlattices/matrices:%columns a '(1))))
      (expect-equal '((1 2) (3 4))
                    (decode-basis (combine-basis a (encode-basis 'tensor-train '(2)
                                                                 '((1 0) (0 1)))))))))

(deftest refusal-of-numbers-that-are-not-exact
    (:suite hardening
     :claim "A weight that is a floating-point number, or has a part that is one, signals TYPE-ERROR")
  (let ((basis (encode-basis 'tensor-train '(2 2) '((1 2 3 4) (0 1 1 0)))))
    (dolist (weight (list 0.5 1.0 #C(0.5 1.0)))
      (expect-signals type-error (combine-basis (matrix-of-rows (list (list weight 1)) 2) basis)))))

;;; Vectors of many qubits
;;;
;;; The model of a vector is a hash table from the number whose bits are the values of the
;;; qubits, the first qubit first, to the entry, for the entries that are not 0.

(defun table-image (terms table count)
  "The table of the image of the vector with TABLE, of COUNT qubits, under the map with
TERMS, entry by entry."
  (let ((image (make-hash-table)))
    (dolist (term terms)
      (maphash (lambda (place number)
                 (let ((parts (list (cons place number))))
                   (loop for (qubit . matrix) in term
                         for bit = (- count 1 qubit)
                         do (setf parts
                                  (loop for (place . number) in parts
                                        for old = (ldb (byte 1 bit) place)
                                        append (loop for new below 2
                                                     for x = (aref matrix new old)
                                                     unless (eql x 0)
                                                       collect (cons (dpb new (byte 1 bit) place)
                                                                     (* x number))))))
                   (loop for (place . number) in parts
                         do (incf (gethash place image 0) number))))
               table))
    (maphash (lambda (place number)
               (when (eql number 0) (remhash place image)))
             image)
    image))

(defun table-product (first second)
  "The inner product of the vectors with the tables FIRST and SECOND."
  (let ((sum 0))
    (maphash (lambda (place number)
               (incf sum (* (conjugate number) (gethash place second 0))))
             first)
    sum))

(defun bits-vector (place count)
  "The one vector of COUNT qubits that is 1 at PLACE, as a train."
  (encode-product 'tensor-train (make-list count :initial-element 2)
                  (loop for bit from (1- count) downto 0
                        collect (if (logbitp bit place) '(0 1) '(1 0)))))

(defun drawn-qubits (prng count amount)
  "AMOUNT different qubits among COUNT."
  (loop with left = (loop for k below count collect k)
        repeat amount
        for k = (nth (prng-below prng (length left)) left)
        do (setf left (remove k left))
        collect k))

(defun drawn-far-terms (prng count spread-p)
  "The terms of a drawn map on one to three of COUNT qubits, as far apart as it happens. Only
with SPREAD-P may it double the entries that are not 0."
  (destructuring-bind (a b c) (drawn-qubits prng count 3)
    (let ((one (matrix '((0 0) (0 1)))))
      (ecase (prng-below prng (if spread-p 10 7))
        (0 (controlled-x (list a) b))
        (1 (controlled-x (list a b) c))
        ;; A phase for two qubits that are both 1.
        (2 (list '() (list (cons a one) (cons b (matrix '((0 0) (0 -2)))))))
        ;; Diagonal matrices, which only scale.
        (3 (list (list (cons a (matrix '((1 0) (0 #C(0 1))))) (cons b (matrix '((2/3 0) (0 -1)))))))
        ;; An exchange of two qubits, with four terms.
        (4 (let ((up (matrix '((0 1) (0 0)))) (down (matrix '((0 0) (1 0)))))
             (list (list (cons a (matrix '((1 0) (0 0)))) (cons b (matrix '((1 0) (0 0)))))
                   (list (cons a up) (cons b down))
                   (list (cons a down) (cons b up))
                   (list (cons a one) (cons b one)))))
        (5 (list (list (cons a (matrix '((0 1) (#C(0 1) 0)))))))
        ;; A map that loses rank.
        (6 (if (zerop (prng-below prng 3))
               (list (list (cons a one)))
               (list '() (list (cons a one) (cons c one)))))
        ((7 8) (list (list (cons a (matrix '((1 1) (1 -1)))))))
        (9 (list (list (cons a (matrix '((3/5 -4/5) (4/5 3/5)))) (cons b one))
                 (list (cons b (matrix '((1 0) (0 0)))))))))))

(defun drawn-start (prng count)
  "A place among the numbers of COUNT bits with long runs of equal bits."
  (let ((place 0) (value (prng-below prng 2)))
    (dotimes (k count place)
      (when (zerop (prng-below prng 12))
        (setf value (- 1 value)))
      (setf place (+ (* 2 place) value)))))

(defun entry-in (basis weights place count)
  "Entry PLACE of the sum of the vectors of BASIS, of COUNT qubits, times the list WEIGHTS."
  (let ((entries (inner-products (bits-vector place count) basis)))
    (loop for weight in weights
          for i from 0
          sum (* weight (aref entries 0 i)))))

(deftest check-maps-on-many-qubits
    (:suite faster-maps :trials 120 :evidence (:max-failure-rate 1/40)
     :claim "Up to 24 drawn maps on far qubits among 12 to 40 take one or two vectors to the trains, in canonical form, and the matrices X with every entry and every inner product of tables of the entries that are not 0")
  (with-factors ((count (integers 12 40)) (size (integers 1 2)) (length (integers 1 24))
                 (seed (integers 0 1000000)))
    (let* ((prng (make-prng seed))
           (factors (make-list count :initial-element 2))
           (places (loop with first = (drawn-start prng count)
                         for place = first then (logxor first (ash 1 (prng-below prng count)))
                         repeat size collect place))
           (tables (loop for place in places
                         collect (let ((table (make-hash-table)))
                                   (setf (gethash place table) 1)
                                   table)))
           ;; The vector with the least place comes first in canonical form.
           (basis (canonical-form (reduce #'append-bases
                                          (loop for place in places
                                                collect (bits-vector place count)))))
           ;; Table j is the sum over i of weight i of list j times vector i of BASIS.
           (weights (cond ((= size 1) '((1)))
                          ((< (first places) (second places)) '((1 0) (0 1)))
                          (t '((0 1) (1 0))))))
      (loop repeat length
            until (every (lambda (table) (zerop (hash-table-count table))) tables)
            do (let ((terms (drawn-far-terms prng count
                                             (every (lambda (table) (< (hash-table-count table) 32))
                                                    tables))))
                 (multiple-value-bind (next change)
                     (hyperlattices/internals:%canonical-image (make-linear-map factors terms) basis)
                   (setf tables (loop for table in tables collect (table-image terms table count))
                         weights (loop for list in weights
                                       collect (loop for k below (basis-size next)
                                                     collect (loop for weight in list
                                                                   for i from 0
                                                                   sum (* (aref change k i) weight))))
                         basis next))))
      (expect (basis-equal-p (canonical-form basis) basis))
      (loop for table in tables
            for list in weights
            do (expect (loop for place being the hash-keys of table using (hash-value number)
                             always (= number (entry-in basis list place count)))))
      (let ((products (inner-products basis basis)))
        (loop for first in tables
              for u in weights
              do (loop for second in tables
                       for v in weights
                       do (expect-equal (table-product first second)
                                        (loop for x in u
                                              for i from 0
                                              sum (loop for y in v
                                                        for j from 0
                                                        sum (* (conjugate x) y
                                                               (aref products i j)))))))))))

(deftest equal-neighbours-are-one-object
    (:suite known-answers
     :claim "The state |0...0> + |1...1> of 200 qubits, made by X on each qubit with the first as its control, keeps at most 4 different cores, and a phase on one of its qubits adds none")
  (let* ((count 200)
         (factors (make-list count :initial-element 2))
         (basis (bits-vector 0 count)))
    (flet ((apply-terms (terms)
             (setf basis (hyperlattices/internals:%canonical-image
                          (make-linear-map factors terms) basis)))
           (different-cores ()
             (length (remove-duplicates (hyperlattices/tensor-train::tensor-train-cores basis)))))
      (apply-terms (list (list (cons 0 (matrix '((1 1) (1 -1)))))))
      (loop for k from 1 below count
            do (apply-terms (controlled-x '(0) k)))
      (expect-equal (make-list (1- count) :initial-element 2) (cut-sizes basis))
      (expect-equal '(1 1 0) (loop for place in (list 0 (1- (expt 2 count)) 1)
                                   collect (entry-in basis '(1) place count)))
      (expect (<= (different-cores) 4))
      (apply-terms (list (list (cons 100 (matrix '((1 0) (0 #C(0 1))))))))
      (expect-equal '(1 #C(0 1)) (loop for place in (list 0 (1- (expt 2 count)))
                                       collect (entry-in basis '(1) place count)))
      (expect (<= (different-cores) 4)))))

;;; Several maps in turn

(defsuite maps-in-turn :parent all
  :documentation "The checks of ROADMAP.md, milestone 2.3.0, on maps in turn.")

(defun own-map (terms count)
  "The map with TERMS on COUNT qubits, as a list of a map on the qubits that TERMS touch, in
the order in which they come up, and of these."
  (let ((positions (or (remove-duplicates (loop for term in terms append (mapcar #'car term))
                                          :from-end t)
                       '(0))))
    (cons (make-linear-map (loop for nil in positions collect 2)
                           (loop for term in terms
                                 collect (loop for (k . matrix) in term
                                               collect (cons (position k positions) matrix))))
          (progn (assert (every (lambda (k) (< -1 k count)) positions)) positions))))

(defun drawn-maps (prng terms count)
  "For each of the list TERMS of terms the same map, on COUNT qubits or on the few it touches."
  (loop with factors = (make-list count :initial-element 2)
        for list in terms
        collect (if (zerop (prng-below prng 2))
                    (make-linear-map factors list)
                    (own-map list count))))

(defun one-after-another (maps object)
  "OBJECT after TRANSFORM for each of MAPS, and the product of the second values, or NIL if
one signals HYPERLATTICE-ERROR."
  (let ((trace 1))
    (handler-case
        (dolist (map maps (values object trace))
          (multiple-value-bind (image weight)
              (transform (if (consp map)
                             (place-linear-map (first map) (rest map) (factor-dimensions object))
                             map)
                         object)
            (setf object image
                  trace (* trace (or weight 1)))))
      (hyperlattice-error () nil))))

(defun mixture-weights (state places)
  "The probabilities in STATE of the basis vectors at PLACES."
  (loop with count = (length (factor-dimensions state))
        for place in places
        collect (probability state (projection-onto state (bits-vector place count)))))

(deftest check-maps-in-turn-on-many-qubits
    (:suite maps-in-turn :trials 120 :evidence (:max-failure-rate 1/40)
     :claim "Up to 24 drawn maps in turn, on all of 12 to 40 qubits or on their own, take a mixture of two basis vectors to the state and the trace that the tables of their entries give, and that TRANSFORM gives for one map after another, or are refused when the trace is 0")
  (with-factors ((count (integers 12 40)) (length (integers 0 24)) (seed (integers 0 1000000)))
    (let* ((prng (make-prng seed))
           (h (make-projection-hyperlattice (make-list count :initial-element 2)))
           (first (drawn-start prng count))
           (places (list first (logxor first (ash 1 (prng-below prng count)))))
           (state (mix-states (make-projection-quantum-hyperlattice h (bits-vector (first places) count))
                              (make-projection-quantum-hyperlattice h (bits-vector (second places) count))
                              1/3))
           (tables (loop for place in places
                         collect (let ((table (make-hash-table)))
                                   (setf (gethash place table) 1)
                                   table)))
           (terms (loop repeat length
                        collect (let ((terms (drawn-far-terms
                                              prng count
                                              (every (lambda (table) (< (hash-table-count table) 32))
                                                     tables))))
                                  (setf tables (loop for table in tables
                                                     collect (table-image terms table count)))
                                  terms)))
           (maps (drawn-maps prng terms count))
           (trace (loop for table in tables
                        for weight in (mixture-weights state places)
                        sum (* weight (table-product table table)))))
      (if (zerop trace)
          (expect-signals hyperlattice-error (transform-in-turn maps state))
          (multiple-value-bind (after weight) (transform-in-turn maps state)
            (expect-equal trace weight)
            (loop for table in tables
                  do (expect (loop for place being the hash-keys of table
                                   repeat 8
                                   always (= (probability after (projection-onto
                                                                 h (bits-vector place count)))
                                             (/ (loop for table in tables
                                                      for weight in (mixture-weights state places)
                                                      for x = (gethash place table 0)
                                                      sum (* weight x (conjugate x)))
                                                trace)))))
            (multiple-value-bind (same same-weight) (one-after-another maps state)
              (expect-equal same-weight weight)
              (expect (equal-states-p same after))))))))

(deftest neighbours-of-different-dimensions
    (:suite maps-in-turn
     :claim "One matrix can be the core of two neighbours whose factors have different dimensions, such as 1 and 3, and maps in turn still take the state where whole matrices take it. 2.3.0 signalled an error for 10 of these 150 states")
  (dotimes (seed 150)
    (let* ((prng (make-prng seed))
           (factors '(3 1 3 2))
           (mixture (drawn-mixture prng 18))
           (terms (loop repeat 3
                        collect (if (evenp seed)
                                    (drawn-gate-terms prng factors)
                                    (drawn-terms prng factors))))
           (density (mixture-matrix mixture)))
      (dolist (one terms)
        (let ((whole (whole-matrix factors one)))
          (setf density (times whole (times density (adjoint-of whole))))))
      (unless (zerop (matrix-trace density))
        (expect (matrix-equal-p
                 (scaled density (/ (matrix-trace density)))
                 (density-matrix
                  (transform-in-turn
                   (loop for one in terms collect (make-linear-map factors one))
                   (make-projection-quantum-hyperlattice (make-projection-hyperlattice factors)
                                                         mixture)))))))))

(deftest check-events-in-turn
    (:suite maps-in-turn :trials 240 :evidence (:max-failure-rate 1/40)
     :claim "Drawn multiples of unitary maps in turn take an event to the image that TRANSFORM gives for one after another, and a map that is none is refused")
  (with-factors ((encoding (encodings))
                 (system (systems 1)) (length (integers 0 6)) (seed (integers 0 1000000)))
    (destructuring-bind (factors width (vectors)) system
      (declare (ignore width))
      (let* ((prng (make-prng seed))
             (h (make-projection-hyperlattice factors :encoding encoding))
             (event (projection-onto h vectors))
             (maps (loop repeat length
                         collect (make-linear-map factors (drawn-gate-terms prng factors)))))
        (expect (equal-elements-p h (one-after-another maps event) (transform-in-turn maps event)))
        (expect-signals hyperlattice-error
          (transform-in-turn (append maps (list (make-linear-map factors '()))) event))))))

(defun drawn-idempotent (prng d)
  "A D by D matrix P with P P = P: half of the time the one for the last value, or else one with
a drawn 0 or 1 at each place of the diagonal, or for two values one of |+>, |-> and a slanted
one that is not its own adjoint."
  (let ((kind (prng-below prng 4)))
    (if (and (= d 2) (= kind 3))
        (matrix (nth (prng-below prng 3)
                     '(((1/2 1/2) (1/2 1/2)) ((1/2 -1/2) (-1/2 1/2)) ((1 1) (0 0)))))
        (matrix (loop for i below d
                      for bit = (if (< kind 2) (if (= i (1- d)) 1 0) (prng-below prng 2))
                      collect (loop for j below d collect (if (= i j) bit 0)))))))

(defun drawn-small-map (prng factors)
  "A list of a drawn map on one or two of FACTORS and their positions: one matrix, or 1 with
another matrix on part of a second factor, and seldom drawn terms, 1 or 0, so that the product
of many is seldom 0."
  (let* ((a (prng-below prng (length factors)))
         (b (mod (+ a 1 (prng-below prng (1- (length factors)))) (length factors)))
         (d (nth a factors))
         (e (nth b factors))
         (kind (prng-below prng 60)))
    (cond
      ((< kind 20) (list (make-linear-map d (list (list (cons 0 (drawn-unitary prng d))))) a))
      ((< kind 57)
       (let ((minus-1 (matrix (loop with u = (drawn-unitary prng e)
                                    for i below e
                                    collect (loop for j below e
                                                  collect (- (aref u i j) (if (= i j) 1 0)))))))
         (list (make-linear-map (list d e) (list '() (list (cons 0 (drawn-idempotent prng d))
                                                           (cons 1 minus-1))))
               a b)))
      ((= kind 57) (list (make-linear-map (list d e) (drawn-terms prng (list d e))) a b))
      (t (list (make-linear-map d (if (zerop (prng-below prng 8)) '() '(()))) a)))))

(deftest check-joined-maps
    (:suite maps-in-turn :trials 300 :evidence (:max-failure-rate 1/90)
     :claim "The maps that up to 24 drawn maps on one or two of a few factors are joined to have the product of their matrices, and the product of their unitary factors when each has one")
  (with-factors ((choice (integers 0 5)) (length (integers 0 24)) (seed (integers 0 1000000)))
    (let* ((prng (make-prng seed))
           (factors (nth choice '((2 2) (2 2 2) (2 2 2 2) (2 3) (3 2 2) (2 1 2))))
           (maps (loop repeat length collect (drawn-small-map prng factors)))
           (joined (hyperlattices/internals:%joined-maps maps factors))
           (unit (unit-matrix (reduce #'* factors))))
      (flet ((product (list-of-terms)
               (reduce (lambda (product terms) (times (whole-matrix factors terms) product))
                       list-of-terms :initial-value unit)))
        (expect (<= (length joined) (length maps)))
        (expect (matrix-equal-p (product (loop for (map . places) in maps
                                               collect (loop for term in (linear-map-terms map)
                                                             collect (loop for (k . m) in term
                                                                           collect (cons (nth k places) m)))))
                                (product (mapcar #'linear-map-terms joined))))
        (let ((known (mapcar (lambda (map) (unitary-factor (first map))) maps)))
          (unless (member nil known)
            (expect-equal (reduce #'* known) (reduce #'* (mapcar #'unitary-factor joined)))))))))

(deftest what-is-joined
    (:suite known-answers
     :claim "Controlled X with one control, controlled X with one target, and one matrix on each qubit are one map each, whatever acts on other qubits between them, and controlled X from qubit to qubit stays as many maps")
  (let ((factors (make-list 6 :initial-element 2))
        (x (make-linear-map 2 (list (list (cons 0 (matrix '((0 1) (1 0))))))))
        (cnot (make-linear-map '(2 2) (controlled-x '(0) 1)))
        (cz (make-linear-map '(2 2) (list '() (list (cons 0 (matrix '((0 0) (0 1))))
                                                    (cons 1 (matrix '((0 0) (0 -2)))))))))
    (flet ((counts (&rest maps)
             (let ((joined (hyperlattices/internals:%joined-maps maps factors)))
               (list (length joined)
                     (reduce #'max (mapcar (lambda (map) (length (linear-map-terms map))) joined)
                             :initial-value 0)))))
      (expect-equal '(0 0) (counts))
      (expect-equal '(1 2) (apply #'counts (loop for k from 1 to 5 collect (list cnot 0 k))))
      (expect-equal '(1 2) (apply #'counts (loop for k from 1 to 5 collect (list cnot k 0))))
      (expect-equal '(1 2) (apply #'counts (loop for k from 1 to 5
                                                 collect (list (if (oddp k) cnot cz) 0 k))))
      (expect-equal '(1 1) (apply #'counts (loop for k below 12 collect (list x (mod k 6)))))
      (expect-equal '(5 2) (apply #'counts (loop for k from 1 to 5 collect (list cnot (1- k) k))))
      ;; X on the leg 1 comes after the star, and does not keep the star from growing.
      (expect-equal '(2 2) (counts (list cnot 0 1) (list x 1) (list cnot 0 2) (list x 1) (list cnot 0 3)))
      (expect-equal '(3 2) (counts (list cnot 0 1) (list x 0) (list cnot 0 2))))))

(deftest check-maps-in-turn-in-another-encoding
    (:suite maps-in-turn :trials 60 :evidence (:max-failure-rate 1/20)
     :claim "Drawn maps in turn give the same state and trace with an encoding that has no way of its own")
  (with-factors ((system (entangled-systems)) (length (integers 0 4)))
    (destructuring-bind (factors width seed) system
      (let* ((prng (make-prng seed))
             (maps (loop repeat length collect (make-linear-map factors (drawn-map-terms prng factors))))
             (vectors (or (remove-if (lambda (v) (every #'zerop v)) (entangled-vectors prng factors 2))
                          (list (loop repeat width collect 1))))
             (results (loop for encoding in '(tensor-train listed-vectors)
                            for h = (make-projection-hyperlattice factors :encoding encoding)
                            for state = (make-projection-quantum-hyperlattice
                                         h (loop for v in vectors
                                                 collect (cons (/ (length vectors)) v)))
                            collect (handler-case (multiple-value-bind (after weight)
                                                      (transform-in-turn maps state)
                                                    (list weight (projection-basis (state-support after))
                                                          (density-matrix after)))
                                      (hyperlattice-error () '(:none))))))
        (expect (equalp (first results) (second results)))))))

(deftest a-circuit-in-turn
    (:suite known-answers
     :claim "Hadamard and controlled X in turn, each made once on its own qubits, give the state |0...0> + |1...1> of 300 qubits and the trace 2, a star of controlled Z and X on two neighbours far from its control does what these do one by one, and no maps leave a state and an event as they are")
  (let* ((count 300)
         (h (make-projection-hyperlattice (make-list count :initial-element 2)))
         (start (make-projection-quantum-hyperlattice h (bits-vector 0 count)))
         (hadamard (make-linear-map 2 (list (list (cons 0 (matrix '((1 1) (1 -1))))))))
         (cnot (make-linear-map '(2 2) (controlled-x '(0) 1)))
         (last (1- (expt 2 count))))
    (dolist (maps (list (cons (list hadamard 0)
                              (loop for k from 1 below count collect (list cnot (1- k) k)))
                        (cons (list hadamard 7)
                              (loop for k below count
                                    unless (= k 7) collect (list cnot 7 k)))))
      (multiple-value-bind (state trace) (transform-in-turn maps start)
        (expect-equal 2 trace)
        (expect-equal '(1/2 1/2 0) (mixture-weights state (list 0 last 1)))
        (expect-equal (make-list (1- count) :initial-element 2) (schmidt-ranks state))
        (let ((star (list (list (make-linear-map '(2 2) (list '() (list (cons 0 (matrix '((0 0) (0 1))))
                                                                      (cons 1 (matrix '((0 0) (0 -2)))))))
                                20 40)
                          (list cnot 20 41)
                          (list cnot 20 60))))
          (expect (equal-states-p (transform-in-turn star state) (one-after-another star state))))))
    (multiple-value-bind (state trace) (transform-in-turn '() start)
      (expect-equal 1 trace)
      (expect (equal-states-p start state)))
    (expect (equal-elements-p h (state-support start) (transform-in-turn '() (state-support start))))))

(deftest refusals-of-maps-in-turn
    (:suite hardening
     :claim "What is no list of maps on the space or of maps with their positions, and maps that take a state to 0, signal HYPERLATTICE-ERROR")
  (let* ((h (make-projection-hyperlattice '(2 3)))
         (state (make-projection-quantum-hyperlattice h '((1 1 0 0 0 0 0))))
         (one (make-linear-map 2 '(())))
         (whole (make-linear-map '(2 3) '(())))
         (up (make-linear-map 2 (list (list (cons 0 (matrix '((0 1) (0 0)))))))))
    (dolist (maps (list (list one) (list (list one)) (list (list one 1)) (list (list one 2))
                        (list (list one 0 0)) (list (list* one 0)) (list (list one -1)) (list (list one 1/2))
                        (list whole 42) (list (list 42 0)) (cons whole 42) (list (list whole 1 0))
                        (list whole (list up 0)) (list (make-linear-map '(2 3) '()) whole)))
      (expect-signals hyperlattice-error (transform-in-turn maps state)))
    (dolist (maps (list (list one) (list whole (list up 0))))
      (expect-signals hyperlattice-error (transform-in-turn maps (top h))))
    (expect-signals type-error (transform-in-turn whole state))
    (expect-signals type-error (transform-in-turn (list whole) h))
    (expect (equal-states-p state (transform-in-turn (list whole (list one 0) (list whole 0 1)) state)))))
