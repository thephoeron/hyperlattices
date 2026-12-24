;;;; tests/projection-hyperlattice/root-two.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/projection-hyperlattice-test)

;;; Numbers, maps and states with the root of 2, against whole matrices of polynomials in an eighth
;;; root of unity.

;;; Numbers

(defun near-root-two ()
  "A rational less than 2^-300 below the root of 2."
  (/ (isqrt (* 2 (expt 4 300))) (expt 2 300)))

(defun near-value (number)
  "A rational near NUMBER, a real one of the library."
  (+ (exact-rational-part number) (* (near-root-two) (exact-root-part number))))

(deftest check-exact-numbers
    (:suite root-two :trials 300
     :claim "Sums, differences, products, quotients, conjugates and equality of drawn numbers are those of polynomials in an eighth root of unity, and a number with no root of 2 is one of Common Lisp")
  (with-factors ((seed (integers 0 1000000000)))
    (let* ((prng (make-prng seed))
           (x (drawn-root-two-number prng 3))
           (y (if (zerop (prng-below prng 4)) x (drawn-root-two-number prng 3)))
           (a (w-number x))
           (b (w-number y)))
      (expect (same-value-p (w-plus a b) (exact-sum x y)))
      (expect (same-value-p (w-plus a (mapcar #'- b)) (exact-difference x y)))
      (expect (same-value-p (w-times a b) (exact-product x y)))
      (expect (same-value-p (w-conjugate a) (exact-conjugate x)))
      (expect (eq (equal a b) (and (exact-equal-p x y) t)))
      (expect (eq (equal a b) (and (exact-equal-p y x) t)))
      (if (w-zero-p b)
          (expect-signals division-by-zero (exact-quotient x y))
          (expect (same-value-p (w-times a (w-inverse b)) (exact-quotient x y))))
      (dolist (z (list x y (exact-sum x y) (exact-product x y) (exact-difference x y)))
        (expect (eq (numberp z) (zerop (exact-root-part z))))
        (expect (exact-equal-p z (make-root-two-number (exact-rational-part z)
                                                       (exact-root-part z))))))))

(deftest check-the-order-of-exact-numbers
    (:suite root-two :trials 300
     :claim "The sign, the order, the floor and the float of drawn real numbers, some of them within 10^-30 of 0 or of an integer, are those of a rational 2^-300 away")
  (with-factors ((seed (integers 0 1000000000)))
    (let ((prng (make-prng seed)))
      (flet ((drawn ()
               (let ((q (- (prng-below prng 13) 6)))
                 (ecase (prng-below prng 3)
                   (0 (make-root-two-number (/ (- (prng-below prng 41) 20) (1+ (prng-below prng 5)))
                                            (/ q (1+ (prng-below prng 5)))))
                   ;; p + q r, with p near - q r.
                   (1 (make-root-two-number (- (round (* q (expt 10 30) (near-root-two))))
                                            (* q (expt 10 30))))
                   (2 (- (prng-below prng 9) 4))))))
        (let* ((x (drawn))
               (y (drawn))
               (near-x (near-value x))
               (near-y (near-value y))
               (equal-p (exact-equal-p x y)))
          (expect-equal (if (exact-equal-p 0 x) 0 (signum near-x)) (exact-sign x))
          (expect (eq (and (not equal-p) (< near-x near-y)) (and (exact-less-p x y) t)))
          (multiple-value-bind (floor rest) (exact-floor x)
            (expect-equal (floor near-x) floor)
            (expect (exact-equal-p x (exact-sum floor rest))))
          (expect (typep (exact-float x) 'double-float))
          (expect (typep (exact-float x 1f0) 'single-float))
          (expect (<= (abs (- (rational (exact-float x)) near-x))
                      (+ (* (abs near-x) (expt 2 -50)) (expt 2 -200))))
          (let ((turned (exact-float (exact-product #C(0 1) x))))
            (when (exact-less-p 0 x)
              (expect (complexp turned))
              (expect (< (abs (- (rational (imagpart turned)) near-x))
                         (+ (* (abs near-x) (expt 2 -50)) (expt 2 -200)))))))))))

(deftest what-an-exact-number-looks-like
    (:suite root-two
     :claim "A number with the root of 2 prints both parts, can stand in a file that is compiled, and is refused by the printer when it must be readable")
  (let ((x (make-root-two-number 1/2 1/4)))
    (expect-equal "#<1/2+1/4*sqrt(2)>" (princ-to-string x))
    (expect-equal "#<-1*sqrt(2)>" (princ-to-string (make-root-two-number 0 -1)))
    (expect-equal "#<1-1/2*sqrt(2)>" (princ-to-string (make-root-two-number 1 -1/2)))
    (expect-equal "#<#C(0 1)+#C(0 -2)*sqrt(2)>"
                  (princ-to-string (make-root-two-number #C(0 1) #C(0 -2))))
    (expect (exact-equal-p x (eval (make-load-form x))))
    (expect-signals print-not-readable
        (let ((*print-readably* t)) (prin1-to-string x)))
    (expect-equal 3 (make-root-two-number 3 0))
    (expect-equal 853 (values (exact-floor (exact-product 1000 (make-root-two-number 1/2 1/4)))))))

(deftest refusals-of-exact-numbers
    (:suite root-two
     :claim "Floats and what is no number are type errors in every function on exact numbers, and so is a complex number where the order counts")
  (let ((x (make-root-two-number 1 1))
        (turned (make-root-two-number 0 #C(0 1))))
    (dolist (function (list #'exact-sum #'exact-difference #'exact-product #'exact-quotient
                            #'exact-equal-p #'exact-less-p))
      (dolist (bad '(1.5 #C(1.0 0.0) a nil))
        (dolist (good (list 1 x))
          (expect-signals type-error (funcall function good bad))
          (expect-signals type-error (funcall function bad good)))))
    (dolist (function (list #'exact-rational-part #'exact-root-part #'exact-conjugate #'exact-sign
                            #'exact-floor #'exact-float))
      (dolist (bad '(1.5 a))
        (expect-signals type-error (funcall function bad))))
    (dolist (bad (list #C(0 1) turned))
      (dolist (function (list #'exact-sign #'exact-floor))
        (expect-signals type-error (funcall function bad)))
      (expect-signals type-error (exact-less-p bad x))
      (expect-signals type-error (exact-less-p 1 bad)))
    (expect-signals type-error (make-root-two-number 1.0 1))
    (expect-signals type-error (make-root-two-number 1 1.0))
    (expect-signals type-error (make-root-two-number x 1))))

;;; Maps

(deftest check-maps-with-the-root-of-2
    (:suite root-two :trials 150
     :claim "The terms of a drawn map come back, its UNITARY-FACTOR is the number c of U* U = c for its whole matrix, or NIL when there is none, and so is that of the map at other places")
  (with-factors ((system (small-systems 8)) (kind (one-of '(gate any))))
    (destructuring-bind (factors width seed) system
      (declare (ignore width))
      (let* ((prng (make-prng seed))
             (terms (if (eq kind 'gate)
                        (drawn-root-two-gate-terms prng factors)
                        (drawn-root-two-terms prng factors)))
             (map (make-linear-map factors terms))
             (whole (w-whole-matrix factors terms))
             (square (w-product (w-adjoint whole) whole))
             (c (aref square 0 0))
             (unitary-p (and (not (w-zero-p c))
                             (w-equal-p square
                                        (w-scaled (w-matrix (unit-matrix (array-dimension whole 0)))
                                                  c)))))
        (observe :root-two (typep map 'root-two-map))
        (expect (w-equal-p whole (w-whole-matrix factors (linear-map-terms map))))
        (when (eq kind 'gate)
          (expect unitary-p))
        (if unitary-p
            (expect (same-value-p c (unitary-factor map)))
            (expect-equal nil (unitary-factor map)))
        (let ((placed (place-linear-map map (loop for k from (length factors) downto 1 collect k)
                                        (cons 2 (reverse factors)))))
          (expect-equal (cons 2 (reverse factors)) (factor-dimensions placed))
          (expect (eq (unitary-factor map) (unitary-factor placed)))
          (expect-equal (class-of map) (class-of placed)))))))

(deftest check-states-under-maps-with-the-root-of-2
    (:suite root-two :trials 200 :evidence (:max-failure-rate 1/60)
     :claim "Drawn maps in turn, with and without the root of 2, whole and at places, unitary or not, take a drawn state to K R K* / tr(K R K*), one by one and in one call, and give that trace")
  (with-factors ((encoding (encodings)) (system (small-systems 8)) (count (integers 1 4)))
    (destructuring-bind (factors width seed) system
      (let* ((prng (make-prng seed))
             (structure (drawn-structure prng factors encoding))
             (rational-p (zerop (prng-below prng 2)))
             (mixture (drawn-mixture prng width)))
        (multiple-value-bind (state density)
            (if rational-p
                (values (make-projection-quantum-hyperlattice structure mixture)
                        (w-mixture-matrix mixture))
                (drawn-root-two-state prng structure width))
          (let ((maps '())
                (moved density))
            (loop repeat count
                  do (let* ((places (loop for k below (length factors)
                                          when (zerop (prng-below prng 2)) collect k))
                            (places (or places (list 0)))
                            (dimensions (loop for k in places collect (nth k factors)))
                            (terms (ecase (prng-below prng 5)
                                     ((0 1) (drawn-root-two-gate-terms prng dimensions))
                                     (2 (drawn-root-two-terms prng dimensions))
                                     (3 (drawn-gate-terms prng dimensions))
                                     (4 (drawn-terms prng dimensions))))
                            (there (loop for term in terms
                                         collect (loop for (k . matrix) in term
                                                       collect (cons (nth k places) matrix)))))
                       (push (if (zerop (prng-below prng 2))
                                 (cons (make-linear-map dimensions terms) places)
                                 (make-linear-map factors there))
                             maps)
                       (setf moved (w-moved (w-whole-matrix factors there) moved))))
            (setf maps (nreverse maps))
            (let ((trace (w-trace moved)))
              (observe :zero (w-zero-p trace))
              (if (w-zero-p trace)
                  (expect-signals hyperlattice-error (transform-in-turn maps state))
                  (let ((expected (w-scaled moved (w-inverse trace))))
                    (multiple-value-bind (image weight) (transform-in-turn maps state)
                      (expect (same-density-p expected image))
                      (expect (same-value-p trace weight))
                      (expect-equal (w-rank expected)
                                    (w-rank (w-matrix (density-matrix image))))
                      (expect (search (format nil "rank ~D>" (w-rank expected))
                                      (princ-to-string image)))
                      (let ((one state)
                            (product '(1 0 0 0)))
                        (dolist (map maps)
                          (multiple-value-bind (next weight)
                              (transform (if (consp map)
                                             (place-linear-map (first map) (rest map) factors)
                                             map)
                                         one)
                            (setf one next
                                  product (w-times product (w-number weight)))))
                        (expect (equal-states-p image one))
                        (expect (every #'= trace product)))))))))))))

;;; Values

(deftest check-values-with-the-root-of-2
    (:suite root-two :trials 150 :evidence (:max-failure-rate 1/40)
     :claim "Probabilities, Kirkwood-Dirac values, conditional ones, the purity and the least certain event of a drawn state are those of its density matrix, and so are the states after an event")
  (with-factors ((encoding (encodings)) (system (small-systems 6)))
    (destructuring-bind (factors width seed) system
      (let* ((prng (make-prng seed))
             (structure (drawn-structure prng factors encoding)))
        (multiple-value-bind (state density) (drawn-root-two-state prng structure width)
          (expect (same-density-p density state))
          (expect (same-value-p (w-trace (w-product density density)) (purity state)))
          (expect (strongly-positive-p state))
          (expect-equal 1 (probability state (top state)))
          (expect-equal 0 (probability state (bottom state)))
          ;; The columns a + b w of the density matrix have the parts a and b in the support.
          (let ((parts (loop for j below width
                             collect (loop for i below width
                                           for x = (aref density i j)
                                           collect (complex (first x) (third x)))
                             collect (loop for i below width
                                           for x = (aref density i j)
                                           collect (complex (second x) (fourth x))))))
            (expect-equal (row-echelon parts width) (range-of (state-support state))))
          (destructuring-bind (u v) (related-spaces prng width 2)
            (let* ((x (projection-onto structure u))
                   (y (projection-onto structure v))
                   (x (if (zerop (prng-below prng 2)) (orthocomplement structure x) x))
                   (y (if (zerop (prng-below prng 2)) (orthocomplement structure y) y))
                   (p (w-matrix (projection-matrix x)))
                   (q (w-matrix (projection-matrix y)))
                   (chance (w-trace (w-product q density))))
              (expect (same-value-p (w-trace (w-product p density)) (probability state x)))
              (expect (same-value-p (w-trace (w-product p (w-product density q)))
                                    (decoherence state x y)))
              (observe :impossible (w-zero-p chance))
              (cond ((w-zero-p chance)
                     (expect-signals hyperlattice-error (conditional-quasiprobability state x y))
                     (expect-signals hyperlattice-error (conditional-state state y)))
                    (t
                     (expect (same-value-p (w-times (w-inverse chance)
                                                    (w-trace (w-product p (w-product density q))))
                                           (conditional-quasiprobability state x y)))
                     (expect (same-density-p (w-scaled (w-moved q density) (w-inverse chance))
                                             (conditional-state state y))))))))))))

(deftest check-equal-states-with-the-root-of-2
    (:suite root-two :trials 150
     :claim "Two states are equal exactly when their density matrices are, whichever class each has and however each was made, and mixtures of them have the mixed matrix")
  (with-factors ((encoding (encodings)) (system (small-systems 6)))
    (destructuring-bind (factors width seed) system
      (let* ((prng (make-prng seed))
             (structure (drawn-structure prng factors encoding))
             (mixture (drawn-mixture prng width))
             (plain (make-projection-quantum-hyperlattice structure mixture))
             (tee (make-linear-map factors (drawn-root-two-gate-terms prng factors))))
        (multiple-value-bind (state density) (drawn-root-two-state prng structure width)
          (multiple-value-bind (other other-density) (drawn-root-two-state prng structure width)
            (flet ((same-p (first second)
                     (and (equal-states-p first second) (equal-states-p second first))))
              (expect (same-p state state))
              (expect (eq (w-equal-p density other-density) (same-p state other)))
              (expect (eq (w-equal-p density (w-mixture-matrix mixture)) (same-p state plain)))
              (expect (same-p state (make-projection-quantum-hyperlattice structure
                                                                          (density-matrix state))))
              ;; There and back, a state of complex rationals is what it was.
              (let ((back (transform (make-linear-map
                                      factors
                                      (loop for term in (linear-map-terms tee)
                                            collect (loop for (k . m) in term
                                                          collect (cons k (w-adjoint-of m)))))
                                     (transform tee plain))))
                (expect (same-p plain back))))
            (dolist (weight (list 0 1 2/5 (make-root-two-number 0 1/2)
                                  (make-root-two-number 1 -1/2)))
              (let ((rest (exact-difference 1 weight)))
                (loop for (first first-density) in (list (list state density)
                                                         (list plain (w-mixture-matrix mixture)))
                      do (loop for (second second-density) in (list (list other other-density)
                                                                    (list plain (w-mixture-matrix mixture)))
                               do (expect (same-density-p
                                           (w-entrywise #'w-plus
                                                        (w-scaled first-density (w-number weight))
                                                        (w-scaled second-density (w-number rest)))
                                           (mix-states first second weight)))))))))))))

(defun w-adjoint-of (matrix)
  "The conjugate transpose of MATRIX, an array of numbers of the library."
  (matrix (loop for j below (array-dimension matrix 1)
                collect (loop for i below (array-dimension matrix 0)
                              collect (exact-conjugate (aref matrix i j))))))

;;; Composites

(deftest check-composites-with-the-root-of-2
    (:suite root-two :trials 150 :evidence (:max-failure-rate 1/40)
     :claim "The state of each part of a drawn state is the partial trace, the composite of two states has the Kronecker product, and the Schmidt ranks of a pure state are the ranks across its cuts")
  (with-factors ((encoding (encodings)) (system (small-systems 8)) (other (small-systems 3)))
    (destructuring-bind (factors width seed) system
      (let* ((prng (make-prng seed))
             (structure (drawn-structure prng factors encoding))
             (positions (or (loop for k below (length factors)
                                  when (zerop (prng-below prng 2)) collect k)
                            (list (prng-below prng (length factors))))))
        (multiple-value-bind (state density) (drawn-root-two-state prng structure width)
          (let ((part (reduced-state state positions)))
            (expect (same-density-p (w-partial-trace density factors positions) part))
            (expect-equal (loop for k in positions collect (nth k factors))
                          (factor-dimensions part)))
          (if (= 1 (w-rank density))
              (let* ((column (or (loop for j below width
                                       unless (w-zero-p (aref density j j)) return j)))
                     (vector (loop for i below width collect (aref density i column))))
                (observe :cuts (length factors))
                (expect-equal
                 (loop for k from 1 below (length factors)
                       collect (let* ((left (reduce #'* (subseq factors 0 k)))
                                      (right (/ width left)))
                                 (w-rank (matrix-of-rows
                                          (loop for i below left
                                                collect (subseq vector (* i right)
                                                                (* (1+ i) right)))
                                          right))))
                 (schmidt-ranks state)))
              (expect-signals hyperlattice-error (schmidt-ranks state)))
          (destructuring-bind (other-factors other-width other-seed) other
            (let* ((prng (make-prng other-seed))
                   (space (if (typep structure 'projection-lattice)
                              (make-projection-lattice other-factors :encoding encoding)
                              (make-projection-hyperlattice other-factors :encoding encoding)))
                   (mixture (drawn-mixture prng other-width))
                   (plain (make-projection-quantum-hyperlattice space mixture)))
              (multiple-value-bind (second second-density)
                  (drawn-root-two-state prng space other-width)
                (loop for (a a-density b b-density)
                        in (list (list state density second second-density)
                                 (list state density plain (w-mixture-matrix mixture))
                                 (list plain (w-mixture-matrix mixture) state density))
                      do (let ((both (tensor-product a b)))
                           (expect (same-density-p (w-kronecker a-density b-density) both))
                           (expect-equal (append (factor-dimensions a) (factor-dimensions b))
                                         (factor-dimensions both))))))))))))

;;; Draws

(defun whole-shares (number probabilities)
  "NUMBER times each of PROBABILITIES, rounded down, with what is left for the last possible value."
  (let* ((shares (loop for p in probabilities
                       collect (values (exact-floor (exact-product number p)))))
         (last (position 0 probabilities :test-not #'exact-equal-p :from-end t)))
    (incf (nth last shares) (- number (reduce #'+ shares)))
    shares))

(deftest check-draws-with-the-root-of-2
    (:suite root-two :trials 200 :evidence (:max-failure-rate 1/60)
     :claim "Of 10^40 measurements of drawn factors in a drawn state, as many find each list of values as its true probability says, but for a few, with both encodings, with and without their own way to do it")
  (with-factors ((encoding (encodings)) (system (small-systems 8)))
    (destructuring-bind (factors width seed) system
      (let* ((prng (make-prng seed))
             (structure (drawn-structure prng factors encoding))
             (positions (or (loop for k below (length factors)
                                  when (zerop (prng-below prng 2)) collect k)
                            (list (prng-below prng (length factors)))))
             (number (expt 10 40)))
        (multiple-value-bind (state density) (drawn-root-two-state prng structure width)
          (let* ((reduced (w-partial-trace density factors positions))
                 (expected (loop for values in (lists-of-values (loop for k in positions
                                                                      collect (nth k factors)))
                                 for k from 0
                                 for (p q) = (aref reduced k k)
                                 for chance = (+ p (* (near-root-two) q))
                                 unless (w-zero-p (aref reduced k k))
                                   collect (cons values (* number chance)))))
            (dolist (found (list (draw-values state positions number #'whole-shares)
                                 (one-by-one-draws state positions number)))
              (expect-equal (mapcar #'car expected) (mapcar #'car found))
              (expect-equal number (reduce #'+ found :key #'cdr))
              (expect (every (lambda (drawn wanted) (< (abs (- (cdr drawn) (cdr wanted))) 100))
                             found expected)))))))))

(defun one-by-one-draws (state positions number)
  "What DRAW-VALUES finds in STATE, with a conditional state for each value found."
  (labels ((go-on (state positions values number)
             (if (null positions)
                 (list (cons (reverse values) number))
                 (let* ((place (first positions))
                        (factors (factor-dimensions state))
                        (events (loop for value below (nth place factors)
                                      collect (reduce #'tensor-product
                                                      (loop for d in factors
                                                            for k from 0
                                                            for space = (space-like state d)
                                                            collect (if (= k place)
                                                                        (projection-onto
                                                                         space
                                                                         (list (loop for j below d
                                                                                     collect (if (= j value) 1 0))))
                                                                        (top space))))))
                        (chances (mapcar (lambda (event) (probability state event)) events)))
                   (loop for event in events
                         for value from 0
                         for count in (whole-shares number chances)
                         unless (zerop count)
                           append (go-on (conditional-state state event) (rest positions)
                                         (cons value values) count))))))
    (go-on state positions '() number)))

(defun space-like (state d)
  "The projections on one factor of the dimension D, in the encoding and with the join of STATE."
  (let ((encoding (hyperlattices/projection-hyperlattice::%structure-encoding state)))
    (if (typep state 'projection-lattice)
        (make-projection-lattice d :encoding encoding)
        (make-projection-hyperlattice d :encoding encoding))))
