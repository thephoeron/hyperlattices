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
            (let ((hyperlattices/tensor-train::*most-values-kept* 0))
              (expect (equal-states-p part (reduced-state state positions))))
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
                                 ;; What an encoding with no method of its own does.
                                 (hyperlattices/linear-map::%draw-one-by-one
                                  (hyperlattices/projection-hyperlattice::%root-two-vectors state)
                                  (hyperlattices/projection-hyperlattice::%root-two-weights state)
                                  positions number #'whole-shares
                                  #'hyperlattices/linear-map::%root-two-products)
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

(deftest check-events-with-the-root-of-2
    (:suite root-two :trials 200 :evidence (:max-failure-rate 1/60)
     :claim "The image of a drawn event under maps with the root of 2 is the projection U P U* / c when that has only complex rationals, whole or as a complement, and is refused when it has not")
  (with-factors ((encoding (encodings)) (system (small-systems 8)))
    (destructuring-bind (factors width seed) system
      (let* ((prng (make-prng seed))
             (structure (drawn-structure prng factors encoding))
             (event (projection-onto structure (first (related-spaces prng width 1))))
             (event (if (zerop (prng-below prng 2)) (orthocomplement structure event) event))
             (terms (loop repeat (1+ (prng-below prng 3))
                          collect (if (zerop (prng-below prng 3))
                                      (drawn-gate-terms prng factors)
                                      (drawn-root-two-gate-terms prng factors))))
             (maps (loop for one in terms collect (make-linear-map factors one)))
             (image (w-matrix (projection-matrix event))))
        (dolist (one terms)
          (let* ((whole (w-whole-matrix factors one))
                 (c (w-trace (w-product (w-adjoint whole) whole))))
            (setf image (w-scaled (w-moved whole image)
                                  (w-times (list width 0 0 0) (w-inverse c))))))
        (let ((plain-p (loop for k below (array-total-size image)
                             for (nil x nil y) = (row-major-aref image k)
                             always (and (zerop x) (zerop y)))))
          (observe :plain plain-p)
          (cond (plain-p
                 (expect (w-equal-p image (w-matrix (projection-matrix
                                                     (transform-in-turn maps event)))))
                 (when (null (rest maps))
                   (expect (equal-elements-p structure (transform-in-turn maps event)
                                             (transform (first maps) event)))))
                (t (expect-signals hyperlattice-error (transform-in-turn maps event)))))))))

;;; Every generic function

(defparameter *own-methods*
  '((probability t) (decoherence t t) (conditional-quasiprobability t t) (strongly-positive-p)
    (density-matrix) (state-support) (purity) (conditional-state t) (reduced-state t)
    (draw-values t t t) (schmidt-ranks) (meet-lattice))
  "The generic functions with a method for a state with the root of 2 as their first argument, with
the classes of the others.")

(defparameter *own-methods-on-two*
  '((equal-states-p) (tensor-product) (mix-states t))
  "Those with a method for two of them, and for one of them and a PROJECTION-QUANTUM-STRUCTURE in
each order.")

(defun state-calls (events)
  "For each generic function of the library that takes a structure and has no method of its own for a
state with the root of 2, a list of its name and the arguments after the structure, for two EVENTS.
:SELF stands for the structure."
  (destructuring-bind (x y) events
    (let ((all (list x y)))
      `((elements) (cardinality) (axiom-violations) (valid-p) (check-axioms)
        (strong-p) (konstantinidou-mittas-p) (covers) (bottom) (top) (bounded-p) (longest-chain)
        (height) (maximum-antichain) (width) (complemented-p) (distributive-p) (s-distributive-p)
        (upset-hyperlattice) (modular-p) (boolean-p) (uniquely-complemented-p)
        (pseudocomplemented-p) (heyting-p) (regular-elements) (refutation-lattice) (stone-p)
        (height-probability) (l-probabilistic-p) (probability-reading) (quantum-measures)
        (measure-reading) (orthomodular-p) (blocks) (orthocomplementations) (find-state)
        (print-tables) (factor-dimensions) (make-projection-index)
        (element-p ,x) (principal-ideal ,x) (principal-filter ,x) (complements ,x)
        (pseudocomplement ,x) (regular-p ,x) (quantum-measure ,x) (orthocomplement ,x)
        (interference ,x ,y) (join-set ,x ,y) (meet-set ,x ,y) (join ,x ,y) (meet ,x ,y)
        (join ,x ,(make-projection-hyperlattice '(2 2))) (leq ,x ,y) (lt ,x ,y) (join-leq ,x ,y)
        (heyting-implication ,x ,y) (refutation-join ,x ,y) (orthogonal-p ,x ,y) (commutes-p ,x ,y)
        (equal-elements-p ,x ,y) (in-join-p ,x ,x ,y) (associativity-witness ,x ,y ,y ,x)
        (element-key ,x) (join-sets ,all ,all) (meet-sets ,all ,all) (ideal-p ,all) (filter-p ,all)
        (prime-ideal-p ,all) (subhyperlattice-p ,all) (congruence-p (,all))
        (write-element ,x ,(constantly nil)) (read-element ,(source-of (list 0 1 0 0)))
        (homomorphism-p :self ,#'identity) (isomorphism :self) (isomorphic-p :self)
        (direct-product :self)
        (probability-valuation-p ,(constantly 1/2)) (hyper-valuation-p ,(constantly 1/2))
        (quantum-measure-p ,(constantly 1/2)) (decoherence-functional-p ,(constantly 1/2))
        (state-p ,(constantly 1/2)) (make-probabilistic-lattice ,(constantly 1/2))
        (make-probabilistic-hyperlattice ,(constantly 1/2))
        (make-quantum-measure-hyperlattice ,(constantly 1/2))
        (make-decoherence-hyperlattice ,(constantly 1/2)) (make-ortholattice ,#'identity)
        (make-orthomodular-lattice ,#'identity) (make-orthomodular-hyperlattice ,#'identity)
        (make-quantum-lattice ,(constantly 1/2)) (make-quantum-hyperlattice ,(constantly 1/2))
        (make-decoherence-quantum-lattice ,(constantly 1/2))
        (make-decoherence-quantum-hyperlattice ,(constantly 1/2))
        (estimate-state (((,x . 1)))) (born-lattice ((,x)) ,(matrix '((1))))
        (representing-density-matrix ((,x)))
        (product-vector ((1 0) (0 1))) (superpose (1 2) ((1 0 0 0) (0 0 1 0)))
        (projection-onto ((1 1 0 0)))
        (make-projection-quantum-hyperlattice ((1 1 0 0 2)))))))

(defparameter *of-other-things*
  '(append-bases basis-equal-p basis-size canonical-form combine-basis cut-sizes decode-basis
    encode-basis encode-product inner-products read-basis split-basis tensor-basis transform-basis
    write-basis
    exact-conjugate exact-difference exact-equal-p exact-float exact-floor exact-less-p exact-product
    exact-quotient exact-rational-part exact-root-part exact-sign exact-sum
    linear-map-terms make-linear-map place-linear-map unitary-factor
    make-projection-hyperlattice make-projection-lattice
    projection-basis projection-matrix projection-rank
    index-structure store-element stored-element stored-position)
  "The generic functions that take no structure: bases, numbers, maps, dimensions, events and
indexes.")

(defparameter *of-a-state-only*
  '(probabilities structure-axioms superposition-hyperlattice transform transform-in-turn)
  "The other generic functions that a state takes part in, each looked at alone.")

(defun likeness (object)
  "What two results have in common when they are the same result for two structures on one space."
  (typecase object
    (projection (list 'event (projection-matrix object)))
    (projection-index (list 'index (factor-dimensions (index-structure object))))
    (projection-quantum-hyperlattice (list 'state (density-matrix object)))
    (projection-quantum-lattice (list 'state (density-matrix object)))
    (list (mapcar #'likeness object))
    (tensor-train (decode-basis object))
    (t object)))

(defun outcome-of (name structure arguments)
  "The values of the function NAME on STRUCTURE and ARGUMENTS, or REFUSED when it signals a condition
of the library or a TYPE-ERROR."
  (handler-case (mapcar #'likeness
                        (multiple-value-list
                         (let ((*standard-output* (make-broadcast-stream)))
                           (apply name structure (substitute structure :self arguments)))))
    ((or hyperlattice-error type-error) () 'refused)))

(deftest every-generic-function-knows-the-root-of-2
    (:suite root-two
     :claim "Each generic function that a structure takes part in has a method for a state with the root of 2, or does on it what it does on the same projections with no state, which it then can't have read a density matrix for, or refuses; none is left out")
  (let* ((abstract 'hyperlattices/projection-hyperlattice::root-two-quantum-structure)
         (plain 'hyperlattices/projection-hyperlattice::projection-quantum-structure)
         (mixture (list (list* 1 1 0 0 (list (make-root-two-number 0 1)))))
         (hyperlattice (make-projection-hyperlattice '(2 2)))
         (lattice (make-projection-lattice '(2 2)))
         (events (list (projection-onto lattice '((1 0 0 0)))
                       (projection-onto lattice '((1 1 0 0) (0 0 1 0)))))
         (names '()))
    (flet ((own-p (name &rest classes)
             (expect (find-method (fdefinition name) '() (mapcar #'find-class classes) nil)
                     (format nil "~S has a method on ~S" name classes))
             (pushnew name names)))
      (loop for (name . others) in *own-methods*
            do (apply #'own-p name abstract others))
      (loop for (name . others) in *own-methods-on-two*
            do (apply #'own-p name abstract abstract others)
               (apply #'own-p name abstract plain others)
               (apply #'own-p name plain abstract others))
      (dolist (map '(linear-map root-two-map))
        (own-p 'transform map abstract))
      (own-p 'transform 'root-two-map plain)
      (own-p 'transform 'root-two-map 'projection)
      (own-p 'transform-in-turn 'list abstract)
      (own-p 'superposition-hyperlattice 'root-two-quantum-lattice))
    (loop for (space class) in (list (list hyperlattice 'root-two-quantum-hyperlattice)
                                     (list lattice 'root-two-quantum-lattice))
          for state = (make-projection-quantum-hyperlattice space mixture)
          do (expect (eq class (type-of state)))
             (expect (not (typep state plain)))
             (loop for (name . arguments) in (state-calls events)
                   do (pushnew name names)
                      (let ((expected (outcome-of name space arguments)))
                        (when (eq name 'read-element)
                          (setf arguments (list (source-of (list 0 1 0 0)))))
                        (expect (equalp expected (outcome-of name state arguments))
                                (format nil "~S on ~S" name class))))
             ;; A quantum hyperlattice can have a list of all its probabilities, but this one is
             ;; infinite.
             (expect-signals not-enumerable (probabilities state))
             (expect-equal (structure-axioms (make-projection-quantum-hyperlattice space '((1 1 0 0 1))))
                           (structure-axioms state)))
    (expect-equal '()
                  (set-exclusive-or (append *of-other-things* *of-a-state-only*
                                            (set-difference names *of-a-state-only*))
                                    (hyperlattices-test::external-symbols
                                     :hyperlattices/generic-interface)))
    (expect-equal '() (intersection names *of-other-things*))))

;;; Examples

(defparameter *t-gate*
  (list (list (cons 0 (matrix (list (list 1 0)
                                    (list 0 (make-root-two-number 0 #C(1/2 1/2))))))))
  "The terms of the gate T, e^(i pi / 4) on |1>.")

(deftest a-t-gate-on-a-qubit
    (:suite root-two
     :claim "T takes |+> to a state with the probability 1/2 + r/4 of |+>, for the root r of 2, and the Kirkwood-Dirac values worked by hand; two of them are S, eight are 1, and the state has rank 1 though its least certain event is 1")
  (let* ((qubit (make-projection-hyperlattice 2))
         (tee (make-linear-map 2 *t-gate*))
         (s (make-linear-map 2 (list (list (cons 0 (matrix '((1 0) (0 #C(0 1)))))))))
         (plus (projection-onto qubit '((1 1))))
         (zero (projection-onto qubit '((1 0))))
         (start (make-projection-quantum-hyperlattice qubit '((1 1 1))))
         (state (transform tee start)))
    (expect (search "ROOT-TWO-MAP on 2, 1 term>" (princ-to-string tee) :test #'char-equal))
    (expect (search "ROOT-TWO-QUANTUM-HYPERLATTICE on 2 with a state of rank 1>"
                    (princ-to-string state) :test #'char-equal))
    (expect (typep state 'quantum-hyperlattice))
    (expect-equal 1 (unitary-factor tee))
    (expect (exact-equal-p (make-root-two-number 1/2 1/4) (probability state plus)))
    (expect-equal 1/2 (probability state zero))
    ;; <+|0><0|R|+> = (1/2 + w* / 2) / 2
    (expect (exact-equal-p (make-root-two-number 1/4 #C(1/8 -1/8)) (decoherence state zero plus)))
    (expect (exact-equal-p (make-root-two-number 0 #C(1/4 -1/4)) (aref (density-matrix state) 0 1)))
    (expect-equal 1 (purity state))
    (expect-equal 2 (projection-rank (state-support state)))
    (expect (equal-states-p (transform s start) (transform tee state)))
    (expect-equal 0 (probability (transform-in-turn (list tee tee tee) state) plus))
    (expect (equal-states-p start (transform-in-turn (loop repeat 7 collect tee) state)))
    (expect (not (equal-states-p start state)))
    (expect (typep (transform tee (make-projection-quantum-hyperlattice
                                   (make-projection-lattice 2) '((1 1 1))))
                   'root-two-quantum-lattice))
    (expect (typep (superposition-hyperlattice (meet-lattice state)) 'root-two-quantum-hyperlattice))
    (expect (equal-states-p state (superposition-hyperlattice (meet-lattice state))))))

(deftest the-bound-of-tsirelson
    (:suite root-two
     :claim "A Bell state with T on one qubit has the CHSH value 2 r, for the root r of 2, at the axes x and y of both qubits, exactly")
  (let* ((qubit (make-projection-hyperlattice 2))
         (state (transform (make-linear-map '(2 2) *t-gate*) *bell*))
         (x (projection-onto qubit '((1 1))))
         (y (projection-onto qubit '((1 #C(0 1)))))
         (sum 0))
    (flet ((correlation (a b)
             (let ((value 0))
               (loop for (p p-sign) in (list (list a 1) (list (orthocomplement qubit a) -1))
                     do (loop for (q q-sign) in (list (list b 1) (list (orthocomplement qubit b) -1))
                              do (setf value
                                       (exact-sum value
                                                  (exact-product (* p-sign q-sign)
                                                                 (probability state
                                                                              (tensor-product p q)))))))
               value)))
      ;; T on one qubit turns its axes by an eighth of a turn, and the correlations of the Bell state
      ;; are the cosine of the sum of the angles.
      (loop for (a b sign) in (list (list x x 1) (list x y 1) (list y x 1) (list y y -1))
            do (setf sum (exact-sum sum (exact-product sign (correlation a b)))))
      (expect (exact-equal-p (make-root-two-number 0 2) sum))
      (expect (exact-equal-p 8 (exact-product sum sum))))))

(deftest t-gates-on-sixty-four-qubits
    (:suite root-two
     :claim "A layer of T on 64 qubits in |+>, as one tensor product, gives them all the probability (1/2 + r/4)^64 of |+>, and with controlled gates between layers and all of it back they are in |0> again")
  (let* ((count 64)
         (space (make-projection-hyperlattice (make-list count :initial-element 2)))
         (start (make-projection-quantum-hyperlattice space (qubits count '(1 0))))
         (hadamard (make-linear-map 2 (list (list (cons 0 (matrix '((1 1) (1 -1))))))))
         (hadamards (loop for k below count collect (list hadamard k)))
         (phase (cdr (first (first *t-gate*))))
         (layer (make-linear-map (make-list count :initial-element 2)
                                 (list (loop for k below count collect (cons k phase)))))
         (back (make-linear-map (make-list count :initial-element 2)
                                (list (loop for k below count
                                            collect (cons k (w-adjoint-of phase))))))
         (cz (make-linear-map '(2 2) (list '() (list (cons 0 (matrix '((0 0) (0 1))))
                                                     (cons 1 (matrix '((0 0) (0 -2))))))))
         (chain (loop for k below (1- count) collect (list cz k (1+ k))))
         (state (transform-in-turn (append hadamards (list layer)) start))
         (chance (probability state (projection-onto space (list (qubits count '(1 1))))))
         (expected 1))
    (loop repeat count
          do (setf expected (exact-product expected (make-root-two-number 1/2 1/4))))
    (expect (exact-equal-p expected chance))
    (expect (< 3.9d-5 (exact-float chance) 4.0d-5))
    (let ((circuit (append hadamards (list layer) chain hadamards (list layer)))
          (inverse (append (list back) hadamards chain (list back) hadamards)))
      (let ((far (transform-in-turn circuit start)))
        (expect (not (equal-states-p start far)))
        (expect (equal-states-p start (transform-in-turn inverse far)))
        (expect-equal (list (cons (make-list count :initial-element 0) 1))
                      (draw-values (transform-in-turn inverse far) (loop for k below count collect k)
                                   1 (lambda (number probabilities)
                                       (declare (ignore number probabilities))
                                       (expect nil "every value is certain"))))))))

;;; Refusals

(deftest refusals-with-the-root-of-2
    (:suite root-two
     :claim "What is no density matrix, no mixture or no map is refused with the root of 2 in it as without, and so are a composite with a structure that has no state, an event whose image is none, and a state that a map takes to 0")
  (let* ((r (make-root-two-number 0 1))
         (h (make-root-two-number 0 1/2))
         (qubit (make-projection-hyperlattice 2))
         (pair (make-projection-hyperlattice '(2 2)))
         (tee (make-linear-map 2 *t-gate*))
         (state (transform tee (make-projection-quantum-hyperlattice qubit '((1 1 1)))))
         (plus (projection-onto qubit '((1 1)))))
    (loop for (bad why) in
          `((,(matrix (list (list 1/2 r) (list 0 1/2))) "not Hermitian")
            (,(matrix (list (list h 0) (list 0 h))) "the trace is not 1")
            (,(matrix (list (list 1/2 h) (list h 1/2))) "a negative eigenvalue")
            (,(matrix (list (list 0 h) (list h 1))) "a negative eigenvalue below a 0")
            (,(matrix (list (list h 0 0) (list 0 0 0) (list 0 0 0))) "too large")
            (,(matrix (list (list h 1.5) (list 1.5 h))) "a float")
            (,(make-array 3 :initial-element r) "no matrix")
            (((,r 1 0)) "a weight above 1")
            (((,(make-root-two-number 0 #C(0 1)) 1 0)) "a weight that is not real")
            (((,(make-root-two-number 2 -1) 1 0) (,(make-root-two-number -1 1) 0 1) 5) "no pair")
            (((,(make-root-two-number -1 1/2) 1 0) (,(make-root-two-number 2 -1/2) 0 1))
             "a weight below 0")
            (((1/2 ,r 0) (1/2 0 0)) "a vector 0")
            (((1 ,r 0 0)) "a long vector")
            (((1 ,r 1.0)) "a float in a vector"))
          do (expect-signals hyperlattice-error (make-projection-quantum-hyperlattice qubit bad)
                             :description why))
    (expect-signals hyperlattice-error
        (make-projection-quantum-hyperlattice
         qubit (list (cons h (encode-basis 'tensor-train '(2) '((1 0) (0 1))))
                     (list (exact-difference 1 h) 1 0)))
        :description "two vectors in one part")
    (expect (exact-equal-p h (probability (make-projection-quantum-hyperlattice
                                           qubit (list (cons h (encode-basis 'tensor-train '(2) '((1 0))))
                                                       (list (exact-difference 1 h) 0 1)))
                                          (projection-onto qubit '((1 0))))))
    (loop for (factors terms) in
          (list (list 2 (list (list (cons 1 (matrix (list (list r)))))))
                (list 2 (list (list (cons 0 (matrix (list (list r)))))))
                (list 2 (list (list (cons 0 (matrix (list (list r 1.0) (list 0 1)))))))
                (list '(2 2) (list (append (first *t-gate*) (first *t-gate*))))
                (list '(0) *t-gate*)
                (list 2 (cons '(0 1) *t-gate*))
                (list 2 (cons '(0 . 1) *t-gate*)))
          do (expect-signals hyperlattice-error (make-linear-map factors terms)))
    (dolist (weight (list 2 r (make-root-two-number 0 -1/2) (make-root-two-number 0 #C(0 1)) 0.5))
      (expect-signals hyperlattice-error (mix-states state state weight)))
    (expect-signals hyperlattice-error
        (mix-states state (make-projection-quantum-hyperlattice pair '((1 1 0 0 0))) 1/2))
    (expect-signals hyperlattice-error (mix-states state (meet-lattice state) 1/2))
    (expect-signals hyperlattice-error (tensor-product state qubit))
    (expect-signals hyperlattice-error (tensor-product qubit state))
    (expect-signals hyperlattice-error (tensor-product state (meet-lattice state)))
    (expect (not (equal-states-p state (tensor-product state state))))
    ;; Two terms that add up to 0, on two factors.
    (let ((x (matrix (list (list 1 0) (list 0 r))))
          (minus-x (matrix (list (list -1 0) (list 0 (make-root-two-number 0 -1)))))
          (y (matrix '((0 1) (1 0)))))
      (let ((zero (make-linear-map '(2 2) (list (list (cons 0 x) (cons 1 y))
                                                (list (cons 0 minus-x) (cons 1 y))))))
        (expect-equal nil (unitary-factor zero))
        (expect-signals hyperlattice-error
            (transform zero (make-projection-quantum-hyperlattice pair '((1 1 0 0 0)))))))
    (expect-signals hyperlattice-error (transform tee plus))
    (expect-signals hyperlattice-error (transform-in-turn (list tee) plus))
    (expect-signals hyperlattice-error
        (transform (make-linear-map 2 (list (list (cons 0 (matrix (list (list r 0) (list 0 0)))))))
                   plus)
        :description "no multiple of a unitary map")
    (expect-signals hyperlattice-error
        (transform (make-linear-map 2 (list (list (cons 0 (matrix (list (list r 0) (list 0 0)))))))
                   (make-projection-quantum-hyperlattice qubit '((1 0 1))))
        :description "to 0")
    (expect-signals hyperlattice-error (transform (make-linear-map '(2 2) *t-gate*) state))
    (expect-signals hyperlattice-error (transform-in-turn (list (list tee 1)) state))
    (expect-signals hyperlattice-error (transform-in-turn (list tee 5) state))
    (expect-signals hyperlattice-error (transform-in-turn (list tee 5) plus))
    (expect-signals type-error (transform-basis tee (encode-basis 'tensor-train '(2) '((1 0)))))
    (expect-signals hyperlattice-error (reduced-state state '(1)))
    (expect-signals hyperlattice-error (draw-values state '() 1 #'exact-shares))
    (expect-signals type-error (draw-values state '(0) -1 #'exact-shares))
    (expect-equal '() (draw-values state '(0) 0 #'exact-shares))
    (expect-signals hyperlattice-error (draw-values state '(0) 2 (constantly '(1 1 0))))
    (expect-signals not-an-element (probability state (top pair)))
    (expect-signals not-an-element (decoherence state plus (top pair)))))
