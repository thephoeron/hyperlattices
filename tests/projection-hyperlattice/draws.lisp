;;;; tests/projection-hyperlattice/draws.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/projection-hyperlattice-test)

;;; What measurements find. No chance is needed to test it: when N is a common denominator of
;;; the probabilities of all lists of values, a SPLIT that gives each value its exact share
;;; always finds whole numbers, and each list of values comes N times its probability.

(defsuite draws :parent all
  :documentation "The checks of ROADMAP.md, milestone 2.3.0, on drawn values.")

(defun exact-shares (number probabilities)
  "The part of NUMBER for each of PROBABILITIES."
  (loop for p in probabilities collect (* number p)))

(defun lists-of-values (dimensions)
  "Every list of a value for each of DIMENSIONS, in increasing order."
  (if (null dimensions)
      (list '())
      (loop with rest = (lists-of-values (rest dimensions))
            for value below (first dimensions)
            append (loop for values in rest collect (cons value values)))))

(defun expected-shares (matrix factors positions)
  "The least common denominator N of the probabilities that the density matrix MATRIX on FACTORS
gives to the values at POSITIONS, and the list of conses (VALUES . N times the probability) of
those that can be found."
  (let* ((reduced (partial-trace matrix factors positions))
         (probabilities (loop for k below (array-dimension reduced 0) collect (aref reduced k k)))
         (number (reduce #'lcm probabilities :key #'denominator)))
    (values (loop for values in (lists-of-values (loop for k in positions collect (nth k factors)))
                  for p in probabilities
                  unless (zerop p) collect (cons values (* number p)))
            number)))

(defun independent-p (mixture width)
  "True when no part of MIXTURE has the weight 0, and its vectors, of WIDTH numbers, are
independent. LISTED-VECTORS has no method that takes a basis from others."
  (and (notany (lambda (part) (zerop (car part))) mixture)
       (= (length mixture) (length (row-echelon (mapcar #'cdr mixture) width)))))

(deftest check-draws-against-the-density-matrix
    (:suite draws :trials 150 :evidence (:max-failure-rate 1/40)
     :claim "Draws of a drawn list of factors in a drawn state, pure or mixed, find each list of values with its probability in the density matrix, in increasing order, with both encodings and with one that has no method for it")
  (with-factors ((system (entangled-systems)))
    (destructuring-bind (factors width seed) system
      (let* ((prng (make-prng seed))
             (positions (or (loop for k below (length factors)
                                  when (zerop (prng-below prng 2)) collect k)
                            (list (prng-below prng (length factors)))))
             (mixture (if (zerop (prng-below prng 2))
                          (drawn-mixture prng width)
                          (let ((vectors (or (remove-if (lambda (v) (every #'zerop v))
                                                        (entangled-vectors prng factors 2))
                                             (list (loop repeat width collect 1)))))
                            (loop for v in vectors collect (cons (/ (length vectors)) v))))))
        (multiple-value-bind (expected number)
            (expected-shares (mixture-matrix mixture) factors positions)
          (observe :lists (length expected))
          (dolist (encoding (if (independent-p mixture width)
                                '(tensor-train flat-basis listed-vectors)
                                '(tensor-train flat-basis)))
            (let ((state (make-projection-quantum-hyperlattice
                          (make-projection-hyperlattice factors :encoding encoding) mixture)))
              (expect-equal expected (draw-values state positions number #'exact-shares)))))))))

(deftest check-what-a-split-is-asked
    (:suite draws :trials 120
     :claim "SPLIT is asked only where more than one value is possible, with probabilities that add up to 1, for the numbers that it gave before, and the numbers that are found add up to the number that was asked for")
  (with-factors ((encoding (encodings))
                 (system (entangled-systems)) (number (integers 0 40)))
    (destructuring-bind (factors width seed) system
      (let* ((prng (make-prng seed))
             (state (make-projection-quantum-hyperlattice (make-projection-hyperlattice factors :encoding encoding)
                                                          (drawn-mixture prng width)))
             (positions (loop for k below (length factors) collect k))
             (found (draw-values state positions number
                                 (lambda (n probabilities)
                                   (expect (<= 1 n number))
                                   (expect-equal 1 (reduce #'+ probabilities))
                                   (expect (< 1 (count-if #'plusp probabilities)))
                                   (expect (notany #'minusp probabilities))
                                   ;; All of them at one possible value, or parted between two.
                                   (let* ((possible (loop for p in probabilities
                                                          for value from 0
                                                          when (plusp p) collect value))
                                          (one (nth (prng-below prng (length possible)) possible))
                                          (other (nth (prng-below prng (length possible)) possible))
                                          (part (prng-below prng (1+ n))))
                                     (loop for nil in probabilities
                                           for value from 0
                                           collect (+ (if (= value one) part 0)
                                                      (if (= value other) (- n part) 0))))))))
        (expect-equal number (reduce #'+ found :key #'cdr))
        (expect (every #'plusp (mapcar #'cdr found)))
        (expect-equal (length found) (length (remove-duplicates found :key #'car :test #'equal)))))))

(deftest draws-on-many-factors
    (:suite draws
     :claim "On 3000 qubits a GHZ state is asked for its first qubit only and has two lists of values, any of its qubits agree, and a state with one 1 somewhere gives it to one of the qubits that were looked at, or to none")
  (let* ((count 3000)
         (all (loop for k below count collect k))
         (h (make-projection-hyperlattice (make-list count :initial-element 2)))
         (zero (product-vector h (make-list count :initial-element '(1 0))))
         (cnot (make-linear-map '(2 2) (controlled-x '(0) 1)))
         (hadamard (make-linear-map 2 (list (list (cons 0 (matrix '((1 1) (1 -1))))))))
         (ghz (transform-in-turn (cons (list hadamard 0)
                                       (loop for k from 1 below count
                                             collect (list cnot 0 k)))
                                 (make-projection-quantum-hyperlattice h zero)))
         (asked 0))
    (flet ((halves (number probabilities)
             (incf asked)
             (expect-equal '(1/2 1/2) probabilities)
             (list (- number 3) 3)))
      (expect-equal (list (cons (make-list count :initial-element 0) 7)
                          (cons (make-list count :initial-element 1) 3))
                    (draw-values ghz all 10 #'halves))
      (expect-equal '(((0 0 0) . 7) ((1 1 1) . 3)) (draw-values ghz '(5 40 2999) 10 #'halves))
      (expect-equal 2 asked)))
  ;; |100...> + |010...> + ... on 40 qubits, of which three are looked at.
  (let* ((count 40)
         (h (make-projection-hyperlattice (make-list count :initial-element 2)))
         (state (transform (make-linear-map (make-list count :initial-element 2)
                                            (loop for k below count
                                                  collect (list (cons k (matrix '((0 1) (1 0)))))))
                           (make-projection-quantum-hyperlattice
                            h (product-vector h (make-list count :initial-element '(1 0)))))))
    (expect-equal '(((0 0 0) . 37) ((0 0 1) . 1) ((0 1 0) . 1) ((1 0 0) . 1))
                  (draw-values state '(3 20 21) 40 #'exact-shares))))

(deftest refusals-of-draws
    (:suite draws
     :claim "Positions that are no increasing list of factors, numbers of draws that are none, answers of SPLIT that can't be, and what has no state are refused, and the state stays as it was")
  (dolist (positions '(() (2) (-1) (1 0) (0 0) (0 . 1) 0 (:a)))
    (expect-signals hyperlattice-error (draw-values *bell* positions 1 #'exact-shares)))
  (dolist (number '(-1 1/2 1.0 nil))
    (expect-signals type-error (draw-values *bell* '(0) number #'exact-shares)))
  (dolist (answer '((1) (1 1 0) (3 -1) (2 1) (1/2 3/2) nil 2 (1 . 1)))
    (expect-signals hyperlattice-error (draw-values *bell* '(0 1) 2 (constantly answer))
                    :description (format nil "~S" answer)))
  (expect-signals hyperlattice-error
      (draw-values (make-projection-quantum-hyperlattice (make-projection-hyperlattice 3) '((1 1 1 0)))
                   '(0) 3 (constantly '(1 1 1)))
    :description "a value with probability 0")
  (expect-signals type-error (draw-values *two-qubits* '(0) 1 #'exact-shares))
  (expect-equal '() (draw-values *bell* '(0 1) 0 #'exact-shares))
  (expect (equalp (scaled (matrix '((1 0 0 1) (0 0 0 0) (0 0 0 0) (1 0 0 1))) 1/2)
                  (density-matrix *bell*))))
