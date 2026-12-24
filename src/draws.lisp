;;;; draws.lisp -- the values of factors that a measurement can find

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; Many measurements of one state share most of their work, since those that found the same
;;;; values so far have the same chances for the next one. So they go through the factors
;;;; together, and part where they find different values. Chance itself comes from outside: a
;;;; function says how many of them find which value, and this library draws nothing.

(in-package #:hyperlattices/linear-map)

(defun %split-number (number weights split)
  "How many of NUMBER draws find each value, when the values have probabilities in the ratio of
the list WEIGHTS. SPLIT, a function of NUMBER and the list of the probabilities, decides it
when more than one value is possible."
  (if (= 1 (count-if #'plusp weights :key #'exact-sign))
      (loop for weight in weights collect (if (plusp (exact-sign weight)) number 0))
      (let* ((total (reduce #'exact-sum weights))
             (counts (funcall split number (loop for weight in weights
                                                 collect (exact-quotient weight total)))))
        (unless (and (proper-list-p counts)
                     (= (length weights) (length counts))
                     (every (lambda (count) (typep count '(integer 0))) counts)
                     (= number (reduce #'+ counts)))
          (hl-error "~S are not ~D numbers of draws that add up to ~D." counts (length weights) number))
        (when (loop for count in counts
                    for weight in weights
                      thereis (and (plusp count) (zerop (exact-sign weight))))
          (hl-error "~S has draws of a value with probability 0." counts))
        counts)))

(defun %weight-on (weights products)
  "The trace of the operator that has the matrix WEIGHTS on vectors, for the matrix PRODUCTS
with <v_j, v_i> in row i and column j. Both matrices may have the root of 2 in them."
  (flet ((sum-of (weights products)
           (let ((sum 0))
             (when (and weights products)
               (dotimes (i (array-dimension weights 0))
                 (dotimes (j (array-dimension weights 1))
                   (setf sum (%plus-product sum (aref weights i j) (aref products i j))))))
             (realpart sum))))
    (let ((p (%rational-part weights))
          (q (%root-part weights))
          (s (%rational-part products))
          (u (%root-part products)))
      (if (or q u)
          (make-root-two-number (+ (sum-of p s) (* 2 (sum-of q u)))
                                (+ (sum-of p u) (sum-of q s)))
          (sum-of p s)))))

(defun %draw-one-by-one (basis weights positions number split products-of)
  "%DRAW-VALUES with a basis of its own for each list of values, for a state with the matrix WEIGHTS
on vectors whose inner products are the values of PRODUCTS-OF on two bases."
  (labels ((found (basis position value)
             "BASIS after VALUE was found at POSITION."
             (let ((d (nth position (factor-dimensions basis))))
               (transform-basis
                (make-linear-map (factor-dimensions basis)
                                 (list (list (cons position
                                                   (%matrix d d (lambda (i j)
                                                                  (if (= i j value) 1 0)))))))
                basis)))
           (weight-of (basis)
             (%weight-on weights (%transposed (funcall products-of basis basis))))
           (go-on (basis positions values number)
             (if (null positions)
                 (list (cons (reverse values) number))
                 (let ((images (loop for value below (nth (first positions)
                                                          (factor-dimensions basis))
                                     collect (found basis (first positions) value))))
                   (loop for image in images
                         for value from 0
                         for count in (%split-number number (mapcar #'weight-of images) split)
                         unless (zerop count)
                           append (go-on image (rest positions) (cons value values) count))))))
    (go-on basis positions '() number)))

(defgeneric %traced-out (basis weights positions)
  (:documentation "The partial trace of the operator with the matrix WEIGHTS on BASIS over all factors
but those at the increasing list POSITIONS: vectors in these, and a matrix on them. An encoding
needs no method of its own, since HYPERLATTICES/PROJECTION-HYPERLATTICE has one for all."))

(defgeneric %draw-values (basis weights positions number split)
  (:documentation "The values that NUMBER measurements of the factors at the increasing list
POSITIONS find in the state with the matrix WEIGHTS on BASIS, as DRAW-VALUES returns them. An
encoding needs no method of its own, but one that doesn't make a state for each value can be
much faster.")
  (:method (basis weights positions number split)
    (%draw-one-by-one basis weights positions number split #'inner-products)))

(defgeneric %draw-root-two-values (basis weights positions number split)
  (:documentation "What %DRAW-VALUES returns, in the state with the matrix WEIGHTS on the vectors
V v of ROOT-TWO-MAP for the vectors v of BASIS, whose last factor is the added one. WEIGHTS and the
probabilities may have the root of 2 in them. An encoding needs no method of its own.")
  (:method (basis weights positions number split)
    (%draw-one-by-one basis weights positions number split #'%root-two-products)))
