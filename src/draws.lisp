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
  (if (= 1 (count-if #'plusp weights))
      (loop for weight in weights collect (if (plusp weight) number 0))
      (let* ((total (reduce #'+ weights))
             (counts (funcall split number (loop for weight in weights collect (/ weight total)))))
        (unless (and (proper-list-p counts)
                     (= (length weights) (length counts))
                     (every (lambda (count) (typep count '(integer 0))) counts)
                     (= number (reduce #'+ counts)))
          (hl-error "~S are not ~D numbers of draws that add up to ~D." counts (length weights) number))
        (when (loop for count in counts
                    for weight in weights
                      thereis (and (zerop weight) (plusp count)))
          (hl-error "~S has draws of a value with probability 0." counts))
        counts)))

(defun %weight-on (weights products)
  "The trace of the operator that has the matrix WEIGHTS on vectors, for the matrix PRODUCTS
with <v_j, v_i> in row i and column j."
  (let ((sum 0))
    (dotimes (i (array-dimension weights 0) (realpart sum))
      (dotimes (j (array-dimension weights 1))
        (setf sum (%plus-product sum (aref weights i j) (aref products i j)))))))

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
    (labels ((found (basis position value)
               "BASIS after VALUE was found at POSITION."
               (let ((d (nth position (factor-dimensions basis))))
                 (transform-basis
                  (make-linear-map (factor-dimensions basis)
                                   (list (list (cons position
                                                     (%matrix d d (lambda (i j)
                                                                    (if (= i j value) 1 0)))))))
                  basis)))
             (go-on (basis positions values number)
               (if (null positions)
                   (list (cons (reverse values) number))
                   (let ((images (loop for value below (nth (first positions)
                                                            (factor-dimensions basis))
                                       collect (found basis (first positions) value))))
                     (loop for image in images
                           for value from 0
                           for count in (%split-number number
                                                       (loop for image in images
                                                             collect (%weight-on
                                                                      weights
                                                                      (inner-products* image)))
                                                       split)
                           unless (zerop count)
                             append (go-on image (rest positions) (cons value values) count)))))
             (inner-products* (basis)
               "<v_j, v_i> in row i and column j."
               (let ((products (inner-products basis basis)))
                 (%matrix (array-dimension products 0) (array-dimension products 1)
                          (lambda (i j) (aref products j i))))))
      (go-on basis positions '() number))))
