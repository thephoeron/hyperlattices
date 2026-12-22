;;;; tests/poset/checks.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/poset-test)

(defsuite checks :parent all
  :documentation "The library against the definitions, on every small relation and on drawn ones.")

(deftest every-small-relation (:suite checks :claim "Of the 530 relations on 1, 2 or 3 elements the library takes exactly the 34 preorders for a preordered set and the 23 partial orders for a poset")
  (let ((preorders 0)
        (orders 0)
        (wrong '()))
    (loop for n from 1 to 3
          for elements = (iota n)
          do (dolist (pairs (relations n))
               (flet ((accepted-p (constructor)
                        (valid-p (funcall constructor elements (relation pairs)
                                          :test 'eql :check nil))))
                 (let ((preorder (preorder-p elements pairs))
                       (order (partial-order-p elements pairs)))
                   (when preorder (incf preorders))
                   (when order (incf orders))
                   (unless (and (eq preorder (accepted-p #'make-preordered-set))
                                (eq order (accepted-p #'make-poset)))
                     (push pairs wrong))))))
    (expect-equal '(34 23) (list preorders orders)
                  :description "1 + 4 + 29 preorders, and 1 + 3 + 19 partial orders")
    (expect-equal '() wrong)))

(deftest posets-match-the-model (:suite checks :trials 150 :evidence (:max-failure-rate 1/50) :claim "LEQ, LT, COVERS, PRINCIPAL-IDEAL, PRINCIPAL-FILTER, BOTTOM and TOP of a poset are those of the relation it was made from")
  (with-factors ((order (partial-orders)))
    (destructuring-bind (elements pairs) order
      (let ((p (make-poset elements (relation pairs) :test 'eql)))
        (dolist (x elements)
          (dolist (y elements)
            (expect (eq (below-p pairs x y) (and (leq p x y) t)) "leq")
            (expect (eq (strictly-below-p pairs x y) (and (lt p x y) t)) "lt")
            (expect (eq (and (strictly-below-p pairs x y)
                             (notany (lambda (z) (and (strictly-below-p pairs x z)
                                                      (strictly-below-p pairs z y)))
                                     elements))
                        (and (member (cons x y) (covers p) :test #'equal) t))
                    "covers"))
          (expect-equal (remove-if-not (lambda (y) (below-p pairs y x)) elements)
                        (principal-ideal p x))
          (expect-equal (remove-if-not (lambda (y) (below-p pairs x y)) elements)
                        (principal-filter p x)))
        (expect-equal (find-if (lambda (x) (every (lambda (y) (below-p pairs x y)) elements))
                               elements)
                      (bottom p))
        (expect-equal (find-if (lambda (x) (every (lambda (y) (below-p pairs y x)) elements))
                               elements)
                      (top p))))))

(deftest multilattices-match-the-model (:suite checks :trials 150 :evidence (:max-failure-rate 1/50) :claim "MAKE-MULTILATTICE takes a partial order exactly when each two elements have both kinds of bounds, its operations are the minimal upper and the maximal lower bounds, and it is a lattice exactly when they are associative")
  (with-factors ((order (partial-orders)))
    (destructuring-bind (points relation) order
      ;; With a zero and a unit added, both kinds of bounds are there.
      (dolist (bounded '(nil t))
        (let* ((elements (if bounded (append '(-1) points '(99)) points))
               (pairs (if bounded
                          (append relation
                                  (loop for x in elements collect (cons -1 x))
                                  (loop for x in (rest elements) collect (cons x 99)))
                          relation))
               (m (make-multilattice elements (relation pairs) :test 'eql :check nil)))
          (expect (eq (multilattice-p elements pairs) (valid-p m)) "accepted")
          (dolist (x elements)
            (dolist (y elements)
              (expect (same-set-p (minimal-upper-bounds elements pairs x y) (join-set m x y)))
              (expect (same-set-p (minimal-upper-bounds elements (reversed pairs) x y)
                                  (meet-set m x y)))))
          (when (valid-p m)
            (expect (eq (valid-p m :axioms '(:join-associative :meet-associative))
                        (valid-p m :axioms '(:join-single-valued :meet-single-valued)))
                    "P14")))))))
