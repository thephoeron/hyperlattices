;;;; tests/ortholattice/models.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/ortholattice-test)

;;; The tests of ortholattices and orthomodular lattices.  The reference
;;; models work on the lattice models of the 1.1.0 tests (elements 0..N-1,
;;; with join and meet tables), without the library's tables.  In every
;;; ortholattice model the zero is 0, the unit is 1, and the orthocomplement
;;; of I is (LOGXOR I 1).

(defsuite all :parent hyperlattices-test:all
  :documentation "The tests of ortholattices and orthomodular lattices.")
(defsuite known-answers :parent all
  :documentation "Fixed examples, worked by hand.")
(defsuite roadmap-checks :parent all
  :documentation "The brute-force checks of ROADMAP.md, milestone 1.4.0, on the lattices themselves.")
(defsuite hardening :parent all
  :documentation "Malformed input and refusals.")

(defun model-perp (x)
  "The orthocomplement of X in an ortholattice model."
  (logxor x 1))

;;; Every small ortholattice.  Between two complementary pairs {i, i'} and
;;; {j, j'} there are only five possible orders: none, i < j, i < j', i' < j
;;; and i' < j', each with its reverse for the complements, since two of them
;;; together would put an element below a pair of complements.  So the orders
;;; on K + 1 pairs extend the orders on K pairs, and isomorphic copies are
;;; removed at each step.  A strict order is a vector ABOVE of bit masks: bit
;;; J of (svref ABOVE I) is set when I < J, for the elements other than 0 and 1.

(defun orthocomplemented-order-p (above)
  "True when the strict order ABOVE is transitive and no element is below
itself or its complement."
  (loop with size = (length above)
        for i from 2 below size
        for ai = (svref above i)
        never (or (logbitp i ai)
                  (logbitp (model-perp i) ai)
                  (loop for j from 2 below size
                          thereis (and (logbitp j ai)
                                       (/= 0 (logandc2 (svref above j) ai)))))))

(defun order-key (above)
  "A list equal for isomorphic orders: for each pair, the numbers of elements
above its two members, smaller first; the list sorted."
  (sort (loop for i from 2 below (length above) by 2
              for a = (logcount (svref above i))
              for b = (logcount (svref above (1+ i)))
              collect (+ (* 100 (min a b)) (max a b)))
        #'<))

(defun isomorphic-orders-p (a b)
  "True when a map of the elements that respects complements takes the order A
to the order B."
  (let* ((size (length a))
         (image (make-array size :initial-element nil)))
    (labels ((fits-p (i)
               (loop for j from 2 to i
                     always (and (eq (logbitp j (svref a i))
                                     (logbitp (svref image j) (svref b (svref image i))))
                                 (eq (logbitp i (svref a j))
                                     (logbitp (svref image i) (svref b (svref image j)))))))
             (extend (i used)
               (or (= i size)
                   (loop for v from 2 below size
                           thereis (and (not (logbitp v used))
                                        (progn (setf (svref image i) v
                                                     (svref image (1+ i)) (model-perp v))
                                               (fits-p (1+ i)))
                                        (extend (+ i 2)
                                                (logior used (ash 1 v) (ash 1 (model-perp v)))))))))
      (extend 2 0))))

(defun extended-orders (orders)
  "Every order that extends one of ORDERS, all of one size, by a new
complementary pair, up to isomorphism."
  (let* ((size (length (first orders)))
         (new (+ size 2))
         (classes (make-hash-table :test 'equal))
         (above (make-array new :initial-element 0)))
    (labels ((relate (i j)
               (setf (svref above i) (logior (svref above i) (ash 1 j))
                     (svref above (model-perp j)) (logior (svref above (model-perp j))
                                                          (ash 1 (model-perp i)))))
             (keep ()
               (when (orthocomplemented-order-p above)
                 (let ((key (order-key above)))
                   (unless (find-if (lambda (other) (isomorphic-orders-p above other))
                                    (gethash key classes))
                     (push (copy-seq above) (gethash key classes))))))
             (choose (i)
               (if (>= i size)
                   (keep)
                   (let ((saved (copy-seq above)))
                     (choose (+ i 2))
                     (loop for (x y) in (list (list i size) (list i (1+ size))
                                              (list (1+ i) size) (list (1+ i) (1+ size)))
                           do (replace above saved)
                              (relate x y)
                              (choose (+ i 2)))
                     (replace above saved)))))
      (dolist (order orders)
        (fill above 0)
        (replace above order)
        (choose 2)))
    (loop for class being the hash-values of classes nconc (copy-list class))))

(defun order-model (above)
  "The model of the order ABOVE with 0 below and 1 above everything, or NIL
when it is not a lattice in which every element and its complement meet in 0."
  (let ((m (make-model (length above)
                       (lambda (i j)
                         (or (= i j) (= i 0) (= j 1)
                             (and (< 1 i) (< 1 j) (logbitp j (svref above i))))))))
    (and m
         (loop for x below (model-n m)
               always (and (= 0 (model-meet m x (model-perp x)))
                           (= 1 (model-join m x (model-perp x)))))
         m)))

(defun small-ortholattices (max-size)
  "A model of every ortholattice of 2 to MAX-SIZE elements, up to an
isomorphism that respects complements, smallest first."
  (loop for size from 2 to max-size by 2
        for orders = (list (make-array 2 :initial-element 0)) then (extended-orders orders)
        nconc (remove nil (mapcar #'order-model orders))))

;;; Orthogonality, the orthomodular law and Narens' conditions

(defun model-orthogonal-p (m x y)
  "True when X <= Y' in the model M."
  (model-leq m x (model-perp y)))

(defun orthogonal-pairs (m)
  "Every pair (x y), x < y as integers, of non-zero orthogonal elements of M."
  (loop for x from 1 below (model-n m)
        nconc (loop for y from (1+ x) below (model-n m)
                    when (model-orthogonal-p m x y) collect (list x y))))

(defun every-pair-p (m test)
  "True when TEST holds for every two elements of the model M."
  (dolist (x (iota (model-n m)) t)
    (dolist (y (iota (model-n m)))
      (unless (funcall test x y)
        (return-from every-pair-p nil)))))

(defun model-orthomodular-p (m)
  "The orthomodular law (Narens, Eq. 2.55): x <= y implies y = x v (x' ^ y)."
  (every-pair-p m (lambda (x y)
                    (or (not (model-leq m x y))
                        (= y (model-join m x (model-meet m (model-perp x) y)))))))

(defun model-commutes-p (m x y)
  "X = (X ^ Y) v (X ^ Y') (Narens, Def. 2.26)."
  (= x (model-join m (model-meet m x y) (model-meet m x (model-perp y)))))

(defun generated (m x y)
  "The elements of the subalgebra of M generated by X and Y."
  (let ((set (remove-duplicates (list 0 1 x y))))
    (loop
      (let ((new (remove-duplicates
                  (append set
                          (mapcar #'model-perp set)
                          (loop for a in set
                                nconc (loop for b in set
                                            collect (model-join m a b)
                                            collect (model-meet m a b)))))))
        (when (= (length new) (length set))
          (return set))
        (setf set new)))))

(defun distributive-on-p (m set)
  "True when the distributive law holds in M for the elements of SET."
  (loop for x in set
        always (loop for y in set
                     always (loop for z in set
                                  always (= (model-meet m x (model-join m y z))
                                            (model-join m (model-meet m x y) (model-meet m x z)))))))

(defun narens-conditions (m)
  "The truth in M of the five conditions of Narens, Thm. 2.25, in his order,
and of the unconditional form of the orthomodular law, his Eq. 2.56.  A
subalgebra isomorphic to O6 is generated by any two of its elements x < y
with y ^ x' = 0, and has 6 elements."
  (list (model-orthomodular-p m)
        (every-pair-p m (lambda (x y)
                          (or (not (model-leq m x y)) (= x y)
                              (/= 0 (model-meet m y (model-perp x))))))
        (every-pair-p m (lambda (x y)
                          (or (not (model-leq m x y)) (= x y)
                              (/= 0 (model-meet m y (model-perp x)))
                              (let ((set (generated m x y)))
                                (or (/= 6 (length set)) (distributive-on-p m set))))))
        (every-pair-p m (lambda (x y)
                          (or (not (model-leq m x y))
                              (distributive-on-p m (generated m x y)))))
        (every-pair-p m (lambda (x y)
                          (eq (model-commutes-p m x y) (model-commutes-p m y x))))
        (every-pair-p m (lambda (x y)
                          (= (model-join m x y)
                             (model-join m x (model-meet m (model-perp x) (model-join m x y))))))))

(defun ortholattice-of (m)
  "The library's ORTHOLATTICE on the elements of the model M."
  (make-ortholattice (model-lattice m) #'model-perp))

(defun orthomodular-lattice-of (m)
  "The library's ORTHOMODULAR-LATTICE on the elements of the model M."
  (make-orthomodular-lattice (model-lattice m) #'model-perp))

;;; Complementations of a lattice that has none given

(defun complementations (m)
  "Every map of the elements of the model M to complements that satisfies both
De Morgan laws, as a vector."
  (let* ((n (model-n m))
         (image (make-array n))
         (found '())
         (options (loop for x below n
                        collect (loop for y below n
                                      when (and (= (model-zero m) (model-meet m x y))
                                                (= (model-unit m) (model-join m x y)))
                                        collect y))))
    (labels ((lawful-p ()
               (every-pair-p m (lambda (x y)
                                 (and (= (svref image (model-join m x y))
                                         (model-meet m (svref image x) (svref image y)))
                                      (= (svref image (model-meet m x y))
                                         (model-join m (svref image x) (svref image y)))))))
             (choose (x rest)
               (if (null rest)
                   (when (lawful-p) (push (copy-seq image) found))
                   (dolist (y (first rest))
                     (setf (svref image x) y)
                     (choose (1+ x) (rest rest))))))
      (choose 0 options))
    found))

(defun involution-p (map)
  "True when the vector MAP, applied twice, gives every index back."
  (loop for x below (length map) always (= x (svref map (svref map x)))))

(defun order-reversing-p (m map)
  "True when x <= y implies MAP(y) <= MAP(x) in the model M."
  (every-pair-p m (lambda (x y)
                    (or (not (model-leq m x y))
                        (model-leq m (svref map y) (svref map x))))))

;;; A lattice with no state

(defun affine-plane-blocks ()
  "The blocks of a stateless orthomodular lattice, over the atoms 0 to 35.
The atoms are the incidences (point, line) of the affine plane of order 3,
which has 9 points, 12 lines, 3 points on a line and 4 lines through a point.
Each point gives a block of its 4 incidences and each line a block of its 3.
Returns the 9 point blocks and the 12 line blocks."
  (let* ((lines (loop for (a b) in '((1 0) (0 1) (1 1) (1 2))
                      nconc (loop for c below 3 collect (list a b c))))
         (incidences (loop for line in lines
                           nconc (destructuring-bind (a b c) line
                                   (loop for x below 3
                                         nconc (loop for y below 3
                                                     when (= c (mod (+ (* a x) (* b y)) 3))
                                                       collect (cons (list x y) line)))))))
    (flet ((atoms-with (key value)
             (loop for incidence in incidences
                   for k from 0
                   when (equal value (funcall key incidence)) collect k)))
      (values (loop for x below 3
                    nconc (loop for y below 3 collect (atoms-with #'car (list x y))))
              (loop for line in lines collect (atoms-with #'cdr line))))))
