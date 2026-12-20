;;;; tests/probabilistic-lattice/models.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/probabilistic-lattice-test)

;;; The cl-falsify suites for HYPERLATTICES/PROBABILITY.  Run them with
;;; (asdf:test-system "hyperlattices/probability") or
;;; (cl-falsify:run 'hyperlattices/probabilistic-lattice-test:all).
;;;
;;; The roadmap's checks run exhaustively over every finite lattice up to
;;; 8 elements and every finite distributive lattice with up to 6
;;; join-irreducible elements.  They compare the library with reference
;;; models written here from the definitions, on plain order relations and
;;; bit masks, without the library's tables.  Passing checks corroborate the
;;; claims on these sizes; they prove nothing beyond them.

(defsuite all :parent hyperlattices-test:all
  :documentation "The tests of probabilistic lattices and the lattice properties.")
(defsuite known-answers :parent all
  :documentation "Fixed examples with answers from Narens' book or worked by hand.")
(defsuite roadmap-checks :parent all
  :documentation "The brute-force checks of ROADMAP.md, milestone 1.1.0.")
(defsuite hardening :parent all
  :documentation "Malformed input, conditions and their reports.")

(defun iota (n) (loop for i below n collect i))

;;; Finite orders as models.  An order on 0..N-1 is a simple vector UP of
;;; bit masks: bit J of (svref UP I) is set when I <= J.

(defstruct (model (:constructor %make-model))
  n up down join-table meet-table)

(defun least-in (up set)
  "The element K of the up-closed bit mask SET whose up-set is SET, or NIL."
  (loop for k below (integer-length set)
        when (and (logbitp k set) (= set (svref up k))) return k))

(defun make-model (n leq)
  "The model of the order LEQ, a predicate on 0..N-1, when it is a lattice;
NIL otherwise."
  (let ((up (make-array n))
        (down (make-array n)))
    (dotimes (i n)
      (setf (svref up i) (loop for j below n when (funcall leq i j) sum (ash 1 j))
            (svref down i) (loop for j below n when (funcall leq j i) sum (ash 1 j))))
    (let ((join (make-array (list n n)))
          (meet (make-array (list n n))))
      (dotimes (i n)
        (dotimes (j n)
          (let ((lub (least-in up (logand (svref up i) (svref up j))))
                (glb (least-in down (logand (svref down i) (svref down j)))))
            (unless (and lub glb)
              (return-from make-model nil))
            (setf (aref join i j) lub (aref meet i j) glb))))
      (%make-model :n n :up up :down down :join-table join :meet-table meet))))

(defun model-leq (m i j) (logbitp j (svref (model-up m) i)))
(defun model-lt (m i j) (and (/= i j) (model-leq m i j)))
(defun model-join (m i j) (aref (model-join-table m) i j))
(defun model-meet (m i j) (aref (model-meet-table m) i j))
(defun model-zero (m) (loop for i below (model-n m) when (= (svref (model-up m) i) (1- (ash 1 (model-n m)))) return i))
(defun model-unit (m) (loop for i below (model-n m) when (= (svref (model-down m) i) (1- (ash 1 (model-n m)))) return i))

(defun model-lattice (m)
  "The library LATTICE of the model M, on the elements 0..N-1."
  (lattice-from-order (iota (model-n m)) (lambda (a b) (model-leq m a b)) :test 'eql))

;;; Every lattice up to a given size.  Element 0 is the zero and N-1 the
;;; unit; the elements between them carry every strict order in which i < j
;;; only when i < j as integers.  Every finite bounded order is isomorphic to
;;; one of these (take a linear extension), so every lattice up to
;;; isomorphism occurs, most of them more than once.

(defun natural-orders (m)
  "Every strict order on 0..M-1 in which i < j only when i < j as integers,
as a simple vector ABOVE of bit masks: bit J of (svref ABOVE I) when I < J."
  (let ((pairs (loop for j below m nconc (loop for i below j collect (cons i j))))
        (orders '()))
    (dotimes (s (ash 1 (length pairs)) (nreverse orders))
      (let ((above (make-array m :initial-element 0)))
        (loop for (i . j) in pairs
              for k from 0
              when (logbitp k s)
                do (setf (svref above i) (logior (svref above i) (ash 1 j))))
        (when (loop for i below m
                    always (loop for j below m
                                 never (and (logbitp j (svref above i))
                                            (/= 0 (logandc2 (svref above j) (svref above i))))))
          (push above orders))))))

(defun all-lattice-models (max-n)
  "Models of every lattice with 1 to MAX-N elements, with repeats."
  (let ((models (list (make-model 1 (lambda (i j) (= i j))))))
    (loop for n from 2 to max-n
          do (dolist (above (natural-orders (- n 2)))
               (let ((model (make-model n (lambda (i j)
                                            (or (= i j) (= i 0) (= j (1- n))
                                                (and (< 0 i (1- n)) (< 0 j (1- n))
                                                     (logbitp (1- j) (svref above (1- i)))))))))
                 (when model (push model models)))))
    (nreverse models)))

(defun order-invariant (m)
  "The sorted sizes of the up-sets and of the down-sets: equal for isomorphic
lattices, so only lattices with equal invariants need an isomorphism test."
  (list (model-n m)
        (sort (map 'list #'logcount (model-up m)) #'<)
        (sort (map 'list #'logcount (model-down m)) #'<)))

(defvar *lattices* nil)

(defun lattices-up-to-8 ()
  "One (MODEL . LATTICE) for every lattice with 1 to 8 elements, up to
isomorphism, computed once and cached.  The library's ISOMORPHIC-P removes
the repeats."
  (or *lattices*
      (setf *lattices*
            (let ((kept '()))
              (dolist (m (all-lattice-models 8) (nreverse kept))
                (let ((lattice (model-lattice m))
                      (invariant (order-invariant m)))
                  (unless (find-if (lambda (k)
                                     (and (equal (second k) invariant)
                                          (isomorphic-p (third k) lattice)))
                                   kept)
                    (push (list m invariant lattice) kept)))))))
  (mapcar (lambda (k) (cons (first k) (third k))) *lattices*))

;;; Reference models of the lattice properties.

(defun model-modular-p (m)
  (let ((n (model-n m)))
    (dotimes (x n t)
      (dotimes (y n)
        (dotimes (z n)
          (when (and (model-leq m x z)
                     (/= (model-join m x (model-meet m y z))
                         (model-meet m (model-join m x y) z)))
            (return-from model-modular-p nil)))))))

(defun model-distributive-p (m)
  (let ((n (model-n m)))
    (dotimes (x n t)
      (dotimes (y n)
        (dotimes (z n)
          (unless (= (model-meet m x (model-join m y z))
                     (model-join m (model-meet m x y) (model-meet m x z)))
            (return-from model-distributive-p nil)))))))

(defun model-complements (m x)
  (loop for y below (model-n m)
        when (and (= (model-join m x y) (model-unit m))
                  (= (model-meet m x y) (model-zero m)))
          collect y))

(defun model-complemented-p (m)
  (loop for x below (model-n m) always (model-complements m x)))

(defun model-boolean-p (m)
  (and (model-distributive-p m) (model-complemented-p m)))

(defun model-pseudocomplement (m x)
  "The greatest y with x meet y = 0, or NIL."
  (let ((disjoint (loop for y below (model-n m)
                        when (= (model-meet m x y) (model-zero m)) collect y)))
    (find-if (lambda (y) (every (lambda (z) (model-leq m z y)) disjoint)) disjoint)))

(defun join-irreducibles (m)
  "The elements with exactly one lower cover."
  (loop for x below (model-n m)
        when (= 1 (loop for y below (model-n m)
                        count (and (model-lt m y x)
                                   (loop for z below (model-n m)
                                         never (and (model-lt m y z) (model-lt m z x))))))
          collect x))

;;; Valuations by exact linear algebra over the rationals.  The valuations of
;;; M with P(0) = 0 are the solutions of a homogeneous linear system in the
;;; unknowns P(0), ..., P(N-1).

(defun null-space (rows n)
  "A basis of the solutions of the homogeneous system ROWS (lists of N
rationals), as a list of simple vectors."
  (let ((rows (mapcar (lambda (r) (coerce r 'simple-vector)) rows))
        (pivots '()))
    ;; Gauss-Jordan elimination.
    (let ((reduced '()))
      (dotimes (col n)
        (let ((pivot (find-if (lambda (r) (/= 0 (svref r col))) rows)))
          (when pivot
            (setf rows (remove pivot rows :test #'eq))
            (let ((p (svref pivot col)))
              (dotimes (k n) (setf (svref pivot k) (/ (svref pivot k) p))))
            (flet ((eliminate (r)
                     (let ((f (svref r col)))
                       (unless (zerop f)
                         (dotimes (k n) (decf (svref r k) (* f (svref pivot k))))))))
              (mapc #'eliminate rows)
              (mapc #'eliminate reduced))
            (push pivot reduced)
            (push col pivots))))
      (loop for free below n
            unless (member free pivots)
              collect (let ((v (make-array n :initial-element 0)))
                        (setf (svref v free) 1)
                        (loop for r in reduced
                              for col in pivots
                              do (setf (svref v col) (- (svref r free))))
                        v)))))

(defun valuation-space (m)
  "A basis of the valuations P of M with P(0) = 0, as simple vectors."
  (let* ((n (model-n m))
         (rows (list (let ((r (make-list n :initial-element 0)))
                       (setf (nth (model-zero m) r) 1)
                       r))))
    (dotimes (i n)
      (loop for j from i below n
            do (let ((r (make-list n :initial-element 0)))
                 (incf (nth (model-join m i j) r))
                 (incf (nth (model-meet m i j) r))
                 (decf (nth i r))
                 (decf (nth j r))
                 (when (some (lambda (c) (/= c 0)) r)
                   (push r rows)))))
    (null-space rows n)))

(defun forced-pair (m basis)
  "A pair (x y) with x < y on which every valuation in the span of BASIS
agrees, or NIL.  Such a pair rules out a strictly monotone valuation."
  (let ((n (model-n m)))
    (dotimes (x n nil)
      (dotimes (y n)
        (when (and (model-lt m x y)
                   (every (lambda (v) (= (svref v x) (svref v y))) basis))
          (return-from forced-pair (list x y)))))))

(defun model-probability-p (m p &key strict)
  "True when the vector P is a probability valuation of M: P(0) = 0, P(1) = 1,
monotone (strictly with STRICT) and satisfying the valuation law."
  (let ((n (model-n m)))
    (and (= 0 (svref p (model-zero m)))
         (= 1 (svref p (model-unit m)))
         (dotimes (x n t)
           (dotimes (y n)
             (when (or (and (model-lt m x y)
                            (if strict
                                (>= (svref p x) (svref p y))
                                (> (svref p x) (svref p y))))
                       (/= (+ (svref p (model-join m x y)) (svref p (model-meet m x y)))
                           (+ (svref p x) (svref p y))))
               (return-from model-probability-p nil)))))))

;;; Distributive lattices as down-sets of finite orders (Birkhoff).  A
;;; down-set is a bit mask; join is LOGIOR and meet LOGAND.

(defun downsets (above k)
  "The down-sets of the strict order ABOVE on 0..K-1, as bit masks."
  (loop for mask below (ash 1 k)
        when (dotimes (i k t)
               (when (and (logbitp i mask)
                          (loop for j below k
                                thereis (and (logbitp i (svref above j)) (not (logbitp j mask)))))
                 (return nil)))
          collect mask))

(defun distributive-lattices (max-points)
  "For every strict order ABOVE on 0..K-1, K from 0 to MAX-POINTS, in which
i < j only when i < j as integers, the list of its down-sets.  Every finite
distributive lattice with at most MAX-POINTS join-irreducible elements
occurs, most of them more than once."
  (loop for k from 0 to max-points
        nconc (mapcar (lambda (above) (downsets above k)) (natural-orders k))))

(defun mask-pseudocomplement (downs a)
  "The union of the down-sets disjoint from A: its pseudocomplement."
  (reduce #'logior (remove-if-not (lambda (x) (zerop (logand x a))) downs)))

(defun downset-lattice (downs)
  (make-lattice downs #'logior #'logand :test 'eql :check nil))
