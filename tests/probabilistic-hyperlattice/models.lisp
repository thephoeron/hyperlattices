;;;; tests/probabilistic-hyperlattice/models.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/probabilistic-hyperlattice-test)

;;; The tests of probabilistic hyperlattices: the postulate of milestone
;;; 1.2.0 of ROADMAP.md, and its three brute-force checks.  The reference
;;; models below work on plain integers 0..N-1 and lists, written from the
;;; postulate, without the library's tables.  A join table here is a 2D
;;; array of bit masks: bit Z of (aref TABLE I J) when Z is in I join J.

(defsuite all :parent hyperlattices-test:all
  :documentation "The tests of probabilistic hyperlattices.")
(defsuite known-answers :parent all
  :documentation "Fixed examples, worked by hand.")
(defsuite roadmap-checks :parent all
  :documentation "The brute-force checks of ROADMAP.md, milestone 1.2.0.")
(defsuite hardening :parent all
  :documentation "Malformed input and refusals.")

(defparameter *readings* '(:least :every :bound)
  "The readings of the hyper-valuation law, in the order the checks report them.")

(defun members (set n)
  "The elements of the bit mask SET, below N, in order."
  (loop for z below n when (logbitp z set) collect z))

;;; The hyper-valuation law, on one pair

(defun law-holds-p (reading p i j meet set n)
  "True when the pair I, J, whose meet is MEET and whose join is the bit mask
SET, satisfies the hyper-valuation law of READING under the probability
vector P."
  (let ((left (+ (aref p i) (aref p j)))
        (values-on-join (mapcar (lambda (z) (aref p z)) (members set n))))
    (ecase reading
      (:least (= left (+ (aref p meet) (reduce #'min values-on-join))))
      (:every (every (lambda (v) (= left (+ (aref p meet) v))) values-on-join))
      (:bound (every (lambda (v) (<= left (+ (aref p meet) v))) values-on-join)))))

(defun model-hyper-valuation-p (m table p reading)
  "True when the join TABLE on the lattice model M, with M's meet, satisfies
the hyper-valuation law of READING under P."
  (let ((n (model-n m)))
    (loop for i below n
          always (loop for j below n
                       always (law-holds-p reading p i j (model-meet m i j) (aref table i j) n)))))

;;; Probabilities

(defun strict-probabilities (m denominator)
  "Every probability vector on the lattice model M with P(0) = 0, P(1) = 1,
values in multiples of 1/DENOMINATOR, and x < y implying P(x) < P(y)."
  (let* ((n (model-n m)) (zero (model-zero m)) (unit (model-unit m)) (result '()))
    (when (> n 1)
      (labels ((walk (i p)
                 (cond ((= i n)
                        (when (loop for a below n
                                    always (loop for b below n
                                                 never (and (model-lt m a b) (>= (aref p a) (aref p b)))))
                          (push (copy-seq p) result)))
                       ((= i zero) (setf (aref p i) 0) (walk (1+ i) p))
                       ((= i unit) (setf (aref p i) 1) (walk (1+ i) p))
                       (t (loop for k from 1 below denominator
                                do (setf (aref p i) (/ k denominator))
                                   (walk (1+ i) p))))))
        (walk 0 (make-array n))))
    (nreverse result)))

(defun height-vector (m)
  "The normalized height of each element of the lattice model M: the length
of a longest chain from the zero up to it, over the height of M."
  (let* ((n (model-n m))
         (rank (make-array n :initial-element 0))
         (order (sort (iota n) #'< :key (lambda (i) (loop for j below n count (model-lt m j i))))))
    (dolist (i order)
      (dolist (j order)
        (when (model-lt m j i)
          (setf (aref rank i) (max (aref rank i) (1+ (aref rank j)))))))
    (let ((top (aref rank (model-unit m))))
      (map 'simple-vector (lambda (r) (/ r top)) rank))))

;;; Join tables

(defun upset-table (m)
  "The join table of the upset hyperlattice of the lattice model M: i join j
is every element above the lattice join of i and j."
  (let* ((n (model-n m)) (table (make-array (list n n))))
    (dotimes (i n table)
      (dotimes (j n)
        (setf (aref table i j)
              (loop for z below n when (model-leq m (model-join m i j) z) sum (ash 1 z)))))))

(defun lattice-table (m)
  "The join table of the lattice model M itself: singletons."
  (let* ((n (model-n m)) (table (make-array (list n n))))
    (dotimes (i n table)
      (dotimes (j n)
        (setf (aref table i j) (ash 1 (model-join m i j)))))))

(defun pair-candidates (m i j)
  "Every join set for the pair I, J that the idempotence and absorption axioms
of a join hyperlattice allow, with M's meet: it holds max(i, j) when I and J
are comparable, and otherwise an element above I and one above J."
  (let ((n (model-n m)))
    (loop for set from 1 below (ash 1 n)
          when (cond ((model-leq m i j) (logbitp j set))
                     ((model-leq m j i) (logbitp i set))
                     (t (and (some (lambda (z) (model-leq m i z)) (members set n))
                             (some (lambda (z) (model-leq m j z)) (members set n)))))
            collect set)))

(defun extend (table a b n)
  "The join of the bit masks A and B under TABLE, or NIL when an entry it
needs is not filled in yet."
  (let ((result 0))
    (dolist (x (members a n) result)
      (dolist (y (members b n))
        (let ((entry (aref table x y)))
          (unless entry (return-from extend nil))
          (setf result (logior result entry)))))))

(defun associative-so-far-p (table n)
  "True when no triple whose joins are all filled in breaks associativity."
  (loop for x below n
        always (loop for y below n
                     always (loop for z below n
                                  always (let ((xy (aref table x y)) (yz (aref table y z)))
                                           (or (null xy) (null yz)
                                               (let ((left (extend table xy (ash 1 z) n))
                                                     (right (extend table (ash 1 x) yz n)))
                                                 (or (null left) (null right) (= left right)))))))))

(defun join-tables (m &key reading p (visit (constantly nil)))
  "The number of join tables that make a join hyperlattice with the meet of
the lattice model M; with READING and P, only those that also satisfy the
hyper-valuation law.  Calls VISIT on each, a 2D array it must copy to keep.
The search fills in one pair at a time, with only the sets each pair's own
axioms (and law) allow, and backtracks when associativity fails."
  (let* ((n (model-n m))
         (pairs (loop for i below n nconc (loop for j from i below n collect (cons i j))))
         (choices (mapcar (lambda (pair)
                            (destructuring-bind (i . j) pair
                              (remove-if-not (lambda (set)
                                               (or (null reading)
                                                   (law-holds-p reading p i j (model-meet m i j) set n)))
                                             (pair-candidates m i j))))
                          pairs))
         (table (make-array (list n n) :initial-element nil))
         (count 0))
    (labels ((walk (pairs choices)
               (if (null pairs)
                   (progn (incf count) (funcall visit table))
                   (destructuring-bind (i . j) (first pairs)
                     (dolist (set (first choices))
                       (setf (aref table i j) set (aref table j i) set)
                       (when (associative-so-far-p table n)
                         (walk (rest pairs) (rest choices)))
                       (setf (aref table i j) nil (aref table j i) nil))))))
      (walk pairs choices)
      count)))

;;; From models to the library

(defun table-hyperlattice (m table &key (check nil))
  "The library HYPERLATTICE on 0..N-1 with the join TABLE and M's meet."
  (let ((n (model-n m)))
    (make-hyperlattice (iota n)
                       (lambda (a b) (members (aref table a b) n))
                       (lambda (a b) (model-meet m a b))
                       :test 'eql :check check :strong nil)))

(defun probability-function (p)
  "The probability vector P as a function of an element index."
  (lambda (x) (aref p x)))

(defun library-law-p (m table p reading)
  "True when the library accepts the hyper-valuation law of READING on the
join TABLE with M's meet and the probability vector P."
  (valid-p (make-probabilistic-hyperlattice (table-hyperlattice m table) (probability-function p)
                                            :reading reading :check nil)
           :axioms '(:hyper-valuation)))

(defun lattices-between (low high)
  "The (MODEL . LATTICE) of every lattice with LOW to HIGH elements."
  (remove-if-not (lambda (e) (<= low (model-n (car e)) high)) (lattices-up-to-8)))

(defun describe-model (m)
  "A printable description of the lattice model M, for a failure report."
  (list :n (model-n m)
        :order (loop for i below (model-n m)
                     nconc (loop for j below (model-n m)
                                 when (model-lt m i j) collect (list i j)))))
