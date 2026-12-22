;;;; tests/hierarchy/definitions.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; A type is a signature and a set of axioms. Here the axioms of every type are
;;;; written again from their definitions, on plain bit tables, so that a mistake
;;;; in the library can't hide in its own checkers. A set of elements is an integer
;;;; whose bit I says that element I is in it.

(in-package #:hyperlattices/hierarchy-test)

(defsuite all :parent hyperlattices-test:all
  :documentation "The class hierarchy against the axioms of the types.")

(defstruct (sample (:conc-name nil))
  "A finite structure. PERP, VALUE and FORM are NIL when it has none."
  (name nil :type t)
  (size 0 :type fixnum)
  (joins #() :type simple-vector)
  (meets #() :type simple-vector)
  (perp nil :type (or null simple-vector))
  (value nil :type (or null simple-vector))
  (form nil :type (or null simple-vector)))

;;; Reading the tables

(declaim (inline entry join-of meet-of below-p))

(defun entry (table n i j)
  "Entry I, J of TABLE, which has rows of N."
  (svref table (+ (* i n) j)))

(defun join-of (s i j)
  "The set I join J in S."
  (entry (joins s) (size s) i j))

(defun meet-of (s i j)
  "The set I meet J in S."
  (entry (meets s) (size s) i j))

(defun below-p (s i j)
  "True when I is in I meet J."
  (logbitp i (meet-of s i j)))

(defun extend (table n a b)
  "The union of the entries I, J of TABLE for I in the set A and J in the set B."
  (let ((union 0))
    (dotimes (i n union)
      (when (logbitp i a)
        (dotimes (j n)
          (when (logbitp j b)
            (setf union (logior union (entry table n i j)))))))))

(defun every-pair-p (s test)
  "True when TEST is true of each pair of indices of S."
  (dotimes (i (size s) t)
    (dotimes (j (size s))
      (unless (funcall test i j)
        (return-from every-pair-p nil)))))

(defun every-triple-p (s test)
  "True when TEST is true of each triple of indices of S."
  (dotimes (i (size s) t)
    (dotimes (j (size s))
      (dotimes (k (size s))
        (unless (funcall test i j k)
          (return-from every-triple-p nil))))))

(defun singleton-p (set)
  "True when SET has exactly one member."
  (= 1 (logcount set)))

(defun member-of (set)
  "The least member of the non-empty SET."
  (1- (integer-length (logand set (- set)))))

(defun members (set)
  "The members of SET, in increasing order."
  (loop for i below (integer-length set)
        when (logbitp i set) collect i))

;;; The axioms of join and meet

(defun operation-p (table n)
  "True when TABLE holds an idempotent, commutative and associative
hyperoperation on N elements, with no empty value."
  (and (notany #'zerop table)
       (loop for i below n always (logbitp i (entry table n i i)))
       (loop for i below n
             always (loop for j below i always (= (entry table n i j) (entry table n j i))))
       (loop for i below n
             always (loop for j below n
                          always (loop for k below n
                                       always (= (extend table n (entry table n i j) (ash 1 k))
                                                 (extend table n (ash 1 i) (entry table n j k))))))))

(defun absorption-p (s)
  "True when x is in x meet (x join y) and in x join (x meet y)."
  (let ((n (size s)))
    (every-pair-p s (lambda (i j)
                      (and (logbitp i (extend (meets s) n (ash 1 i) (join-of s i j)))
                           (logbitp i (extend (joins s) n (ash 1 i) (meet-of s i j))))))))

(defun superlattice-p (s)
  "Two idempotent, commutative and associative hyperoperations with absorption."
  (and (operation-p (joins s) (size s))
       (operation-p (meets s) (size s))
       (absorption-p s)))

(defun reflexive-p (s)
  "True when every element is below itself."
  (loop for i below (size s) always (below-p s i i)))

(defun antisymmetric-p (s)
  "True when no two elements are each below the other."
  (every-pair-p s (lambda (i j) (or (= i j) (not (below-p s i j)) (not (below-p s j i))))))

(defun transitive-p (s)
  "True when i below j and j below k give i below k."
  (every-triple-p s (lambda (i j k)
                      (or (not (below-p s i j)) (not (below-p s j k)) (below-p s i k)))))

(defun partial-order-p (s)
  "True when x in x meet y is a partial order."
  (and (reflexive-p s) (antisymmetric-p s) (transitive-p s)))

(defun one-order-p (s)
  "True when join and meet give one relation: y in x join y exactly when x is in
x meet y."
  (every-pair-p s (lambda (i j) (eq (logbitp j (join-of s i j)) (below-p s i j)))))

(defun preordered-set-p (s)
  "True when x in x meet y is a preorder."
  (and (reflexive-p s) (transitive-p s)))

(defun ordered-hyperstructure-p (s)
  "A preordered set with two hyperoperations, commutative and never empty, that
both give its preorder: x <= y, y in x join y and x in x meet y are the same. The
library has no class for this type."
  (and (notany #'zerop (joins s)) (notany #'zerop (meets s))
       (every-pair-p s (lambda (i j) (and (= (join-of s i j) (join-of s j i))
                                          (= (meet-of s i j) (meet-of s j i)))))
       (preordered-set-p s) (one-order-p s)))

(defun generalized-lattice-p (s)
  "The same on a partial order."
  (and (partial-order-p s) (ordered-hyperstructure-p s)))

(defun multilattice-p (s)
  "A partial order in which x join y is the set of all minimal upper bounds, x
meet y that of all maximal lower bounds, neither is empty, and every bound is
beyond one of these (Benado 1955; Murty and Swamy 1978 as generalised lattice)."
  (and (partial-order-p s)
       (flet ((extremal-p (table lower)
                (flet ((beyond-p (i k) (if lower (below-p s k i) (below-p s i k))))
                  (every-pair-p
                   s (lambda (i j)
                       (let* ((bounds (loop for k below (size s)
                                            when (and (beyond-p i k) (beyond-p j k)) collect k))
                              (least (loop for k in bounds
                                           unless (some (lambda (l) (and (/= k l) (beyond-p l k)))
                                                        bounds)
                                             collect k)))
                         (and least
                              (= (entry table (size s) i j)
                                 (loop for k in least sum (ash 1 k)))
                              (every (lambda (k) (some (lambda (l) (beyond-p l k)) least))
                                     bounds))))))))
         (and (extremal-p (joins s) nil) (extremal-p (meets s) t)))))

(defun ordered-superlattice-p (s)
  "The six axioms of Mittas and Konstantinidou as Jakubik (1994, Def. 1.1)
states them: those of a superlattice, and one partial order given by both
operations."
  (and (partial-order-p s) (one-order-p s) (superlattice-p s)))

(defun bounds-p (s table lower)
  "True when each entry of TABLE is the set of all least upper bounds, or with
LOWER of all greatest lower bounds, in the relation of the meet."
  (let ((n (size s)))
    (flet ((beyond-p (i k) (if lower (below-p s k i) (below-p s i k))))
      (every-pair-p
       s (lambda (i j)
           (let ((bounds (loop for k below n
                               when (and (beyond-p i k) (beyond-p j k)) collect k)))
             (= (entry table n i j)
                (loop for k in bounds
                      when (every (lambda (l) (beyond-p k l)) bounds) sum (ash 1 k)))))))))

(defun morgado-p (s)
  "A preorder, with every least upper bound for the join and every greatest
lower bound for the meet, and no empty value."
  (and (notany #'zerop (joins s)) (notany #'zerop (meets s))
       (reflexive-p s) (transitive-p s)
       (bounds-p s (joins s) nil) (bounds-p s (meets s) t)))

(defun hyperlattice-p (s)
  "A superlattice whose meet is single-valued."
  (and (every #'singleton-p (meets s)) (superlattice-p s)))

(defun strong-hyperlattice-p (s)
  "A hyperlattice in which y in x join y gives x meet y = x."
  (and (hyperlattice-p s)
       (every-pair-p s (lambda (i j) (or (not (logbitp j (join-of s i j))) (below-p s i j))))))

(defun lattice-p (s)
  "A hyperlattice whose join is single-valued."
  (and (every #'singleton-p (joins s)) (hyperlattice-p s)))

;;; Bounds, and the lattice of the meet

(defun zero-of (s)
  "The index of the least element of S, or NIL."
  (loop for i below (size s)
        when (loop for j below (size s) always (below-p s i j)) return i))

(defun unit-of (s)
  "The index of the greatest element of S, or NIL."
  (loop for i below (size s)
        when (loop for j below (size s) always (below-p s j i)) return i))

(defun bounded-p (s)
  "True when S has a zero and a unit."
  (and (zero-of s) (unit-of s) t))

(defun least-above (s i j)
  "The least upper bound of I and J in the order of the meet, or NIL."
  (let ((above (loop for k below (size s) when (and (below-p s i k) (below-p s j k)) collect k)))
    (find-if (lambda (k) (every (lambda (l) (below-p s k l)) above)) above)))

;;; Probabilities (1.1.0, 1.2.0) and quantum measures (1.3.0)

(defun probability-p (s)
  "P(0) = 0, P(1) = 1, and x < y gives P(x) < P(y)."
  (let ((p (value s)))
    (and p (bounded-p s)
         (= 0 (svref p (zero-of s)))
         (= 1 (svref p (unit-of s)))
         (every-pair-p s (lambda (i j) (or (= i j) (not (below-p s i j))
                                           (< (svref p i) (svref p j))))))))

(defun hyper-valuation-p (s reading)
  "The law of 1.2.0 in its READING: :LEAST, :EVERY or :BOUND."
  (let ((p (value s)))
    (every-pair-p
     s (lambda (i j)
         (let ((left (- (+ (svref p i) (svref p j)) (svref p (member-of (meet-of s i j)))))
               (values (mapcar (lambda (k) (svref p k)) (members (join-of s i j)))))
           (ecase reading
             (:least (= left (reduce #'min values)))
             (:every (every (lambda (v) (= left v)) values))
             (:bound (every (lambda (v) (<= left v)) values))))))))

(defun probabilistic-hyperlattice-p (s reading)
  "The postulate of 1.2.0 in its READING."
  (and (probability-p s) (hyperlattice-p s) (hyper-valuation-p s reading)))

(defun probabilistic-lattice-p (s)
  "Narens' L-probability on a lattice."
  (and (probability-p s) (lattice-p s) (hyper-valuation-p s :every)))

(defun interference-values (s i j k)
  "Sorkin's third interference term of I, J and K, with the least value of the
measure on each join, and the list of its values over every choice."
  (let* ((mu (value s)) (n (size s))
         (terms (list (cons 1 (extend (joins s) n (join-of s i j) (ash 1 k)))
                      (cons -1 (join-of s i j)) (cons -1 (join-of s i k)) (cons -1 (join-of s j k))
                      (cons 1 (ash 1 i)) (cons 1 (ash 1 j)) (cons 1 (ash 1 k))))
         (least 0)
         (choices '(0)))
    (loop for (sign . set) in terms
          for values = (mapcar (lambda (m) (svref mu m)) (members set))
          do (incf least (* sign (reduce #'min values)))
             (setf choices (remove-duplicates
                            (loop for c in choices
                                  nconc (loop for v in values collect (+ c (* sign v)))))))
    (values least choices)))

(defun quantum-measure-p (s reading)
  "The postulate of 1.3.0 in its READING: :LEAST or :EVERY."
  (let ((mu (value s)))
    (and mu (hyperlattice-p s) (bounded-p s)
         (= 0 (svref mu (zero-of s)))
         (= 1 (svref mu (unit-of s)))
         (notany #'minusp mu)
         (let ((zero (zero-of s)))
           (flet ((apart-p (i j) (= (ash 1 zero) (meet-of s i j))))
             (every-triple-p
              s (lambda (i j k)
                  (or (not (< i j k)) (member zero (list i j k))
                      (not (and (apart-p i j) (apart-p i k) (apart-p j k)))
                      (multiple-value-bind (least choices) (interference-values s i j k)
                        (ecase reading
                          (:least (zerop least))
                          (:every (every #'zerop choices))))))))))))

(defun hermitian-p (s)
  "True when S has a form whose entry J, I is the conjugate of its entry I, J,
with the value of S on its diagonal."
  (let ((d (form s)) (n (size s)))
    (and d (value s)
         (every-pair-p s (lambda (i j) (= (entry d n j i) (conjugate (entry d n i j)))))
         (loop for i below n always (= (svref (value s) i) (entry d n i i))))))

(defun decoherence-hyperlattice-p (s)
  "The decoherence functional of 1.3.0: additive on every disjoint pair."
  (and (hermitian-p s) (quantum-measure-p s :every)
       (let ((d (form s)) (n (size s)) (zero (zero-of s)))
         (and (loop for k below n always (zerop (entry d n zero k)))
              (every-pair-p
               s (lambda (i j)
                   (or (= i zero) (= j zero) (/= (meet-of s i j) (ash 1 zero))
                       (every (lambda (w)
                                (loop for k below n
                                      always (= (entry d n w k) (+ (entry d n i k) (entry d n j k)))))
                              (members (join-of s i j))))))))))

;;; Orthocomplements (1.4.0, 1.5.0)

(defun orthocomplement-p (s)
  "An involution that reverses the order of the meet and sends each element to a
complement in the lattice of the meet."
  (let ((perp (perp s)))
    (and perp (bounded-p s)
         (loop for i below (size s) always (= i (svref perp (svref perp i))))
         (every-pair-p s (lambda (i j) (or (not (below-p s i j))
                                           (below-p s (svref perp j) (svref perp i)))))
         (loop for i below (size s)
               always (and (= (meet-of s i (svref perp i)) (ash 1 (zero-of s)))
                           (eql (least-above s i (svref perp i)) (unit-of s)))))))

(defun orthomodular-law-p (s)
  "x <= y gives y = x join (x' meet y), in the lattice of the meet."
  (every-pair-p s (lambda (i j)
                    (or (not (below-p s i j))
                        (eql j (least-above s i (member-of (meet-of s (svref (perp s) i) j))))))))

(defun orthogonal-p (s i j)
  "True when I is below the orthocomplement of J."
  (below-p s i (svref (perp s) j)))

(defun ortholattice-p (s)
  "A lattice with an orthocomplement."
  (and (orthocomplement-p s) (lattice-p s)))

(defun orthomodular-lattice-p (s)
  "An ortholattice with the orthomodular law."
  (and (ortholattice-p s) (orthomodular-law-p s)))

(defun orthomodular-hyperlattice-p (s)
  "The postulate of 1.5.0, without a state."
  (and (perp s) (strong-hyperlattice-p s)
       (every-pair-p s (lambda (i j) (least-above s i j)))
       (orthocomplement-p s) (orthomodular-law-p s)
       (every-pair-p s (lambda (i j)
                         (or (not (orthogonal-p s i j))
                             (logbitp (least-above s i j) (join-of s i j)))))))

;;; States (1.4.0, 1.5.0)

(defun state-p (s)
  "s(0) = 0, s(1) = 1, s >= 0, additive on orthogonal pairs at the join of the
lattice of the meet."
  (let ((p (value s)))
    (and p
         (= 0 (svref p (zero-of s)))
         (= 1 (svref p (unit-of s)))
         (notany #'minusp p)
         (every-pair-p s (lambda (i j)
                           (or (not (orthogonal-p s i j))
                               (= (svref p (least-above s i j)) (+ (svref p i) (svref p j)))))))))

(defun positive-semidefinite-p (table n)
  "True when the Hermitian N by N matrix TABLE has no negative eigenvalue."
  (let ((a (copy-seq table)))
    (dotimes (k n t)
      (let ((pivot (realpart (entry a n k k))))
        (cond ((minusp pivot) (return nil))
              ((zerop pivot)
               (unless (loop for j from k below n always (zerop (entry a n k j)))
                 (return nil)))
              (t (loop for i from (1+ k) below n
                       for factor = (/ (entry a n i k) pivot)
                       do (loop for j from k below n
                                do (decf (svref a (+ (* i n) j)) (* factor (entry a n k j)))))))))))

(defun orthogonal-form-p (s)
  "The decoherence functional of 1.4.0: 0 and additive on orthogonal pairs, and
strongly positive."
  (and (hermitian-p s)
       (let ((d (form s)) (n (size s)))
         (and (every-pair-p
               s (lambda (i j)
                   (or (not (orthogonal-p s i j))
                       (and (zerop (entry d n i j))
                            (loop for k below n
                                  always (= (entry d n (least-above s i j) k)
                                            (+ (entry d n i k) (entry d n j k))))))))
              (positive-semidefinite-p d n)))))

(defun quantum-hyperlattice-p (s)
  "The postulate of 1.5.0."
  (and (value s) (orthomodular-hyperlattice-p s) (state-p s)))

(defun quantum-lattice-p (s)
  "The postulate of 1.4.0."
  (and (value s) (orthomodular-lattice-p s) (state-p s)))

;;; Every type

(defparameter *types*
  (list (cons 'preordered-set #'preordered-set-p)
        (cons 'poset #'partial-order-p)
        (cons 'ordered-hyperstructure #'ordered-hyperstructure-p)
        (cons 'generalized-lattice #'generalized-lattice-p)
        (cons 'multilattice #'multilattice-p)
        (cons 'strong-quantum-measure-hyperlattice/least
              (lambda (s) (and (quantum-measure-p s :least) (strong-hyperlattice-p s))))
        (cons 'strong-quantum-measure-hyperlattice/every
              (lambda (s) (and (quantum-measure-p s :every) (strong-hyperlattice-p s))))
        (cons 'strong-decoherence-hyperlattice
              (lambda (s) (and (form s) (strong-hyperlattice-p s) (decoherence-hyperlattice-p s))))
        (cons 'superlattice #'superlattice-p)
        (cons 'ordered-superlattice #'ordered-superlattice-p)
        (cons 'm-hyperlattice #'morgado-p)
        (cons 'hyperlattice #'hyperlattice-p)
        (cons 'strong-hyperlattice #'strong-hyperlattice-p)
        (cons 'lattice #'lattice-p)
        (cons 'probabilistic-hyperlattice/bound
              (lambda (s) (probabilistic-hyperlattice-p s :bound)))
        (cons 'probabilistic-hyperlattice/least
              (lambda (s) (probabilistic-hyperlattice-p s :least)))
        (cons 'probabilistic-hyperlattice/every
              (lambda (s) (probabilistic-hyperlattice-p s :every)))
        (cons 'probabilistic-lattice #'probabilistic-lattice-p)
        (cons 'quantum-measure-hyperlattice/least (lambda (s) (quantum-measure-p s :least)))
        (cons 'quantum-measure-hyperlattice/every (lambda (s) (quantum-measure-p s :every)))
        (cons 'quantum-measure-lattice
              (lambda (s) (and (value s) (lattice-p s) (quantum-measure-p s :every))))
        (cons 'decoherence-hyperlattice #'decoherence-hyperlattice-p)
        (cons 'decoherence-lattice
              (lambda (s) (and (form s) (lattice-p s) (decoherence-hyperlattice-p s))))
        (cons 'ortholattice #'ortholattice-p)
        (cons 'orthomodular-hyperlattice #'orthomodular-hyperlattice-p)
        (cons 'orthomodular-lattice #'orthomodular-lattice-p)
        (cons 'quantum-hyperlattice #'quantum-hyperlattice-p)
        (cons 'quantum-lattice #'quantum-lattice-p)
        (cons 'decoherence-quantum-hyperlattice
              (lambda (s) (and (form s) (quantum-hyperlattice-p s) (orthogonal-form-p s))))
        (cons 'decoherence-quantum-lattice
              (lambda (s) (and (form s) (quantum-lattice-p s) (orthogonal-form-p s)))))
  "Every type with the test of its axioms on a finite structure, the readings of a law
counted as types of their own.")

(defun types-of (sample)
  "The names of the types whose axioms SAMPLE satisfies."
  (loop for (name . test) in *types*
        when (funcall test sample) collect name))
