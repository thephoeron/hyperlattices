;;;; tests/suite.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices-test)

;;; The cl-falsify suites for HYPERLATTICES.  Run them with
;;; (asdf:test-system "hyperlattices") or (cl-falsify:run 'hyperlattices-test:all).
;;;
;;; Property tests draw their structures from the generators below and
;;; compare the library with reference models written here from the
;;; published definitions, on plain lists, without the library's bitset
;;; tables.  They run 150 trials and ask for a failure rate below 1/50:
;;; (trials-needed 1/50) is 149 failure-free trials at the default 95%
;;; confidence.  A pass corroborates a claim; it never proves it.

(defsuite all :documentation "Every test of HYPERLATTICES.")
(defsuite known-answers :parent all
  :documentation "Fixed examples with answers from the literature or worked by hand.")
(defsuite properties :parent all
  :documentation "Claims tested on drawn structures against reference models.")
(defsuite hardening :parent all
  :documentation "Malformed input, conditions and their reports.")

;;; Specifications: a carrier and two operations that return lists.  The
;;; library builds its structure from a spec; the models below read the
;;; spec's functions directly.

(defstruct spec
  elements      ; list of elements
  join          ; function of two elements returning a list
  meet          ; function of two elements returning a list
  (test 'eql))

(defun single (operation) (lambda (a b) (first (funcall operation a b))))
(defun spec-join-set (spec a b) (funcall (spec-join spec) a b))
(defun spec-meet-set (spec a b) (funcall (spec-meet spec) a b))

(defun set-equal (a b &optional (test #'equal))
  (and (subsetp a b :test test) (subsetp b a :test test)))

(defun build (kind spec &rest keys)
  "Build the library structure of KIND (:LATTICE, :HYPERLATTICE or
:SUPERLATTICE) from SPEC, passing KEYS to the constructor."
  (let ((elements (spec-elements spec)) (test (spec-test spec)))
    (ecase kind
      (:lattice (apply #'hyperlattices:make-lattice elements (single (spec-join spec)) (single (spec-meet spec))
                       :test test keys))
      (:hyperlattice (apply #'hyperlattices:make-hyperlattice elements (spec-join spec) (single (spec-meet spec))
                            :test test keys))
      (:superlattice (apply #'hyperlattices:make-superlattice elements (spec-join spec) (spec-meet spec)
                            :test test keys)))))

;;; Generators

(defun random-closure-family (prng k)
  "A family of subsets of a K-set, as bit masks, that contains the full set
and is closed under intersection: a closure system.  Every finite lattice is
isomorphic to one of these ordered by inclusion."
  (let* ((full (1- (ash 1 k)))
         (family (list full)))
    (dotimes (mask full)
      (when (< (prng-below prng 100) 35) (push mask family)))
    (loop for changed = nil
          do (dolist (a family)
               (dolist (b family)
                 (let ((c (logand a b)))
                   (unless (member c family)
                     (push c family)
                     (setf changed t)))))
          while changed)
    (sort family #'<)))

(defun closure-spec (family)
  "The lattice of the closure system FAMILY ordered by inclusion: meet is
intersection and join the least member containing the union."
  (flet ((closure (mask)
           (reduce #'logand (remove-if-not (lambda (m) (zerop (logandc2 mask m))) family))))
    (make-spec :elements family
               :join (lambda (a b) (list (closure (logior a b))))
               :meet (lambda (a b) (list (logand a b))))))

(defun lattices (&key (min-atoms 1) (max-atoms 4))
  "Specs of lattices: closure systems on 1 to 4 points.  Distributive and
non-distributive lattices both occur (M3 and N5 among them)."
  (make-generator (lambda (prng)
                    (closure-spec (random-closure-family
                                   prng (+ min-atoms (prng-below prng (1+ (- max-atoms min-atoms)))))))
                  "finite lattices from closure systems"))

(defun downset-spec (prng points)
  "The lattice of down-sets of a random partial order on POINTS points, which
is distributive by Birkhoff's theorem."
  (let ((below (make-array points :initial-element 0)))
    ;; A random relation on 0..points-1 that only goes upward, then its
    ;; transitive closure: BELOW[i] is the set of points below i.
    (dotimes (i points)
      (dotimes (j i)
        (when (< (prng-below prng 100) 40)
          (setf (aref below i) (logior (aref below i) (ash 1 j) (aref below j))))))
    (let ((downsets (loop for mask below (ash 1 points)
                          when (loop for i below points
                                     always (or (not (logbitp i mask))
                                                (zerop (logandc2 (aref below i) mask))))
                            collect mask)))
      (make-spec :elements downsets
                 :join (lambda (a b) (list (logior a b)))
                 :meet (lambda (a b) (list (logand a b)))))))

(defun distributive-lattices ()
  (make-generator (lambda (prng) (downset-spec prng (1+ (prng-below prng 4))))
                  "lattices of down-sets of random posets"))

(defun upset-spec (lattice)
  "The upset hyperlattice of the lattice spec LATTICE: a join b is every
element above the lattice join, and meet is the lattice's."
  (let ((elements (spec-elements lattice)))
    (make-spec :elements elements
               :join (lambda (a b)
                       (let ((j (first (spec-join-set lattice a b))))
                         (remove-if-not (lambda (x) (model-leq lattice j x)) elements)))
               :meet (spec-meet lattice))))

(defun hyperlattices ()
  (make-generator (lambda (prng) (upset-spec (draw (lattices) prng)))
                  "upset hyperlattices of finite lattices"))

(defun random-subset (prng list &key (percent 50))
  (remove-if-not (lambda (x) (declare (ignore x)) (< (prng-below prng 100) percent)) list))

(defun table-spec (prng n &key (symmetric t) (empty-percent 5) single-meet)
  "A spec on 0..N-1 whose operations are random tables: usually not a
hyperlattice at all.  SYMMETRIC makes both tables commutative."
  (let ((elements (loop for i below n collect i))
        (join (make-array (list n n)))
        (meet (make-array (list n n))))
    (flet ((entry (multi)
             (if multi
                 (let ((s (if (< (prng-below prng 100) empty-percent)
                              '()
                              (or (random-subset prng elements :percent 40)
                                  (list (prng-below prng n))))))
                   s)
                 (list (prng-below prng n)))))
      (dotimes (i n)
        (dotimes (j n)
          (when (or (not symmetric) (<= i j))
            (setf (aref join i j) (entry t)
                  (aref meet i j) (entry (not single-meet)))
            (when symmetric
              (setf (aref join j i) (aref join i j)
                    (aref meet j i) (aref meet i j)))))))
    (make-spec :elements elements
               :join (lambda (a b) (aref join a b))
               :meet (lambda (a b) (aref meet a b)))))

(defun tables (&key (max-size 4) (symmetric t) single-meet (empty-percent 5))
  (make-generator (lambda (prng)
                    (table-spec prng (1+ (prng-below prng max-size))
                                :symmetric (if (eq symmetric :sometimes)
                                               (zerop (prng-below prng 2))
                                               symmetric)
                                :single-meet single-meet
                                :empty-percent empty-percent))
                  "random operation tables"))

(defun random-preorder (prng n)
  "A random preorder on 0..N-1, as a list of (i . j) pairs with i <= j."
  (let ((up (make-array n)))
    (dotimes (i n) (setf (aref up i) (list i)))
    (dotimes (i n)
      (dotimes (j n)
        (when (< (prng-below prng 100) 30) (pushnew j (aref up i)))))
    ;; Transitive closure.
    (loop for changed = nil
          do (dotimes (i n)
               (dolist (j (aref up i))
                 (dolist (k (aref up j))
                   (unless (member k (aref up i))
                     (push k (aref up i))
                     (setf changed t)))))
          while changed)
    (loop for i below n append (loop for j in (aref up i) collect (cons i j)))))

(defun preorders ()
  (make-generator (lambda (prng)
                    (let ((n (1+ (prng-below prng 5))))
                      (list (loop for i below n collect i) (random-preorder prng n))))
                  "random preorders on 1 to 5 points"))

(defun permutation (prng list)
  (let ((v (coerce list 'vector)))
    (loop for i from (1- (length v)) downto 1
          do (rotatef (aref v i) (aref v (prng-below prng (1+ i)))))
    (coerce v 'list)))

;;; Reference models: the published definitions, on lists.

(defun model-ext (operation as bs)
  "A * B for sets: the union of a * b over a in A and b in B."
  (remove-duplicates (loop for a in as append (loop for b in bs append (funcall operation a b)))
                     :test #'equal))

(defun model-leq (spec x y)
  "x <= y iff x is in x meet y."
  (and (member x (spec-meet-set spec x y) :test #'equal) t))

(defun model-axiom-fails-p (spec axiom witnesses)
  "True when AXIOM fails at WITNESSES in SPEC, by its definition."
  (let ((j (spec-join spec)) (m (spec-meet spec)))
    (flet ((in (x set) (member x set :test #'equal)))
      (destructuring-bind (x &optional y z) witnesses
        (ecase axiom
          (:join-nonempty (null (funcall j x y)))
          (:meet-nonempty (null (funcall m x y)))
          (:join-single-valued (/= 1 (length (funcall j x y))))
          (:meet-single-valued (/= 1 (length (funcall m x y))))
          (:join-idempotent (not (in x (funcall j x x))))
          (:meet-idempotent (not (in x (funcall m x x))))
          (:join-commutative (not (set-equal (funcall j x y) (funcall j y x))))
          (:meet-commutative (not (set-equal (funcall m x y) (funcall m y x))))
          (:join-associative (not (set-equal (model-ext j (funcall j x y) (list z))
                                             (model-ext j (list x) (funcall j y z)))))
          (:meet-associative (not (set-equal (model-ext m (funcall m x y) (list z))
                                             (model-ext m (list x) (funcall m y z)))))
          (:absorption (not (and (in x (model-ext m (list x) (funcall j x y)))
                                 (in x (model-ext j (list x) (funcall m x y))))))
          (:konstantinidou-mittas (and (in x (funcall j x y))
                                       (not (set-equal (funcall m x y) (list y)))))
          (:strong (and (in y (funcall j x y))
                        (not (set-equal (funcall m x y) (list x))))))))))

(defun model-arity (axiom)
  (case axiom
    ((:join-idempotent :meet-idempotent) 1)
    ((:join-associative :meet-associative) 3)
    (t 2)))

(defun model-tuples (elements arity)
  (if (zerop arity)
      (list '())
      (loop for x in elements
            append (mapcar (lambda (rest) (cons x rest)) (model-tuples elements (1- arity))))))

(defun model-axiom-holds-p (spec axiom)
  (loop for tuple in (model-tuples (spec-elements spec) (model-arity axiom))
        never (model-axiom-fails-p spec axiom tuple)))

(defparameter +superlattice-axioms+
  '(:join-nonempty :meet-nonempty :join-idempotent :meet-idempotent
    :join-commutative :meet-commutative :join-associative :meet-associative :absorption))
(defparameter +hyperlattice-axioms+ (append +superlattice-axioms+ '(:meet-single-valued)))
(defparameter +lattice-axioms+ (append +hyperlattice-axioms+ '(:join-single-valued)))

(defun model-failing-axioms (spec axioms)
  (remove-if (lambda (axiom) (model-axiom-holds-p spec axiom)) axioms))

(defun model-distributive-p (spec)
  (let ((xs (spec-elements spec)) (j (spec-join spec)) (m (spec-meet spec)))
    (loop for x in xs always
      (loop for y in xs always
        (loop for z in xs always
          (set-equal (model-ext m (list x) (funcall j y z))
                     (model-ext j (funcall m x y) (funcall m x z))))))))

(defun model-s-distributive-p (spec)
  (let ((xs (spec-elements spec)) (j (spec-join spec)) (m (spec-meet spec)))
    (loop for x in xs always
      (loop for y in xs always
        (loop for z in xs always
          (set-equal (model-ext j (list x) (funcall m y z))
                     (model-ext m (funcall j x y) (funcall j x z))))))))

(defun model-lt (spec x y) (and (model-leq spec x y) (not (model-leq spec y x))))

(defun model-chain-p (spec set)
  (loop for (x . rest) on set always (loop for y in rest always (or (model-leq spec x y) (model-leq spec y x)))))

(defun model-antichain-p (spec set)
  (loop for (x . rest) on set always (loop for y in rest never (or (model-leq spec x y) (model-leq spec y x)))))

(defun model-subsets (list)
  (if (null list)
      (list '())
      (let ((rest (model-subsets (rest list))))
        (append rest (mapcar (lambda (s) (cons (first list) s)) rest)))))

(defun model-width (spec)
  (loop for s in (model-subsets (spec-elements spec))
        when (model-antichain-p spec s) maximize (length s)))

(defun model-height (spec)
  (1- (loop for s in (model-subsets (spec-elements spec))
            when (model-chain-p spec s) maximize (length s))))

(defun model-bottom (spec)
  (find-if (lambda (x) (every (lambda (y) (model-leq spec x y)) (spec-elements spec)))
           (spec-elements spec)))

(defun model-top (spec)
  (find-if (lambda (x) (every (lambda (y) (model-leq spec y x)) (spec-elements spec)))
           (spec-elements spec)))

(defun model-closed-p (operation set)
  (loop for x in set always (loop for y in set always (subsetp (funcall operation x y) set :test #'equal))))

(defun model-ideal-p (spec set)
  (and set
       (model-closed-p (spec-join spec) set)
       (loop for a in set always
         (loop for x in (spec-elements spec)
               never (and (model-leq spec x a) (not (member x set :test #'equal)))))))

(defun model-filter-p (spec set)
  (and set
       (model-closed-p (spec-meet spec) set)
       (loop for a in set always
         (loop for x in (spec-elements spec)
               never (and (model-leq spec a x) (not (member x set :test #'equal)))))))

(defun model-prime-ideal-p (spec set)
  (and (model-ideal-p spec set)
       (not (subsetp (spec-elements spec) set :test #'equal))
       (loop for x in (spec-elements spec) always
         (loop for y in (spec-elements spec)
               never (and (intersection (spec-meet-set spec x y) set :test #'equal)
                          (not (member x set :test #'equal))
                          (not (member y set :test #'equal)))))))

(defun model-complements (spec x)
  (let ((zero (model-bottom spec)) (unit (model-top spec)))
    (remove-if-not (lambda (y) (and (member unit (spec-join-set spec x y) :test #'equal)
                                    (member zero (spec-meet-set spec x y) :test #'equal)))
                   (spec-elements spec))))

(defun model-homomorphism-p (source target f mode)
  (flet ((image (set) (remove-duplicates (mapcar f set) :test #'equal)))
    (loop for x in (spec-elements source) always
      (loop for y in (spec-elements source) always
        (loop for (op-s op-t) in (list (list (spec-join source) (spec-join target))
                                       (list (spec-meet source) (spec-meet target)))
              for lhs = (image (funcall op-s x y))
              for rhs = (funcall op-t (funcall f x) (funcall f y))
              always (if (eq mode :strong)
                         (set-equal lhs rhs)
                         (subsetp lhs rhs :test #'equal)))))))

(defun model-isomorphic-p (a b)
  "Brute force over every bijection; only for small carriers."
  (let ((xs (spec-elements a)) (ys (spec-elements b)))
    (labels ((perms (list)
               (if (null list) (list '())
                   (loop for x in list
                         append (mapcar (lambda (p) (cons x p)) (perms (remove x list :test #'equal)))))))
      (and (= (length xs) (length ys))
           (loop for p in (perms ys)
                 thereis (let ((alist (mapcar #'cons xs p)))
                           (model-homomorphism-p a b (lambda (x) (cdr (assoc x alist :test #'equal)))
                                                 :strong)))))))

(defun model-congruence-p (spec classes)
  (flet ((class-index (x) (position-if (lambda (c) (member x c :test #'equal)) classes)))
    (flet ((class-set (set) (remove-duplicates (mapcar #'class-index set))))
      (loop for c in classes always
        (loop for x in c always
          (loop for y in c always
            (loop for z in (spec-elements spec)
                  always (and (set-equal (class-set (spec-join-set spec x z))
                                         (class-set (spec-join-set spec y z)))
                              (set-equal (class-set (spec-meet-set spec x z))
                                         (class-set (spec-meet-set spec y z)))))))))))

(defun random-partition (prng list)
  (let ((classes '()))
    (dolist (x list)
      (let ((k (prng-below prng (1+ (length classes)))))
        (if (= k (length classes))
            (push (list x) classes)
            (push x (nth k classes)))))
    classes))

(defun library-spec (structure)
  "A spec that reads STRUCTURE through the public API, for comparing two
library structures with the models."
  (make-spec :elements (hyperlattices:elements structure)
             :join (lambda (a b) (hyperlattices:join-set structure a b))
             :meet (lambda (a b) (hyperlattices:meet-set structure a b))
             :test 'equal))
