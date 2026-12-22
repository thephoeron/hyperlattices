;;;; tests/properties.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices-test)

;;; Property tests: drawn structures, compared with the reference models in
;;; suite.lisp.  Brute-force models (width, height, isomorphism) are only
;;; asked about structures of at most 8 elements.

(defun small-lattices () (lattices :max-atoms 3))

;;; Construction and operations

(deftest lattice-operations-match-spec
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A lattice built from a closure system is valid and its operations and order are the spec's")
  (with-factors ((spec (lattices)))
    (let ((l (build :lattice spec)))
      (expect (hyperlattices:valid-p l))
      (expect-equal (spec-elements spec) (hyperlattices:elements l))
      (expect-equal (length (spec-elements spec)) (hyperlattices:cardinality l))
      (dolist (x (spec-elements spec))
        (expect (hyperlattices:element-p l x))
        (dolist (y (spec-elements spec))
          (expect-equal (first (spec-join-set spec x y)) (hyperlattices:join l x y))
          (expect-equal (first (spec-meet-set spec x y)) (hyperlattices:meet l x y))
          (expect-equal (model-leq spec x y) (hyperlattices:leq l x y))
          (expect-equal (and (model-leq spec x y) (not (model-leq spec y x))) (hyperlattices:lt l x y))
          (expect-equal (model-leq spec x y) (hyperlattices:join-leq l x y)
                        :description "on a lattice the join side gives the same order"))))))

(deftest set-operations-match-model
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "JOIN-SETS and MEET-SETS are the unions of the elementwise results")
  (with-factors ((spec (hyperlattices)))
    (let* ((h (build :hyperlattice spec))
           (xs (spec-elements spec))
           (prng (make-prng (length xs))))
      (declare (ignorable prng))
      (dolist (as (list xs (list (first xs)) (last xs)))
        (dolist (bs (list xs (butlast xs) (last xs)))
          (expect (set-equal (model-ext (spec-join spec) as bs) (hyperlattices:join-sets h as bs)))
          (expect (set-equal (model-ext (spec-meet spec) as bs) (hyperlattices:meet-sets h as bs))))))))

;;; Axioms

(defparameter +all-axioms+
  (append +lattice-axioms+ '(:strong :konstantinidou-mittas)))

(deftest axioms-match-definitions
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "On random tables each axiom is reported failing exactly when its definition fails, with witnesses that fail it")
  (with-factors ((spec (tables :symmetric :sometimes)))
    (let ((s (build :superlattice spec :check nil :ordered nil))
          (to-check +all-axioms+))
      (let ((violations (hyperlattices:axiom-violations s :axioms to-check)))
        (dolist (axiom to-check)
          (let ((reported (assoc axiom violations)))
            (expect-equal (not (model-axiom-holds-p spec axiom)) (and reported t)
                          :description (format nil "verdict on ~S" axiom))
            (when reported
              (expect (model-axiom-fails-p spec axiom (cdr reported)) (format nil "witnesses of ~S" axiom))))))
      (expect-equal (null (model-failing-axioms spec +superlattice-axioms+)) (hyperlattices:valid-p s)))))

(deftest strong-is-konstantinidou-mittas
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "With commutative join and meet, STRONG-P and KONSTANTINIDOU-MITTAS-P give the same verdict")
  (with-factors ((spec (tables :symmetric t)))
    (let ((s (build :superlattice spec :check nil)))
      (expect-equal (hyperlattices:strong-p s) (hyperlattices:konstantinidou-mittas-p s))
      (expect-equal (model-axiom-holds-p spec :strong) (hyperlattices:strong-p s)))))

(defexperiment strong-and-km-by-symmetry
    (:suite properties :trials 25
     :claim "STRONG-P and KONSTANTINIDOU-MITTAS-P each match their definition, whether or not the tables commute"
     :factors ((symmetric '(t nil)) (size '(2 3 4))))
  (with-factors ((seed (integers 0 1000000)))
    (let* ((spec (table-spec (make-prng seed) size :symmetric symmetric))
           (s (build :superlattice spec :check nil)))
      (expect-equal (model-axiom-holds-p spec :strong) (hyperlattices:strong-p s))
      (expect-equal (model-axiom-holds-p spec :konstantinidou-mittas) (hyperlattices:konstantinidou-mittas-p s))
      (when symmetric
        (expect-equal (hyperlattices:strong-p s) (hyperlattices:konstantinidou-mittas-p s))))))

(deftest constructors-check-their-axioms
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "MAKE-SUPERLATTICE with ORDERED NIL signals AXIOM-VIOLATION exactly when a superlattice axiom fails, naming the first one")
  (with-factors ((spec (tables :symmetric :sometimes)))
    (let ((failing (model-failing-axioms spec +superlattice-axioms+)))
      (if failing
          (handler-case (progn (build :superlattice spec :ordered nil) (expect nil "no condition"))
            (hyperlattices:axiom-violation (condition)
              (expect-equal (first failing) (hyperlattices:axiom-violation-axiom condition))
              (expect (model-axiom-fails-p spec (hyperlattices:axiom-violation-axiom condition)
                                           (hyperlattices:axiom-violation-witnesses condition)))))
          (expect (typep (build :superlattice spec :ordered nil) 'hyperlattices:superlattice))))))

(deftest hyperlattice-constructor-checks-meet
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "MAKE-HYPERLATTICE accepts with STRONG NIL exactly the tables whose hyperlattice axioms hold, and without it those that are strong too")
  (with-factors ((spec (tables :symmetric t :single-meet t)))
    (let ((failing (model-failing-axioms spec +hyperlattice-axioms+)))
      (if failing
          (expect-signals hyperlattices:axiom-violation (build :hyperlattice spec :strong nil))
          (expect (hyperlattices:valid-p (build :hyperlattice spec :strong nil))))
      (if (or failing (not (model-axiom-holds-p spec :strong)))
          (expect-signals hyperlattices:axiom-violation (build :hyperlattice spec))
          (expect-equal 'hyperlattices:strong-hyperlattice
                        (type-of (build :hyperlattice spec)))))))

;;; The order

(deftest hyperlattice-order-is-partial
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "On drawn hyperlattices LEQ is reflexive, antisymmetric and transitive")
  (with-factors ((spec (hyperlattices)))
    (let* ((h (build :hyperlattice spec)) (xs (hyperlattices:elements h)))
      (dolist (x xs)
        (expect (hyperlattices:leq h x x))
        (dolist (y xs)
          (when (and (hyperlattices:leq h x y) (hyperlattices:leq h y x)) (expect-equal x y))
          (dolist (z xs)
            (when (and (hyperlattices:leq h x y) (hyperlattices:leq h y z)) (expect (hyperlattices:leq h x z)))))))))

(deftest bounds-and-principal-sets
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "BOTTOM, TOP, BOUNDED-P, PRINCIPAL-IDEAL and PRINCIPAL-FILTER follow the order")
  (with-factors ((base (lattices)) (choice (one-of '(:lattice :upset))))
    (let* ((spec (if (eq choice :lattice) base (upset-spec base)))
           (s (build (if (eq choice :lattice) :lattice :hyperlattice) spec)))
      (expect-equal (model-bottom spec) (hyperlattices:bottom s))
      (expect-equal (model-top spec) (hyperlattices:top s))
      (expect (hyperlattices:bounded-p s) "closure-system lattices are bounded")
      (dolist (x (spec-elements spec))
        (expect-equal (remove-if-not (lambda (y) (model-leq spec y x)) (spec-elements spec))
                      (hyperlattices:principal-ideal s x))
        (expect-equal (remove-if-not (lambda (y) (model-leq spec x y)) (spec-elements spec))
                      (hyperlattices:principal-filter s x))))))

(deftest covers-match-definition
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "COVERS lists exactly the pairs a < b with nothing strictly between")
  (with-factors ((spec (lattices)))
    (let* ((l (build :lattice spec)) (xs (spec-elements spec))
           (expected (loop for a in xs
                           append (loop for b in xs
                                        when (and (model-lt spec a b)
                                                  (notany (lambda (c) (and (model-lt spec a c) (model-lt spec c b))) xs))
                                          collect (cons a b)))))
      (expect (set-equal expected (hyperlattices:covers l))))))

(deftest width-and-height-by-brute-force
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "WIDTH and HEIGHT agree with a search over every subset, and the witnesses are an antichain and a chain")
  (with-factors ((spec (small-lattices)) (kind (one-of '(:lattice :upset :distributive))))
    (let* ((spec (ecase kind
                   (:lattice spec)
                   (:upset (upset-spec spec))
                   (:distributive (downset-spec (make-prng (length (spec-elements spec))) 3))))
           (s (build (if (eq kind :upset) :hyperlattice :lattice) spec))
           (antichain (hyperlattices:maximum-antichain s))
           (chain (hyperlattices:longest-chain s)))
      (expect-equal (model-width spec) (hyperlattices:width s))
      (expect-equal (model-height spec) (hyperlattices:height s))
      (expect (model-antichain-p spec antichain))
      (expect-equal (hyperlattices:width s) (length antichain))
      (expect (model-chain-p spec chain))
      (expect (loop for (a b) on chain while b always (model-lt spec a b)) "the chain is listed from the bottom up"))))

;;; Properties

(deftest distributivity-matches-model
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "DISTRIBUTIVE-P and S-DISTRIBUTIVE-P match their definitions, and down-set lattices are distributive")
  (with-factors ((kind (one-of '(:lattice :upset :downset))) (spec (small-lattices)))
    (let* ((spec (ecase kind
                   (:lattice spec)
                   (:upset (upset-spec spec))
                   (:downset (downset-spec (make-prng (length (spec-elements spec))) 4))))
           (s (build (if (eq kind :upset) :hyperlattice :lattice) spec)))
      (multiple-value-bind (ok witness) (hyperlattices:distributive-p s)
        (expect-equal (model-distributive-p spec) ok)
        (if ok
            (expect-equal nil witness)
            (destructuring-bind (x y z) witness
              (expect (not (set-equal (model-ext (spec-meet spec) (list x) (spec-join-set spec y z))
                                      (model-ext (spec-join spec) (spec-meet-set spec x y) (spec-meet-set spec x z))))))))
      (expect-equal (model-s-distributive-p spec) (and (hyperlattices:s-distributive-p s) t))
      (when (eq kind :downset) (expect (hyperlattices:distributive-p s)))
      (when (eq kind :lattice)
        (expect-equal (hyperlattices:distributive-p s) (hyperlattices:s-distributive-p s)
                      :description "the two notions coincide on lattices")))))

(deftest complements-match-model
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "COMPLEMENTS and COMPLEMENTED-P match their definitions")
  (with-factors ((spec (lattices)))
    (let ((l (build :lattice spec)))
      (dolist (x (spec-elements spec))
        (expect-equal (model-complements spec x) (hyperlattices:complements l x)))
      (expect-equal (every (lambda (x) (model-complements spec x)) (spec-elements spec))
                    (hyperlattices:complemented-p l)))))

(deftest subsets-match-model
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "IDEAL-P, FILTER-P, PRIME-IDEAL-P and SUBHYPERLATTICE-P match their definitions on random subsets")
  (with-factors ((seed (integers 0 1000000))
                 (kind (one-of '(:lattice :upset))))
    (let* ((prng (make-prng seed))
           (base (draw (lattices) prng))
           (spec (if (eq kind :upset) (upset-spec base) base))
           (s (build (if (eq kind :upset) :hyperlattice :lattice) spec))
           (xs (spec-elements spec))
           (candidates (list (random-subset prng xs)
                             (remove-if-not (lambda (y) (model-leq spec y (first (last xs)))) xs)
                             (remove-if-not (lambda (y) (model-leq spec (first xs) y)) xs)
                             (let ((a (nth (prng-below prng (length xs)) xs)))
                               (remove-if-not (lambda (y) (model-leq spec y a)) xs))
                             (let ((a (nth (prng-below prng (length xs)) xs)))
                               (remove-if-not (lambda (y) (model-leq spec a y)) xs)))))
      (dolist (subset candidates)
        (expect-equal (model-ideal-p spec subset) (hyperlattices:ideal-p s subset))
        (expect-equal (model-filter-p spec subset) (hyperlattices:filter-p s subset))
        (expect-equal (model-prime-ideal-p spec subset) (hyperlattices:prime-ideal-p s subset))
        (expect-equal (and subset (model-closed-p (spec-join spec) subset) (model-closed-p (spec-meet spec) subset) t)
                      (hyperlattices:subhyperlattice-p s subset))))))

(deftest congruences-match-model
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "CONGRUENCE-P matches its definition on random partitions, with a failing witness")
  (with-factors ((seed (integers 0 1000000)) (kind (one-of '(:lattice :upset :table))))
    (let* ((prng (make-prng seed))
           (spec (ecase kind
                   (:lattice (draw (lattices) prng))
                   (:upset (upset-spec (draw (lattices) prng)))
                   (:table (table-spec prng (1+ (prng-below prng 4))))))
           (s (build :superlattice spec :check nil))
           (classes (random-partition prng (spec-elements spec))))
      (multiple-value-bind (ok witness) (hyperlattices:congruence-p s classes)
        (expect-equal (model-congruence-p spec classes) ok)
        (unless ok
          (destructuring-bind (x y z) witness
            (expect (find-if (lambda (c) (and (member x c :test #'equal) (member y c :test #'equal))) classes) "the witnesses x and y share a class")
            (expect (hyperlattices:element-p s z))))))))

;;; Morphisms

(defun relabel (spec mapping)
  "SPEC with every element x renamed (funcall MAPPING x)."
  (let* ((xs (spec-elements spec))
         (back (mapcar (lambda (x) (cons (funcall mapping x) x)) xs)))
    (flet ((old (y) (cdr (assoc y back :test #'equal))))
      (make-spec :elements (mapcar mapping xs)
                 :join (lambda (a b) (mapcar mapping (spec-join-set spec (old a) (old b))))
                 :meet (lambda (a b) (mapcar mapping (spec-meet-set spec (old a) (old b))))
                 :test 'equal))))

(deftest isomorphism-under-relabelling
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A shuffled, renamed copy is isomorphic, and the isomorphism found is a strong homomorphism both ways")
  (with-factors ((seed (integers 0 1000000)) (kind (one-of '(:lattice :upset :table))))
    (let* ((prng (make-prng seed))
           (spec (ecase kind
                   (:lattice (draw (lattices) prng))
                   (:upset (upset-spec (draw (lattices) prng)))
                   (:table (table-spec prng (1+ (prng-below prng 4))))))
           (names (permutation prng (loop for i below (length (spec-elements spec)) collect (list :e i))))
           (mapping (let ((alist (mapcar #'cons (spec-elements spec) names)))
                      (lambda (x) (cdr (assoc x alist)))))
           (copy (relabel spec mapping))
           (copy (make-spec :elements (permutation prng (spec-elements copy))
                            :join (spec-join copy) :meet (spec-meet copy) :test 'equal))
           (a (build :superlattice spec :check nil))
           (b (build :superlattice copy :check nil))
           (iso (hyperlattices:isomorphism a b)))
      (expect iso)
      (expect (hyperlattices:isomorphic-p a b))
      (when iso
        (let ((f (lambda (x) (cdr (assoc x iso :test #'equal))))
              (g (lambda (y) (car (rassoc y iso :test #'equal)))))
          (expect (hyperlattices:homomorphism-p a b f))
          (expect (hyperlattices:homomorphism-p b a g)))))))

(deftest isomorphism-by-brute-force
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "ISOMORPHIC-P agrees with a search over every bijection on small structures")
  (with-factors ((seed (integers 0 1000000)))
    (let* ((prng (make-prng seed))
           (n (1+ (prng-below prng 4)))
           (a (table-spec prng n :empty-percent 0))
           (b (if (zerop (prng-below prng 2))
                  (table-spec prng n :empty-percent 0)
                  (relabel a (lambda (x) (- n 1 x))))))
      (expect-equal (model-isomorphic-p a b)
                    (hyperlattices:isomorphic-p (build :superlattice a :check nil) (build :superlattice b :check nil))))))

(deftest homomorphisms-match-model
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "HOMOMORPHISM-P in both modes matches its definition for random maps")
  (with-factors ((seed (integers 0 1000000)) (mode (one-of '(:strong :weak))))
    (let* ((prng (make-prng seed))
           (source (draw (small-lattices) prng))
           (target (if (zerop (prng-below prng 2)) (draw (small-lattices) prng) (upset-spec (draw (small-lattices) prng))))
           (targets (spec-elements target))
           (alist (mapcar (lambda (x) (cons x (nth (prng-below prng (length targets)) targets)))
                          (spec-elements source)))
           (f (lambda (x) (cdr (assoc x alist))))
           (s (build :lattice source))
           (h (build :superlattice target :check nil)))
      (multiple-value-bind (ok witness) (hyperlattices:homomorphism-p s h f :mode mode)
        (expect-equal (model-homomorphism-p source target f mode) ok)
        (if ok (expect-equal nil witness) (expect-equal 2 (length witness)))))))

;;; Constructions

(deftest lattice-from-order-round-trip
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "LATTICE-FROM-ORDER of a lattice's own order rebuilds the same operations")
  (with-factors ((spec (lattices)))
    (let* ((l (build :lattice spec))
           (again (hyperlattices:lattice-from-order (hyperlattices:elements l) (lambda (x y) (hyperlattices:leq l x y)) :test 'eql)))
      (dolist (x (hyperlattices:elements l))
        (dolist (y (hyperlattices:elements l))
          (expect-equal (hyperlattices:join l x y) (hyperlattices:join again x y))
          (expect-equal (hyperlattices:meet l x y) (hyperlattices:meet again x y)))))))

(deftest upset-hyperlattice-properties
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "UPSET-HYPERLATTICE is a valid strong KM hyperlattice whose order is the lattice's and whose joins are up-sets")
  (with-factors ((spec (lattices)))
    (let* ((l (build :lattice spec))
           (h (hyperlattices:upset-hyperlattice l)))
      (expect (hyperlattices:valid-p h))
      (expect (hyperlattices:strong-p h))
      (expect (hyperlattices:konstantinidou-mittas-p h))
      (expect-equal (= 1 (hyperlattices:cardinality l)) (and (hyperlattices:distributive-p h) t)
                    :description "with two or more elements, bottom meet (bottom join bottom) is {bottom} but (bottom meet bottom) join (bottom meet bottom) is everything")
      (dolist (x (hyperlattices:elements l))
        (dolist (y (hyperlattices:elements l))
          (expect-equal (hyperlattices:leq l x y) (hyperlattices:leq h x y))
          (expect-equal (hyperlattices:principal-filter l (hyperlattices:join l x y)) (hyperlattices:join-set h x y)))))))

(deftest m-hyperlattice-recovers-preorder
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "An m-hyperlattice's LEQ is the preorder it was built from, and it is valid exactly when every pair has least upper and greatest lower bounds")
  (with-factors ((drawn (preorders)))
    (destructuring-bind (xs pairs) drawn
      (flet ((le (a b) (and (member (cons a b) pairs :test #'equal) t)))
        (let ((m (hyperlattices:make-m-hyperlattice xs #'le :test 'eql :check nil)))
          (dolist (a xs)
            (dolist (b xs)
              (expect-equal (le a b) (hyperlattices:leq m a b))))
          (flet ((extrema (upward a b)
                   (let ((bounds (remove-if-not (lambda (k) (if upward (and (le a k) (le b k)) (and (le k a) (le k b)))) xs)))
                     (remove-if-not (lambda (k) (every (lambda (o) (if upward (le k o) (le o k))) bounds)) bounds))))
            (expect-equal (loop for a in xs always (loop for b in xs always (and (extrema t a b) (extrema nil a b))))
                          (hyperlattices:valid-p m))
            (dolist (a xs)
              (dolist (b xs)
                (expect (set-equal (extrema t a b) (hyperlattices:join-set m a b)))
                (expect (set-equal (extrema nil a b) (hyperlattices:meet-set m a b)))))))))))

(deftest direct-products-are-componentwise
    (:suite properties :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "DIRECT-PRODUCT's operations act componentwise and its class is the most specific shared one")
  (with-factors ((a (small-lattices)) (b (one-of '(:lattice :upset))) (seed (integers 0 100000)))
    (let* ((first (build :lattice a))
           (bspec (let ((l (draw (lattices :max-atoms 2) (make-prng seed)))) (if (eq b :upset) (upset-spec l) l)))
           (second (build (if (eq b :upset) :hyperlattice :lattice) bspec))
           (p (hyperlattices:direct-product first second)))
      (expect (typep p (if (eq b :upset) 'hyperlattices:hyperlattice 'hyperlattices:lattice)))
      (expect (if (eq b :upset) (not (typep p 'hyperlattices:lattice)) t))
      (expect-equal (* (hyperlattices:cardinality first) (hyperlattices:cardinality second)) (hyperlattices:cardinality p))
      (expect (hyperlattices:valid-p p))
      (dolist (x (hyperlattices:elements p))
        (dolist (y (hyperlattices:elements p))
          (expect (set-equal (loop for u in (hyperlattices:join-set first (car x) (car y))
                                   append (loop for v in (hyperlattices:join-set second (cdr x) (cdr y)) collect (cons u v)))
                             (hyperlattices:join-set p x y)))
          (expect-equal (cons (hyperlattices:meet first (car x) (car y)) (hyperlattices:meet second (cdr x) (cdr y)))
                        (hyperlattices:meet p x y)))))))
