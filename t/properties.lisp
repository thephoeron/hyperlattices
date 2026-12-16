;;;; t/properties.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices-test)

;;; Property tests: drawn structures, compared with the reference models in
;;; suite.lisp.  Brute-force models (width, height, isomorphism) are only
;;; asked about structures of at most 8 elements.

(defmacro defproperty (name claim &body body)
  `(deftest ,name (:suite properties :trials 150 :evidence (:max-failure-rate 1/50) :claim ,claim)
     ,@body))

(defun small-lattices () (lattices :max-atoms 3))

;;; Construction and operations

(defproperty lattice-operations-match-spec
    "A lattice built from a closure system is valid and its operations and order are the spec's"
  (with-factors ((spec (lattices)))
    (let ((l (build :lattice spec)))
      (expect (hl:valid-p l))
      (expect-equal (spec-elements spec) (hl:elements l))
      (expect-equal (length (spec-elements spec)) (hl:cardinality l))
      (dolist (x (spec-elements spec))
        (expect (hl:element-p l x))
        (dolist (y (spec-elements spec))
          (expect-equal (first (spec-join-set spec x y)) (hl:join l x y))
          (expect-equal (first (spec-meet-set spec x y)) (hl:meet l x y))
          (expect-equal (model-leq spec x y) (hl:leq l x y))
          (expect-equal (and (model-leq spec x y) (not (model-leq spec y x))) (hl:lt l x y))
          (expect-equal (model-leq spec x y) (hl:join-leq l x y)
                        :description "on a lattice the join side gives the same order"))))))

(defproperty set-operations-match-model
    "JOIN-SETS and MEET-SETS are the unions of the elementwise results"
  (with-factors ((spec (hyperlattices)))
    (let* ((h (build :hyperlattice spec))
           (xs (spec-elements spec))
           (prng (make-prng (length xs))))
      (declare (ignorable prng))
      (dolist (as (list xs (list (first xs)) (last xs)))
        (dolist (bs (list xs (butlast xs) (last xs)))
          (expect (set-equal (model-ext (spec-join spec) as bs) (hl:join-sets h as bs)))
          (expect (set-equal (model-ext (spec-meet spec) as bs) (hl:meet-sets h as bs))))))))

;;; Axioms

(defparameter +all-axioms+
  (append +lattice-axioms+ '(:strong :konstantinidou-mittas)))

(defproperty axioms-match-definitions
    "On random tables each axiom is reported failing exactly when its definition fails, with witnesses that fail it"
  (with-factors ((spec (tables :symmetric :sometimes)))
    (let ((s (build :superlattice spec :check nil))
          (to-check +all-axioms+))
      (let ((violations (hl:axiom-violations s :axioms to-check)))
        (dolist (axiom to-check)
          (let ((reported (assoc axiom violations)))
            (expect-equal (not (model-axiom-holds-p spec axiom)) (and reported t)
                          :description (format nil "verdict on ~S" axiom))
            (when reported
              (expect (model-axiom-fails-p spec axiom (cdr reported)) (format nil "witnesses of ~S" axiom))))))
      (expect-equal (null (model-failing-axioms spec +superlattice-axioms+)) (hl:valid-p s)))))

(defproperty strong-is-konstantinidou-mittas
    "With commutative join and meet, STRONG-P and KONSTANTINIDOU-MITTAS-P give the same verdict"
  (with-factors ((spec (tables :symmetric t)))
    (let ((s (build :superlattice spec :check nil)))
      (expect-equal (hl:strong-p s) (hl:konstantinidou-mittas-p s))
      (expect-equal (model-axiom-holds-p spec :strong) (hl:strong-p s)))))

(defexperiment strong-and-km-by-symmetry
    (:suite properties :trials 25
     :claim "STRONG-P and KONSTANTINIDOU-MITTAS-P each match their definition, whether or not the tables commute"
     :factors ((symmetric '(t nil)) (size '(2 3 4))))
  (with-factors ((seed (integers 0 1000000)))
    (let* ((spec (table-spec (make-prng seed) size :symmetric symmetric))
           (s (build :superlattice spec :check nil)))
      (expect-equal (model-axiom-holds-p spec :strong) (hl:strong-p s))
      (expect-equal (model-axiom-holds-p spec :konstantinidou-mittas) (hl:konstantinidou-mittas-p s))
      (when symmetric
        (expect-equal (hl:strong-p s) (hl:konstantinidou-mittas-p s))))))

(defproperty constructors-check-their-axioms
    "MAKE-SUPERLATTICE signals AXIOM-VIOLATION exactly when a superlattice axiom fails, naming the first one"
  (with-factors ((spec (tables :symmetric :sometimes)))
    (let ((failing (model-failing-axioms spec +superlattice-axioms+)))
      (if failing
          (handler-case (progn (build :superlattice spec) (expect nil "no condition"))
            (hl:axiom-violation (condition)
              (expect-equal (first failing) (hl:axiom-violation-axiom condition))
              (expect (model-axiom-fails-p spec (hl:axiom-violation-axiom condition)
                                           (hl:axiom-violation-witnesses condition)))))
          (expect (typep (build :superlattice spec) 'hl:superlattice))))))

(defproperty hyperlattice-constructor-checks-meet
    "MAKE-HYPERLATTICE accepts exactly the tables whose hyperlattice axioms hold"
  (with-factors ((spec (tables :symmetric t :single-meet t)))
    (let ((failing (model-failing-axioms spec +hyperlattice-axioms+)))
      (if failing
          (expect-signals hl:axiom-violation (build :hyperlattice spec))
          (expect (hl:valid-p (build :hyperlattice spec)))))))

;;; The order

(defproperty hyperlattice-order-is-partial
    "On drawn hyperlattices LEQ is reflexive, antisymmetric and transitive"
  (with-factors ((spec (hyperlattices)))
    (let* ((h (build :hyperlattice spec)) (xs (hl:elements h)))
      (dolist (x xs)
        (expect (hl:leq h x x))
        (dolist (y xs)
          (when (and (hl:leq h x y) (hl:leq h y x)) (expect-equal x y))
          (dolist (z xs)
            (when (and (hl:leq h x y) (hl:leq h y z)) (expect (hl:leq h x z)))))))))

(defproperty bounds-and-principal-sets
    "BOTTOM, TOP, BOUNDED-P, PRINCIPAL-IDEAL and PRINCIPAL-FILTER follow the order"
  (with-factors ((base (lattices)) (choice (one-of '(:lattice :upset))))
    (let* ((spec (if (eq choice :lattice) base (upset-spec base)))
           (s (build (if (eq choice :lattice) :lattice :hyperlattice) spec)))
      (expect-equal (model-bottom spec) (hl:bottom s))
      (expect-equal (model-top spec) (hl:top s))
      (expect (hl:bounded-p s) "closure-system lattices are bounded")
      (dolist (x (spec-elements spec))
        (expect-equal (remove-if-not (lambda (y) (model-leq spec y x)) (spec-elements spec))
                      (hl:principal-ideal s x))
        (expect-equal (remove-if-not (lambda (y) (model-leq spec x y)) (spec-elements spec))
                      (hl:principal-filter s x))))))

(defproperty covers-match-definition
    "COVERS lists exactly the pairs a < b with nothing strictly between"
  (with-factors ((spec (lattices)))
    (let* ((l (build :lattice spec)) (xs (spec-elements spec))
           (expected (loop for a in xs
                           append (loop for b in xs
                                        when (and (model-lt spec a b)
                                                  (notany (lambda (c) (and (model-lt spec a c) (model-lt spec c b))) xs))
                                          collect (cons a b)))))
      (expect (set-equal expected (hl:covers l))))))

(defproperty width-and-height-by-brute-force
    "WIDTH and HEIGHT agree with a search over every subset, and the witnesses are an antichain and a chain"
  (with-factors ((spec (small-lattices)) (kind (one-of '(:lattice :upset :distributive))))
    (let* ((spec (ecase kind
                   (:lattice spec)
                   (:upset (upset-spec spec))
                   (:distributive (downset-spec (make-prng (length (spec-elements spec))) 3))))
           (s (build (if (eq kind :upset) :hyperlattice :lattice) spec))
           (antichain (hl:maximum-antichain s))
           (chain (hl:longest-chain s)))
      (expect-equal (model-width spec) (hl:width s))
      (expect-equal (model-height spec) (hl:height s))
      (expect (model-antichain-p spec antichain))
      (expect-equal (hl:width s) (length antichain))
      (expect (model-chain-p spec chain))
      (expect (loop for (a b) on chain while b always (model-lt spec a b)) "the chain is listed from the bottom up"))))

;;; Properties

(defproperty distributivity-matches-model
    "DISTRIBUTIVE-P and S-DISTRIBUTIVE-P match their definitions, and down-set lattices are distributive"
  (with-factors ((kind (one-of '(:lattice :upset :downset))) (spec (small-lattices)))
    (let* ((spec (ecase kind
                   (:lattice spec)
                   (:upset (upset-spec spec))
                   (:downset (downset-spec (make-prng (length (spec-elements spec))) 4))))
           (s (build (if (eq kind :upset) :hyperlattice :lattice) spec)))
      (multiple-value-bind (ok witness) (hl:distributive-p s)
        (expect-equal (model-distributive-p spec) ok)
        (if ok
            (expect-equal nil witness)
            (destructuring-bind (x y z) witness
              (expect (not (set-equal (model-ext (spec-meet spec) (list x) (spec-join-set spec y z))
                                      (model-ext (spec-join spec) (spec-meet-set spec x y) (spec-meet-set spec x z))))))))
      (expect-equal (model-s-distributive-p spec) (and (hl:s-distributive-p s) t))
      (when (eq kind :downset) (expect (hl:distributive-p s)))
      (when (eq kind :lattice)
        (expect-equal (hl:distributive-p s) (hl:s-distributive-p s)
                      :description "the two notions coincide on lattices")))))

(defproperty complements-match-model
    "COMPLEMENTS and COMPLEMENTED-P match their definitions"
  (with-factors ((spec (lattices)))
    (let ((l (build :lattice spec)))
      (dolist (x (spec-elements spec))
        (expect-equal (model-complements spec x) (hl:complements l x)))
      (expect-equal (every (lambda (x) (model-complements spec x)) (spec-elements spec))
                    (hl:complemented-p l)))))

(defproperty subsets-match-model
    "IDEAL-P, FILTER-P, PRIME-IDEAL-P and SUBHYPERLATTICE-P match their definitions on random subsets"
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
        (expect-equal (model-ideal-p spec subset) (hl:ideal-p s subset))
        (expect-equal (model-filter-p spec subset) (hl:filter-p s subset))
        (expect-equal (model-prime-ideal-p spec subset) (hl:prime-ideal-p s subset))
        (expect-equal (and subset (model-closed-p (spec-join spec) subset) (model-closed-p (spec-meet spec) subset) t)
                      (hl:subhyperlattice-p s subset))))))

(defproperty congruences-match-model
    "CONGRUENCE-P matches its definition on random partitions, with a failing witness"
  (with-factors ((seed (integers 0 1000000)) (kind (one-of '(:lattice :upset :table))))
    (let* ((prng (make-prng seed))
           (spec (ecase kind
                   (:lattice (draw (lattices) prng))
                   (:upset (upset-spec (draw (lattices) prng)))
                   (:table (table-spec prng (1+ (prng-below prng 4))))))
           (s (build :superlattice spec :check nil))
           (classes (random-partition prng (spec-elements spec))))
      (multiple-value-bind (ok witness) (hl:congruence-p s classes)
        (expect-equal (model-congruence-p spec classes) ok)
        (unless ok
          (destructuring-bind (x y z) witness
            (expect (find-if (lambda (c) (and (member x c :test #'equal) (member y c :test #'equal))) classes) "the witnesses x and y share a class")
            (expect (hl:element-p s z))))))))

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

(defproperty isomorphism-under-relabelling
    "A shuffled, renamed copy is isomorphic, and the isomorphism found is a strong homomorphism both ways"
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
           (iso (hl:isomorphism a b)))
      (expect iso)
      (expect (hl:isomorphic-p a b))
      (when iso
        (let ((f (lambda (x) (cdr (assoc x iso :test #'equal))))
              (g (lambda (y) (car (rassoc y iso :test #'equal)))))
          (expect (hl:homomorphism-p a b f))
          (expect (hl:homomorphism-p b a g)))))))

(defproperty isomorphism-by-brute-force
    "ISOMORPHIC-P agrees with a search over every bijection on small structures"
  (with-factors ((seed (integers 0 1000000)))
    (let* ((prng (make-prng seed))
           (n (1+ (prng-below prng 4)))
           (a (table-spec prng n :empty-percent 0))
           (b (if (zerop (prng-below prng 2))
                  (table-spec prng n :empty-percent 0)
                  (relabel a (lambda (x) (- n 1 x))))))
      (expect-equal (model-isomorphic-p a b)
                    (hl:isomorphic-p (build :superlattice a :check nil) (build :superlattice b :check nil))))))

(defproperty homomorphisms-match-model
    "HOMOMORPHISM-P in both modes matches its definition for random maps"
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
      (multiple-value-bind (ok witness) (hl:homomorphism-p s h f :mode mode)
        (expect-equal (model-homomorphism-p source target f mode) ok)
        (if ok (expect-equal nil witness) (expect-equal 2 (length witness)))))))

;;; Constructions

(defproperty lattice-from-order-round-trip
    "LATTICE-FROM-ORDER of a lattice's own order rebuilds the same operations"
  (with-factors ((spec (lattices)))
    (let* ((l (build :lattice spec))
           (again (hl:lattice-from-order (hl:elements l) (lambda (x y) (hl:leq l x y)) :test 'eql)))
      (dolist (x (hl:elements l))
        (dolist (y (hl:elements l))
          (expect-equal (hl:join l x y) (hl:join again x y))
          (expect-equal (hl:meet l x y) (hl:meet again x y)))))))

(defproperty upset-hyperlattice-properties
    "UPSET-HYPERLATTICE is a valid strong KM hyperlattice whose order is the lattice's and whose joins are up-sets"
  (with-factors ((spec (lattices)))
    (let* ((l (build :lattice spec))
           (h (hl:upset-hyperlattice l)))
      (expect (hl:valid-p h))
      (expect (hl:strong-p h))
      (expect (hl:konstantinidou-mittas-p h))
      (expect-equal (= 1 (hl:cardinality l)) (and (hl:distributive-p h) t)
                    :description "with two or more elements, bottom meet (bottom join bottom) is {bottom} but (bottom meet bottom) join (bottom meet bottom) is everything")
      (dolist (x (hl:elements l))
        (dolist (y (hl:elements l))
          (expect-equal (hl:leq l x y) (hl:leq h x y))
          (expect-equal (hl:principal-filter l (hl:join l x y)) (hl:join-set h x y)))))))

(defproperty m-hyperlattice-recovers-preorder
    "An m-hyperlattice's LEQ is the preorder it was built from, and it is valid exactly when every pair has least upper and greatest lower bounds"
  (with-factors ((drawn (preorders)))
    (destructuring-bind (xs pairs) drawn
      (flet ((le (a b) (and (member (cons a b) pairs :test #'equal) t)))
        (let ((m (hl:make-m-hyperlattice xs #'le :test 'eql :check nil)))
          (dolist (a xs)
            (dolist (b xs)
              (expect-equal (le a b) (hl:leq m a b))))
          (flet ((extrema (upward a b)
                   (let ((bounds (remove-if-not (lambda (k) (if upward (and (le a k) (le b k)) (and (le k a) (le k b)))) xs)))
                     (remove-if-not (lambda (k) (every (lambda (o) (if upward (le k o) (le o k))) bounds)) bounds))))
            (expect-equal (loop for a in xs always (loop for b in xs always (and (extrema t a b) (extrema nil a b))))
                          (hl:valid-p m))
            (dolist (a xs)
              (dolist (b xs)
                (expect (set-equal (extrema t a b) (hl:join-set m a b)))
                (expect (set-equal (extrema nil a b) (hl:meet-set m a b)))))))))))

(defproperty direct-products-are-componentwise
    "DIRECT-PRODUCT's operations act componentwise and its class is the most specific shared one"
  (with-factors ((a (small-lattices)) (b (one-of '(:lattice :upset))) (seed (integers 0 100000)))
    (let* ((first (build :lattice a))
           (bspec (let ((l (draw (lattices :max-atoms 2) (make-prng seed)))) (if (eq b :upset) (upset-spec l) l)))
           (second (build (if (eq b :upset) :hyperlattice :lattice) bspec))
           (p (hl:direct-product first second)))
      (expect (typep p (if (eq b :upset) 'hl:hyperlattice 'hl:lattice)))
      (expect (if (eq b :upset) (not (typep p 'hl:lattice)) t))
      (expect-equal (* (hl:cardinality first) (hl:cardinality second)) (hl:cardinality p))
      (expect (hl:valid-p p))
      (dolist (x (hl:elements p))
        (dolist (y (hl:elements p))
          (expect (set-equal (loop for u in (hl:join-set first (car x) (car y))
                                   append (loop for v in (hl:join-set second (cdr x) (cdr y)) collect (cons u v)))
                             (hl:join-set p x y)))
          (expect-equal (cons (hl:meet first (car x) (car y)) (hl:meet second (cdr x) (cdr y)))
                        (hl:meet p x y)))))))
