;;;; tests/encodings/checks.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/encodings-test)

;;; What a call does, in a form that two structures can share

(defun described (object)
  "OBJECT, or when it is a structure its class, its elements, its order, its
operations and what is defined on them."
  (if (typep object 'encoded-set)
      (let ((elements (elements object)))
        (flet ((each-pair (function)
                 (loop for x in elements
                       nconc (loop for y in elements
                                   collect (funcall function object x y)))))
          (append (list (type-of object) elements (extra-axioms object) (readings object)
                        (each-pair #'leq))
                  (when (typep object 'hyperstructure)
                    (list (each-pair #'join-set) (each-pair #'meet-set)))
                  (when (typep object '(or ortholattice orthomodular-hyperlattice))
                    (list (mapcar (lambda (x) (orthocomplement object x)) elements)))
                  (when (typep object '(or probabilistic-hyperlattice quantum-hyperlattice))
                    (list (probabilities object)))
                  (when (typep object 'quantum-measure-hyperlattice)
                    (list (quantum-measures object)))
                  (when (typep object '(or decoherence-hyperlattice
                                        decoherence-quantum-hyperlattice))
                    (list (each-pair #'decoherence))))))
      object))

(defun outcome (function &rest arguments)
  "The values of FUNCTION on ARGUMENTS, or CONDITION and what it signals."
  (handler-case (mapcar #'described (multiple-value-list (apply function arguments)))
    (axiom-violation (condition)
      (list 'condition (axiom-violation-axiom condition) (axiom-violation-witnesses condition)))
    (error (condition)
      (list 'condition (type-of condition)))))

;;; The generic functions, by what they take besides the structure

(defparameter *of-a-structure*
  '(elements cardinality structure-axioms axiom-violations valid-p check-axioms strong-p
    konstantinidou-mittas-p covers bottom top bounded-p longest-chain height maximum-antichain
    width complemented-p distributive-p s-distributive-p upset-hyperlattice modular-p boolean-p
    uniquely-complemented-p pseudocomplemented-p heyting-p regular-elements refutation-lattice
    stone-p height-probability l-probabilistic-p probabilities probability-reading
    quantum-measures measure-reading strongly-positive-p orthomodular-p blocks
    orthocomplementations superposition-hyperlattice meet-lattice find-state)
  "Those that take nothing else.")

(defparameter *of-an-element*
  '(element-p principal-ideal principal-filter complements pseudocomplement regular-p
    probability quantum-measure orthocomplement interference)
  "Those that take one element.")

(defparameter *of-two-elements*
  '(join-set meet-set join meet leq lt join-leq heyting-implication refutation-join
    decoherence orthogonal-p commutes-p conditional-quasiprobability equal-elements-p
    interference)
  "Those that take two elements.")

(defparameter *of-three-elements* '(in-join-p interference)
  "Those that take three elements.")

(defparameter *of-a-subset* '(subhyperlattice-p ideal-p filter-p prime-ideal-p)
  "Those that take a list of elements.")

(defparameter *of-a-map*
  '(make-probabilistic-lattice probability-valuation-p make-probabilistic-hyperlattice
    hyper-valuation-p make-quantum-measure-hyperlattice quantum-measure-p
    make-quantum-lattice state-p make-quantum-hyperlattice)
  "Those that take a function of an element to a rational.")

(defparameter *of-a-functional*
  '(make-decoherence-hyperlattice decoherence-functional-p make-decoherence-quantum-lattice
    make-decoherence-quantum-hyperlattice)
  "Those that take a function of two elements to a number.")

(defparameter *asked-by-themselves*
  '(join-sets meet-sets congruence-p print-tables homomorphism-p isomorphism isomorphic-p
    direct-product mix-states make-ortholattice make-orthomodular-lattice
    make-orthomodular-hyperlattice estimate-state born-lattice representing-density-matrix)
  "Those that take something else, each asked in OTHER-CALLS.")

(defun subsets (elements)
  "Every list of members of ELEMENTS when there are 4 at most, and else those of
one or two and those that leave one out."
  (if (<= (length elements) 4)
      (loop for mask below (ash 1 (length elements))
            collect (loop for x in elements for k from 0 when (logbitp k mask) collect x))
      (append (loop for (x . rest) on elements
                    collect (list x)
                    nconc (loop for y in rest collect (list x y)))
              (loop for x in elements collect (remove x elements :test #'equal)))))

(defun rank (structure x)
  "A rational that only depends on the elements of STRUCTURE: the place of X."
  (/ (position x (elements structure) :test #'equal)
     (max 1 (1- (cardinality structure)))))

(defun printed (structure)
  "What PRINT-TABLES writes for STRUCTURE."
  (with-output-to-string (stream)
    (print-tables structure stream)))

(defun turned (structure)
  "The elements of STRUCTURE matched with themselves in the opposite order, as a
function of an element."
  (let ((elements (elements structure)))
    (lambda (x) (nth (position x elements :test #'equal) (reverse elements)))))

(defun other-calls (structure tables)
  "The calls of *ASKED-BY-THEMSELVES* on STRUCTURE, each a list of a name and a
function of no arguments. TABLES is the same structure on tables."
  (let* ((elements (elements tables))
         (half (subseq elements 0 (ceiling (length elements) 2)))
         (small (<= (length elements) 6)))
    (flet ((on (name &rest arguments)
             (list name (lambda () (apply name structure arguments)))))
      (append
       (list (on 'join-sets half elements)
             (on 'meet-sets half elements)
             (on 'congruence-p (list elements))
             (on 'congruence-p (list half (set-difference elements half :test #'equal)))
             (on 'congruence-p (mapcar #'list elements))
             (on 'homomorphism-p structure #'identity)
             (on 'homomorphism-p structure (turned tables))
             (on 'homomorphism-p structure (constantly (first elements)) :mode :weak)
             (on 'isomorphism structure)
             (on 'isomorphic-p tables)
             (on 'mix-states structure 1/3)
             (on 'make-ortholattice (turned tables))
             (on 'make-orthomodular-lattice (turned tables))
             (on 'make-orthomodular-hyperlattice (turned tables))
             (on 'estimate-state '(((1 . 3) (-1 . 1)) ((2 . 1) (-2 . 1))))
             (on 'born-lattice *axes* *density*)
             (on 'representing-density-matrix *axes*)
             (list 'print-tables (lambda () (printed structure))))
       (when small
         (list (on 'direct-product structure)
               (on 'direct-product (chain-lattice 2))
               (list 'direct-product
                     (lambda () (direct-product structure structure :weight 1/3)))))))))

(defun calls (structure tables)
  "Every call to compare on STRUCTURE, each a list of a name and a function of no
arguments. TABLES is the same structure on tables."
  (let ((elements (elements tables))
        (calls '()))
    (flet ((ask (names &rest arguments)
             (dolist (name names)
               (let ((name name))
                 (push (list name (lambda () (apply name structure arguments))) calls)))))
      (ask *of-a-structure*)
      (dolist (x elements)
        (ask *of-an-element* x)
        (dolist (y elements)
          (ask *of-two-elements* x y)
          (when (<= (length elements) 6)
            (dolist (z elements)
              (ask *of-three-elements* x y z)))))
      (ask *of-three-elements* (first elements) (first elements) (first (last elements)))
      (dolist (set (subsets elements))
        (ask *of-a-subset* set))
      (ask *of-a-map* (lambda (x) (rank tables x)))
      (ask *of-a-functional* (lambda (x y) (* (rank tables x) (rank tables y))))
      ;; A state of its own is one that the axioms take.
      (when (typep tables 'quantum-hyperlattice)
        (ask *of-a-map* (lambda (x) (probability tables x))))
      (when (typep tables 'decoherence-quantum-hyperlattice)
        (ask *of-a-functional* (lambda (x y) (decoherence tables x y)))))
    (nconc (nreverse calls) (other-calls structure tables))))

(defvar *answered* '()
  "The names of the generic functions that have given values, and no condition, for
some sample.")

(defun differences (samples)
  "What the two structures of each of SAMPLES do differently, as lists of the name
of the sample, the function, what it does on bits and what on tables."
  (loop for (name bits tables) in samples
        unless (kept-in-tables-p tables)
          collect (list name "the copy keeps more than tables")
        nconc (loop for (function on-bits) in (calls bits tables)
                    for (nil on-tables) in (calls tables tables)
                    for given = (outcome on-bits)
                    for expected = (outcome on-tables)
                    do (unless (eq 'condition (first expected))
                         (pushnew function *answered*))
                    unless (equalp expected given)
                      collect (list name function given expected))))

;;; The tests

(defsuite encodings :parent all
  :documentation "Bits, rules and stored sets against tables, over the generic functions.")

(deftest lattices-on-tables
    (:suite encodings :trials 40
     :claim "On lattices, and on what is made from them, every generic function does the same with bits as with tables")
  (with-factors ((family (families)))
    (multiple-value-bind (join meet) (closure-operations family)
      (expect-equal '() (differences (lattice-samples family join meet))))))

(deftest orders-on-tables
    (:suite encodings :trials 60
     :claim "On preordered sets, posets, m-hyperlattices and multilattices, and on those made with no check from a relation that is none, every generic function does the same with bits as with tables")
  (with-factors ((relation (relations)))
    (destructuring-bind (elements pairs) relation
      (expect-equal '()
                    (differences
                     (order-samples elements
                                    (lambda (x y)
                                      (and (member (cons x y) pairs :test #'equal) t))))))))

(deftest unlawful-operations-on-tables
    (:suite encodings :trials 60
     :claim "On structures made with no check from operations at random, every generic function does the same with bits as with tables")
  (with-factors ((spec (hyperlattices-test::tables :max-size 3 :symmetric :sometimes)))
    (let ((elements (hyperlattices-test::spec-elements spec))
          (join (hyperlattices-test::spec-join spec))
          (meet (hyperlattices-test::spec-meet spec)))
      (expect-equal
       '()
       (differences
        (list (sample "a superlattice" #'make-superlattice elements join meet
                      :keys '(:check nil :ordered nil))
              (sample "a generalized lattice" #'make-generalized-lattice elements join meet
                      :keys '(:check nil))))))))

(defun finite-types ()
  "The names of the exported classes of finite structures, but for those with no
instances of their own."
  (let ((names '()))
    (do-external-symbols (name :hyperlattices names)
      (let ((class (find-class name nil)))
        (when (and class
                   (not (eq name 'hyperstructure))
                   (not (search "PROJECTION" (symbol-name name)))
                   (subtypep class 'encoded-set))
          (push name names))))))

(defun finite-functions ()
  "The names of the generic functions with a method for a finite structure, by the
signatures that the tests of the generic interface hold."
  (labels ((finite-p (type)
             (if (consp type)
                 (some #'finite-p (rest type))
                 (or (member type '(finite-hyperstructure hyperstructure))
                     (member type (finite-types))))))
    (loop for (name nil types) in hyperlattices-test::*signatures*
          when (finite-p (first types))
            collect name)))

(deftest every-type-and-function-on-tables
    (:suite encodings
     :claim "On a sample of every finite type every generic function does the same with bits as with tables, and each gives a value for some sample")
  (let* ((*answered* '())
         (samples (append (multiple-value-bind (join meet) (closure-operations '(0 1 2 3))
                            (lattice-samples '(0 1 2 3) join meet))
                          (order-samples hyperlattices/poset-test::*crown*
                                         #'hyperlattices/poset-test::crown-leq)
                          (ortho-samples)
                          (measure-samples))))
    (expect-equal '() (differences samples))
    (expect-equal '() (set-difference (finite-types)
                                      (mapcar (lambda (sample) (type-of (second sample))) samples)))
    (expect-equal '() (set-difference (cons 'direct-product (finite-functions)) *answered*))))

(defun kept-as (structure)
  "How STRUCTURE keeps its order, its join and its meet: the names of the classes,
or BOUNDS for the least or the greatest bounds in that order."
  (let ((order (encoded-order (encoding structure))))
    (flet ((name (operation bounds)
             (if (and (typep order 'bit-order) (eq operation (funcall bounds order)))
                 'bounds
                 (type-of operation))))
      (cons (type-of order)
            (when (typep structure 'hyperstructure)
              (list (name (join-operation structure) #'order-joins)
                    (name (meet-operation structure) #'order-meets)))))))

(deftest what-each-structure-keeps
    (:suite encodings
     :claim "Orders are kept as bits, the operations of lattices, m-hyperlattices and multilattices and the upset and superposition joins as rules on them, and other operations as sets, each once")
  (let* ((b (boolean-lattice 3))
         (n5 (pentagon-lattice))
         (weak (lashkenari-davvaz-hyperlattice))
         (crown (make-multilattice hyperlattices/poset-test::*crown*
                                   #'hyperlattices/poset-test::crown-leq))
         (morgado (make-m-hyperlattice '(1 2 3 4) (lambda (x y) (<= (floor x 2) (floor y 2)))))
         (given (make-hyperlattice (elements b)
                                   (lambda (x y) (principal-filter b (logior x y)))
                                   #'logand)))
    (expect-equal '(bit-order) (kept-as (make-poset '(1 2 3) #'eql)))
    (dolist (lattice (list b n5 (direct-product n5 n5) (make-ortholattice b (lambda (x) (- 7 x)))
                           (meet-lattice (upset-hyperlattice (horizontal-lattice 2)))))
      (expect-equal '(bit-order bounds bounds) (kept-as lattice)))
    (dolist (m (list morgado (direct-product morgado morgado) (direct-product morgado n5)))
      (expect-equal '(bit-order bounds bounds) (kept-as m)))
    (dolist (m (list crown (direct-product crown crown)))
      (expect-equal '(bit-order nearest-bounds nearest-bounds) (kept-as m)))
    (expect-equal '(bit-order all-bounds bounds) (kept-as (upset-hyperlattice b)))
    (expect-equal '(bit-order superposition-operation bounds)
                  (kept-as (superposition-hyperlattice (horizontal-lattice 2))))
    (dolist (h (list weak given))
      (expect-equal '(bit-order stored-operation bounds) (kept-as h)))
    ;; 27 of the 64 pairs differ, and give 8 different sets.
    (expect-equal 8 (length (hyperlattices/hyperjoin::stored-sets (join-operation given))))))

(deftest a-functional-is-kept-as-vectors
    (:suite encodings
     :claim "A decoherence functional of rank r on n elements is kept as n vectors of r numbers and one matrix of size r, and one that is not Hermitian, made with no check, as vectors of 2r")
  (let* ((b (boolean-lattice 4))
         (amplitudes (vector 1/2 #C(0 1/2) 1/2 #C(0 -1/2))))
    (flet ((amplitude (x) (loop for k below 4 when (logbitp k x) sum (svref amplitudes k)))
           (sizes (structure)
             (let ((states (hyperlattices/finite-hyperstructure::encoded-functional
                            (encoding structure))))
               (list (array-dimensions (hyperlattices/state-vectors::state-rows states))
                     (array-dimensions (hyperlattices/state-vectors::state-weights states))))))
      (expect-equal '((16 1) (1 1))
                    (sizes (make-decoherence-hyperlattice
                            b (lambda (x y) (* (conjugate (amplitude x)) (amplitude y))))))
      (expect-equal '((16 4) (4 4))
                    (sizes (make-decoherence-hyperlattice
                            b (lambda (x y) (/ (logcount (logand x y)) 4)))))
      (let ((d (make-decoherence-hyperlattice b (lambda (x y) (* (1+ x) (+ y #C(0 2))))
                                              :check nil)))
        (expect-equal '((16 2) (2 2)) (sizes d))
        (expect (loop for x below 16
                      always (loop for y below 16
                                   always (= (* (1+ x) (+ y #C(0 2))) (decoherence d x y)))))))))
