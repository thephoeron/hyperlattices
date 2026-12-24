;;;; tests/tools/deliberate-breaks.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

;;;; Shows that the tests can fail: redefine part of the library wrongly, run
;;;; the tests aimed at it, then reload the real source.  From the repository
;;;; root:
;;;;   sbcl --non-interactive --no-userinit --load tests/tools/deliberate-breaks.lisp
;;;; To run it in parts at the same time, set BREAKS_PART to 1/4, 2/4 and so on.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(push (uiop:getcwd) asdf:*central-registry*)
(ql:quickload "hyperlattices/test" :silent t)

(defpackage #:hyperlattices/deliberate-breaks
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/internals
        #:hyperlattices/conditions #:hyperlattices/hyperstructure
        #:hyperlattices/bit-vectors #:hyperlattices/hyperjoin #:hyperlattices/state-vectors
        #:hyperlattices/finite-hyperstructure #:hyperlattices/preordered-set #:hyperlattices/poset
        #:hyperlattices/generalized-lattice #:hyperlattices/superlattice
        #:hyperlattices/hyperlattice #:hyperlattices/strong-hyperlattice
        #:hyperlattices/lattice #:hyperlattices/m-hyperlattice
        #:hyperlattices/probabilistic-lattice #:hyperlattices/probabilistic-hyperlattice))
(in-package #:hyperlattices/deliberate-breaks)

(defun generic-functions ()
  "Every generic function of the interface, with REQUIRED-AXIOMS and those that an
encoding answers."
  (append '(required-axioms operation-set operation-index operation-member-p related-p
            encoded-leq encoded-in-join-p encoded-join-set encoded-meet-set encoded-join
            encoded-meet %with-joins lattice-join-operation %canonical-image %canonical-image-in-turn)
        (loop for s being the external-symbols of :hyperlattices/generic-interface
              when (typep (and (fboundp s) (fdefinition s)) 'generic-function) collect s)))

(defparameter *methods*
  (loop for name in (generic-functions)
        collect (cons name (copy-list (sb-mop:generic-function-methods (fdefinition name)))))
  "The methods each generic function has before any break.")

(defun restore ()
  "Take off any method a break added, then reload every source file of the
system, which puts back each method and function a break redefined."
  (loop for (name . methods) in *methods*
        do (let ((function (fdefinition name)))
             (dolist (method (sb-mop:generic-function-methods function))
               (unless (member method methods) (remove-method function method)))))
  (handler-bind ((warning #'muffle-warning))
    (labels ((walk (component)
               (if (typep component 'asdf:parent-component)
                   (mapc #'walk (asdf:component-children component))
                   (load (asdf:component-pathname component)))))
      (walk (asdf:find-system "hyperlattices")))))

(defparameter *breaks*
  '(("absorption checks only x in x meet (x join y)"
     (setf (gethash :absorption *axioms*)
           (cons "broken"
                 (lambda (s)
                   (let ((n (cardinality s)) (joins (join-operation s)) (meets (meet-operation s)))
                     (block check
                       (dotimes (i n nil)
                         (dotimes (j n)
                           (unless (logbitp i (%extend meets (bit-singleton i) (operation-set joins i j)))
                             (return-from check (list i j))))))))))
     (axioms-match-definitions constructors-check-their-axioms))
    ("strong reads x in x join y, as KM does"
     (setf (gethash :strong *axioms*)
           (cons "broken"
                 (lambda (s)
                   (let ((n (cardinality s)) (joins (join-operation s)) (meets (meet-operation s)))
                     (block check
                       (dotimes (i n nil)
                         (dotimes (j n)
                           (when (and (logbitp i (operation-set joins i j))
                                      (/= (operation-set meets i j) (bit-singleton j)))
                             (return-from check (list i j))))))))))
     (strong-is-konstantinidou-mittas strong-and-km-by-symmetry axioms-match-definitions))
    ("associativity never looks at z"
     (defun hyperlattices/finite-hyperstructure::%associativity-witness (structure operation)
       (%pair-witness structure
                      (lambda (i j)
                        (= (%extend operation (operation-set operation i j) (bit-singleton j))
                           (%extend operation (bit-singleton i) (operation-set operation j j))))))
     (axioms-match-definitions))
    ("commutativity compares a row with itself"
     (setf (gethash :join-commutative *axioms*) (cons "broken" (constantly nil)))
     (axioms-match-definitions constructors-check-their-axioms))
    ("LEQ reads the order backwards"
     (defmethod leq ((structure encoded-set) a b)
       (%leq structure (element-index structure b) (element-index structure a)))
     (lattice-operations-match-spec hyperlattice-order-is-partial order))
    ("set extension intersects where it should unite"
     (defun %extend (operation a b)
       (let ((result -1))
         (dolist (i (bitset-indices a) (if (= result -1) 0 result))
           (dolist (j (bitset-indices b)) (setf result (logand result (operation-set operation i j)))))))
     (set-operations-match-model distributivity-matches-model))
    ("distributivity compares a side with itself"
     (defmethod distributive-p ((structure hyperstructure)) (declare (ignore structure)) (values t nil))
     (distributivity-matches-model distributivity))
    ("complements ignore the zero"
     (defmethod complements ((structure hyperstructure) x)
       (let ((n (cardinality structure)) (i (element-index structure x))
             (u (element-index structure (top structure))))
         (loop for j below n when (operation-member-p (join-operation structure) u i j)
               collect (index-element structure j))))
     (complements-match-model complements))
    ("prime ideals need not be proper"
     (defmethod prime-ideal-p ((structure hyperstructure) subset)
       (let ((set (elements-bitset structure subset)) (n (cardinality structure)))
         (and (ideal-p structure subset)
              (dotimes (i n t)
                (dotimes (j n)
                  (when (and (plusp (logand set (operation-set (meet-operation structure) i j)))
                             (not (logbitp i set)) (not (logbitp j set)))
                    (return-from prime-ideal-p nil)))))))
     (subsets-match-model ideals-and-filters))
    ("ideals need not be down-closed"
     (defun hyperlattices/finite-hyperstructure::%down-closed-p (structure set) (declare (ignore structure set)) t)
     (subsets-match-model ideals-and-filters))
    ("congruences checked on join only"
     (defmethod congruence-p ((structure hyperstructure) classes)
       (let* ((n (cardinality structure)) (ids (make-array n)))
         (loop for class in classes for c from 0
               do (dolist (x class) (setf (svref ids (element-index structure x)) c)))
         (flet ((cls (set) (let ((r 0)) (dolist (k (bitset-indices set) r) (setf r (logior r (ash 1 (svref ids k))))))))
           (dotimes (i n (values t nil))
             (dotimes (j n)
               (when (= (svref ids i) (svref ids j))
                 (dotimes (k n)
                   (unless (= (cls (operation-set (join-operation structure) i k))
                              (cls (operation-set (join-operation structure) j k)))
                     (return-from congruence-p
                       (values nil (list (index-element structure i) (index-element structure j)
                                         (index-element structure k))))))))))))
     (congruences-match-model congruences))
    ("weak homomorphisms checked as strong"
     (defmethod homomorphism-p :around ((source hyperstructure) (target hyperstructure) function
                                &key (mode :strong))
       (declare (ignore mode))
       (call-next-method source target function :mode :strong))
     (homomorphisms-match-model))
    ("isomorphism search compares only the join table"
     (defmethod isomorphism :around ((source hyperstructure) (target hyperstructure))
       (flet ((joins-twice (structure)
                (flet ((joins (a b) (join-set structure a b)))
                  (make-superlattice (elements structure) #'joins #'joins
                                     :test (carrier-test structure) :ordered nil :check nil))))
         (call-next-method (joins-twice source) (joins-twice target))))
     (isomorphism-by-brute-force morphisms))
    ("maximum antichain takes the vertex cover's side"
     (defmethod maximum-antichain :around ((structure encoded-set))
       (let ((good (call-next-method)))
         (or (remove-if (lambda (x) (member x good :test #'equal)) (elements structure)) good)))
     (width-and-height-by-brute-force order))
    ("height counts elements, not steps"
     (defmethod height ((structure encoded-set)) (length (longest-chain structure)))
     (width-and-height-by-brute-force order))
    ("duplicates keep their last occurrence"
     (let ((real #'%carrier))
       (setf (fdefinition '%carrier)
             (lambda (elements test)
               (funcall real (reverse (remove-duplicates (reverse (coerce elements 'list)) :test test :from-end t))
                        test))))
     (construction))
    ("a stranger is taken as the first element"
     (defun element-index (structure object)
       (multiple-value-bind (index found) (gethash object (hyperlattices/finite-hyperstructure::encoded-index (encoding structure)))
         (if found index 0)))
     (strangers-are-not-elements operations))
    ("a hyperoperation may return a dotted list"
     (defun proper-list-p (object)
       ;; Dotted lists pass; circular ones still fail, so that nothing loops.
       (and (listp object)
            (loop for tail = object then (cdr tail) for k below 1000
                  while (consp tail) finally (return (< k 1000)))))
     (operations-that-return-strangers malformed-arguments))
    ("upset hyperlattice joins go down"
     (defun %upset-joins (lattice)
       (let ((n (cardinality lattice)))
         (%store n (lambda (i j)
                     (loop for z below n
                           when (%leq lattice z (%join lattice i j)) sum (bit-singleton z))))))
     (upset-hyperlattice-properties upset-hyperlattice))
    ("Morgado joins are every upper bound"
     (defun hyperlattices/m-hyperlattice::%least-bounds-in (rows i j)
       (logand (svref rows i) (svref rows j)))
     (m-hyperlattice-recovers-preorder morgado))
    ("products meet with the join"
     (defmethod direct-product :around ((first hyperstructure) (second hyperstructure) &key (check t))
       (let ((p (call-next-method first second :check nil)))
         (make-instance (class-of p)
                        :encoding (%changed-encoding (encoding p) :meets (join-operation p))
                        :check check)))
     (direct-products-are-componentwise products))
    ("unknown extra axioms are accepted"
     (defun axiom-description (axiom) (car (gethash axiom *axioms* (list "unknown"))))
     (malformed-arguments axioms-api))
    ;; The generic interface.
    ("a lattice property accepts any object"
     (defmethod modular-p ((lattice t)) (values t nil))
     (wrong-types-signal-type-error))
    ("a lattice property applies to every hyperstructure"
     (defmethod modular-p ((lattice hyperstructure)) (values t nil))
     (wrong-types-signal-type-error))
    ("hyperlattices multiply as superlattices"
     (defmethod direct-product ((first hyperlattice) (second hyperlattice) &key (check t))
       (%direct-product 'superlattice first second check))
     (most-specific-methods))
    ("REQUIRED-AXIOMS keeps only the most specific class's axioms"
     (defmethod required-axioms :around ((structure encoded-set))
       (last (call-next-method)))
     (most-specific-methods))
    ;; Probabilistic lattices and the lattice properties.
    ("strict monotonicity allows equal probabilities"
     (setf (gethash :probability-strictly-monotone *axioms*)
           (cons "broken"
                 (lambda (s)
                   (let ((p (values-vector s)) (n (cardinality s)))
                     (block check
                       (dotimes (i n nil)
                         (dotimes (j n)
                           (when (and (%lt s i j) (> (svref p i) (svref p j)))
                             (return-from check (list i j))))))))))
     (constructing-probabilities check-1-boolean-weights))
    ("the valuation law is never checked"
     (setf (gethash :probability-valuation *axioms*) (cons "broken" (constantly nil)))
     (constructing-probabilities))
    ("P(1) = 1 is never checked"
     (setf (gethash :probability-normalized *axioms*)
           (cons "broken"
                 (lambda (s)
                   (unless (zerop (svref (values-vector s) (%zero s)))
                     (list (%zero s))))))
     (constructing-probabilities refusals))
    ("monotonicity is never checked"
     (setf (gethash :probability-monotone *axioms*) (cons "broken" (constantly nil)))
     (constructing-probabilities))
    ("modularity looks only at comparable y"
     (defmethod modular-p ((lattice lattice))
       (let ((n (cardinality lattice)))
         (dotimes (x n (values t nil))
           (dotimes (z n)
             (dotimes (y n)
               (when (and (%leq lattice x z) (%leq lattice x y)
                          (/= (%join lattice x (%meet lattice y z))
                              (%meet lattice (%join lattice x y) z)))
                 (return-from modular-p (values nil (%index-elements lattice x y z)))))))))
     (modularity check-2-modular-iff-l-probabilistic))
    ("height counts the elements below, not the longest chain"
     (defun hyperlattices/probabilistic-lattice::%ranks (lattice)
       (let* ((n (cardinality lattice)) (rank (make-array n)))
         (dotimes (i n rank)
           (setf (svref rank i) (loop for j below n count (%lt lattice j i))))))
     (height-probabilities check-2-modular-iff-l-probabilistic))
    ("a one-element lattice counts as L-probabilistic"
     (defmethod l-probabilistic-p ((lattice lattice))
       (multiple-value-bind (modular witnesses) (modular-p lattice)
         (if modular (values t nil) (values nil witnesses))))
     (height-probabilities check-2-modular-iff-l-probabilistic))
    ("the pseudocomplement is the first candidate, not the greatest"
     (defun %greatest (lattice predicate)
       (dotimes (i (cardinality lattice) nil)
         (when (funcall predicate i) (return i))))
     (pseudocomplements check-5-pseudocomplements heyting))
    ("every lattice is Heyting"
     (defmethod heyting-p ((lattice lattice)) (values t nil))
     (heyting check-3-heyting))
    ("one complement is enough for unique complementation"
     (defmethod uniquely-complemented-p ((lattice lattice))
       (values (and (complemented-p lattice) t) nil))
     (complements-and-boolean check-4-unique-complements))
    ("Boolean means distributive"
     (defmethod boolean-p ((lattice lattice)) (and (distributive-p lattice) t))
     (complements-and-boolean check-4-unique-complements))
    ("every lattice is Stone"
     (defmethod stone-p ((lattice lattice)) (values t nil))
     (stone-and-refutation check-6-stone))
    ("the refutation lattice joins with the lattice's join"
     (defmethod refutation-lattice ((lattice lattice) &key (check t))
       (let ((regular (regular-elements lattice)))
         (make-lattice regular
                       (lambda (a b)
                         (let ((j (join lattice a b)))
                           (if (member j regular) j (top lattice))))
                       (lambda (a b) (meet lattice a b))
                       :test (carrier-test lattice) :check check)))
     (stone-and-refutation check-5-pseudocomplements))
    ("probabilities need not be rationals"
     (defun hyperlattices/probabilistic-lattice::%probability-vector (lattice probability)
       (map 'simple-vector
            (lambda (x)
              (if (listp probability)
                  (cdr (assoc x probability :test (carrier-test lattice)))
                  (funcall probability x)))
            (elements-vector lattice)))
     (bad-probabilities))
    ;; Probabilistic hyperlattices.
    ("reading (A) takes the greatest value on x join y"
     (setf (gethash :hyper-valuation *axioms*)
           (cons "broken" (let ((real (cdr (gethash :hyper-valuation *axioms*))))
                            (lambda (s)
                              (if (eq (probability-reading s) :least)
                                  (let ((p (values-vector s)) (n (cardinality s)) (joins (join-operation s)))
                                    (block check (dotimes (i n nil)
                                      (dotimes (j n)
                                        (unless (= (+ (svref p i) (svref p j))
                                                   (+ (svref p (%meet s i j))
                                                      (loop for z below n when (logbitp z (operation-set joins i j))
                                                            maximize (svref p z))))
                                          (return-from check (list i j)))))))
                                  (funcall real s))))))
     (readings-on-an-upset-chain check-2-upset-hyperlattices))
    ("reading (B) looks only at the least value"
     (setf (gethash :hyper-valuation *axioms*)
           (cons "broken" (let ((real (cdr (gethash :hyper-valuation *axioms*))))
                            (lambda (s)
                              (if (eq (probability-reading s) :every)
                                  (progn (reinitialize-instance s :reading :least)
                                         (prog1 (funcall real s)
                                           (reinitialize-instance s :reading :every)))
                                  (funcall real s))))))
     (readings-on-an-upset-chain hyper-valuations check-3-readings-compared))
    ("reading (C) runs the inequality the wrong way"
     (setf (gethash :hyper-valuation *axioms*)
           (cons "broken" (let ((real (cdr (gethash :hyper-valuation *axioms*))))
                            (lambda (s)
                              (if (eq (probability-reading s) :bound)
                                  (let ((p (values-vector s)) (n (cardinality s)) (joins (join-operation s)))
                                    (block check (dotimes (i n nil)
                                      (dotimes (j n)
                                        (unless (loop for z below n
                                                      never (and (logbitp z (operation-set joins i j))
                                                                 (< (+ (svref p i) (svref p j))
                                                                    (+ (svref p (%meet s i j)) (svref p z)))))
                                          (return-from check (list i j)))))))
                                  (funcall real s))))))
     (bound-reading-on-a-lattice check-1-lattices-under-each-reading check-3-readings-compared))
    ("the hyper-valuation law is never checked"
     (setf (gethash :hyper-valuation *axioms*) (cons "broken" (constantly nil)))
     (readings-on-an-upset-chain hyper-valuations))
    ("hyperlattices without a unit are accepted"
     (defun hyperlattices/probabilistic-hyperlattice::%check-bounded (hyperlattice)
       (declare (ignore hyperlattice))
       nil)
     (refusals-of-probabilistic-hyperlattices))
    ("any reading is accepted"
     (defun hyperlattices/probabilistic-hyperlattice::%check-reading (reading)
       (declare (ignore reading))
       nil)
     (refusals-of-probabilistic-hyperlattices))
    ("a lattice makes a probabilistic hyperlattice, not a probabilistic lattice"
     (defmethod make-probabilistic-hyperlattice ((lattice lattice) probability &key (reading :least) (check t))
       (hyperlattices/probabilistic-hyperlattice::%probabilistic-hyperlattice
        lattice (%probability-vector lattice probability) reading :check check))
     (lattices-make-probabilistic-lattices check-1-lattices-under-each-reading))
    ("HYPER-VALUATION-P asks strict monotonicity"
     (defmethod hyper-valuation-p :around ((hyperlattice hyperlattice) probability &key (reading :least))
       (handler-case (progn (make-probabilistic-hyperlattice hyperlattice probability :reading reading)
                            (values t nil))
         (axiom-violation (c) (values nil (cons (axiom-violation-axiom c) (axiom-violation-witnesses c))))))
     (hyper-valuations))
    ("the default reading is (C)"
     (defmethod make-probabilistic-hyperlattice :around ((hyperlattice hyperlattice) probability
                                                         &key (reading :bound) (check t))
       (call-next-method hyperlattice probability :reading reading :check check))
     (readings-on-an-upset-chain))
    ;; Quantum measures (roadmap 1.3.0)
    ("the third sum rule never fails"
     (setf (gethash :third-sum-rule *axioms*) (cons "broken" (constantly nil)))
     (m3-breaks-the-third-sum-rule check-2-where-the-second-sum-rule-misses-the-third))
    ("interference gives the singletons the wrong sign"
     (defun hyperlattices/quantum-measure::%interference (structure indices)
       (let ((n (length indices)) (total 0))
         (loop for mask from 1 below (ash 1 n)
               for subset = (loop for i in indices for k from 0 when (logbitp k mask) collect i)
               for sign = (if (= 1 (length subset)) 1 (if (evenp (- n (length subset))) 1 -1))
               do (incf total (* sign (reduce #'min (hyperlattices/quantum-measure::%measures-on
                                                     structure
                                                     (hyperlattices/quantum-measure::%join-bitset
                                                      structure subset))))))
         (values total (list total))))
     (m3-breaks-the-third-sum-rule a-part-can-measure-more-than-the-whole))
    ("reading (B) reads only the least value"
     (defmethod measure-reading ((structure hyperlattices/quantum-measure:quantum-measure-hyperlattice))
       :least)
     (readings-on-an-upset-hyperlattice))
    ("Hermitian symmetry is never checked"
     (setf (gethash :decoherence-hermitian *axioms*) (cons "broken" (constantly nil)))
     (refusals-of-decoherence-functionals))
    ("additivity forgets D(0, z) = 0"
     (setf (gethash :decoherence-additive *axioms*)
           (cons "broken"
                 (lambda (s)
                   (let ((w (hyperlattices/quantum-measure::%decoherence-additive-witness s)))
                     (and w (/= 2 (length w)) w)))))
     (refusals-of-decoherence-functionals))
    ("a measure may be negative"
     (setf (gethash :measure-non-negative *axioms*) (cons "broken" (constantly nil)))
     (refusals-of-decoherence-functionals))
    ("strong positivity looks only at negative pivots"
     (defun hyperlattices/quantum-measure::%positive-semidefinite-witness (a)
       (let ((n (array-dimension a 0)) (pivots '()))
         (dotimes (k n nil)
           (let ((pivot (realpart (aref a k k))))
             (cond ((minusp pivot) (return (sort (cons k pivots) #'<)))
                   ((zerop pivot))
                   (t (loop for i from (1+ k) below n
                            for factor = (/ (aref a i k) pivot)
                            do (loop for j from k below n
                                     do (decf (aref a i j) (* factor (aref a k j)))))
                      (push k pivots)))))))
     (weakly-but-not-strongly-positive))
    ("strong positivity never fails"
     (defmethod strongly-positive-p ((structure hyperlattices/quantum-measure:decoherence-hyperlattice))
       (values t nil))
     (weakly-but-not-strongly-positive check-3-two-time-histories-of-a-qubit))
    ("a quantum measure on a lattice is not a lattice"
     (defun hyperlattices/quantum-measure::%measure-class (hyperlattice)
       (declare (ignore hyperlattice))
       'hyperlattices/quantum-measure:quantum-measure-hyperlattice)
     (a-part-can-measure-more-than-the-whole check-1-probabilistic-lattices-on-distributive-lattices))
    ("decoherence takes its arguments in the wrong order"
     (defmethod decoherence ((structure hyperlattices/quantum-measure:decoherence-hyperlattice) x y)
       (%decoherence structure (element-index structure y) (element-index structure x)))
     (weakly-but-not-strongly-positive check-4-phases-that-probabilities-miss))
    ;; Ortholattices and quantum lattices (roadmap 1.4.0)
    ("the orthocomplement need not be an involution"
     (setf (gethash :orthocomplement-involution *axioms*) (cons "broken" (constantly nil)))
     (axioms-of-an-orthocomplement check-5-de-morgan-maps-that-are-no-involutions))
    ("the orthocomplement need not reverse the order"
     (setf (gethash :orthocomplement-order-reversing *axioms*) (cons "broken" (constantly nil)))
     (axioms-of-an-orthocomplement))
    ("the orthocomplement need not be a complement"
     (setf (gethash :orthocomplement-complement *axioms*) (cons "broken" (constantly nil)))
     (axioms-of-an-orthocomplement))
    ("the orthomodular law is checked with meet and join exchanged"
     (defun hyperlattices/ortholattice::%orthomodular-witness (s)
       (%pair-witness s (lambda (i j)
                          (or (not (%leq s i j))
                              (= j (%join s i (%join s (%perp s i) j)))))))
     (mo2 the-hexagon check-4-narens-conditions-agree))
    ("orthogonal means a meet of 0"
     (defmethod orthogonal-p ((structure hyperlattices/ortholattice:ortholattice) x y)
       (equal (bottom structure) (meet structure x y)))
     (mo2 check-4-narens-conditions-agree))
    ("commutation is made symmetric"
     (defun hyperlattices/ortholattice::%commutes (s i j)
       (flet ((one-way (i j) (= i (%join s (%meet s i j) (%meet s i (%perp s j))))))
         (or (one-way i j) (one-way j i))))
     (the-hexagon check-4-narens-conditions-agree))
    ("blocks that are not maximal are listed too"
     (defun %maximal-orthogonal-sets (structure)
       (let ((atoms (%atoms structure)))
         (append (pairs-of-atoms structure atoms)
                 (mapcar #'list atoms))))
     (two-blocks-that-share-an-atom blocks-are-the-maximal-boolean-subalgebras))
    ("the search for orthocomplements ignores the order"
     (defmethod orthocomplementations ((lattice lattice))
       (list (loop for x in (elements lattice)
                   collect (cons x (first (complements lattice x))))))
     (mo2 the-hexagon check-5-de-morgan-maps-that-are-no-involutions))
    ("pasted blocks are not checked for shared atoms"
     (defun hyperlattices/ortholattice::%check-blocks (blocks) (declare (ignore blocks)) nil)
     (refusals-of-pastings))
    ("a product of ortholattices keeps the first factor's orthocomplement only"
     (defmethod direct-product :around ((first hyperlattices/ortholattice:ortholattice)
                                        (second hyperlattices/ortholattice:ortholattice) &key (check t))
       (declare (ignore check))
       (hyperlattices/finite-hyperstructure::%direct-product 'lattice first second nil))
     (products-of-ortholattices))
    ("a state need not add over orthogonal elements"
     (setf (gethash :state-additive *axioms*) (cons "broken" (constantly nil)))
     (axioms-of-a-state check-1-states-of-boolean-lattices))
    ("a state may be negative"
     (setf (gethash :state-non-negative *axioms*) (cons "broken" (constantly nil)))
     (axioms-of-a-state))
    ("a state need not be normalized"
     (setf (gethash :state-normalized *axioms*) (cons "broken" (constantly nil)))
     (axioms-of-a-state))
    ("the linear program stops before it is optimal"
     (defun hyperlattices/quantum-lattice::%minimize (tableau costs basis columns)
       (declare (ignore tableau costs basis columns))
       nil)
     (check-3-existence-of-states a-pooled-estimate the-nearest-state-to-two-contexts))
    ("the certificate loses its signs"
     (defun hyperlattices/quantum-lattice::%integral (vector)
       (let ((scale (reduce #'lcm vector :key #'denominator)))
         (map 'list (lambda (v) (abs (* scale v))) vector)))
     (check-3-existence-of-states))
    ("counts are pooled instead of compared within a context"
     (defmethod estimate-state :around ((lattice hyperlattices/ortholattice:orthomodular-lattice) contexts)
       (declare (ignore contexts))
       (values (nth-value 0 (call-next-method)) 0))
     (a-pooled-estimate the-nearest-state-to-two-contexts))
    ("D may differ from 0 on orthogonal elements"
     (setf (gethash :decoherence-orthogonal-zero *axioms*) (cons "broken" (constantly nil))
           (gethash :state-additive *axioms*) (cons "broken" (constantly nil)))
     (the-postulate-of-1-3-0-on-mo2 axioms-of-a-state))
    ("D need not add over orthogonal elements"
     (setf (gethash :decoherence-orthogonal-additive *axioms*) (cons "broken" (constantly nil)))
     (axioms-of-a-decoherence-functional))
    ("strong positivity of D is never checked"
     (setf (gethash :decoherence-strongly-positive *axioms*) (cons "broken" (constantly nil)))
     (axioms-of-a-decoherence-functional))
    ("the conditional form takes D(given, x)"
     (defmethod conditional-quasiprobability
         ((structure hyperlattices/quantum-lattice:decoherence-quantum-lattice) x given)
       (/ (decoherence structure given x) (probability structure given)))
     (born-values-of-a-qubit check-8-the-conditional-form))
    ("the conditional form uses the meet for \"and\""
     (defmethod conditional-quasiprobability
         ((structure hyperlattices/quantum-lattice:decoherence-quantum-lattice) x given)
       (/ (probability structure (meet structure x given)) (probability structure given)))
     (conditional-values-outside-0-and-1 check-8-the-conditional-form))
    ("the Born functional forgets the phase"
     (defmethod decoherence ((structure hyperlattices/quantum-lattice:decoherence-quantum-lattice) x y)
       (realpart (%decoherence structure (element-index structure x) (element-index structure y))))
     (born-values-of-a-qubit check-6-decoherence-functionals-from-matrices
      check-7-two-states-that-only-d-tells-apart))
    ("projectors are not checked against the order"
     (defun hyperlattices/quantum-lattice::%check-projector (atom matrix size)
       (declare (ignore atom matrix size))
       nil)
     (refusals-of-projectors))
    ("any Hermitian matrix of trace 1 represents a state"
     (defun hyperlattices/quantum-lattice::%positive-semidefinite-p (a) (declare (ignore a)) t)
     (answers-of-representing-density-matrix check-2-states-of-mo2-and-density-matrices
      refusals-of-projectors))
    ("the shortest matrix always settles the question"
     (defun hyperlattices/quantum-lattice::%density-matrix (operators values size)
       (multiple-value-bind (matrix only)
           (hyperlattices/quantum-lattice::%shortest-solution operators values size)
         (cond ((null matrix) (values nil :none))
               ((hyperlattices/quantum-lattice::%positive-semidefinite-p matrix)
                (values matrix (if only :unique :found)))
               (t (values nil :none)))))
     (answers-of-representing-density-matrix))
    ("a mixture takes the weights the other way round"
     (defun hyperlattices/quantum-lattice::%mixture (first second weight)
       (map 'simple-vector (lambda (a b) (+ (* (- 1 weight) a) (* weight b))) first second))
     (mixtures states-are-convex))
    ;; The orthomodular and quantum hyperlattices of 1.5.0
    ("the join of orthogonal elements may leave out their least upper bound"
     (setf (gethash :orthogonal-join *axioms*) (cons "broken" (constantly nil)))
     (axioms-of-an-orthomodular-hyperlattice))
    ("an orthomodular hyperlattice need not be strong"
     (defmethod required-axioms :around
         ((structure hyperlattices/orthomodular-hyperlattice:orthomodular-hyperlattice))
       (remove :strong (call-next-method)))
     (axioms-of-an-orthomodular-hyperlattice the-library-agrees-with-the-postulate the-axioms-in-order))
    ("the orthomodular law reads the hyperjoin as the earlier condition did"
     (setf (gethash :orthomodular *axioms*)
           (cons "broken"
                 (lambda (s)
                   (%pair-witness s (lambda (i j)
                                      (or (not (%leq s i j))
                                          (operation-member-p (join-operation s) j
                                                              i (%meet s (%perp s i) j))))))))
     (axioms-of-an-orthomodular-hyperlattice check-2-upset-hyperlattices))
    ("the superposition join leaves out the superpositions"
     (defun %superposition-joins (lattice) (join-operation lattice))
     (the-superposition-join-of-mo2 check-3-the-superposition-join a-superposition-of-outcomes))
    ("the superposition join is made on any lattice"
     (defun %check-modular (lattice) (declare (ignore lattice)) nil)
     (refusals-of-superpositions check-3-the-superposition-join))
    ("the least upper bound is any upper bound"
     (defmethod lattice-join-operation
         ((structure hyperlattices/orthomodular-hyperlattice:orthomodular-hyperlattice))
       (%store-elements (cardinality structure) (constantly (%unit structure))))
     (the-lattice-of-the-meet check-2-upset-hyperlattices))
    ("a hyperlattice on a quantum lattice loses the state"
     (defmethod %with-joins ((lattice hyperlattices/quantum-lattice:quantum-lattice) joins
                             &key extra-axioms check)
       (%rejoin 'hyperlattices/orthomodular-hyperlattice:orthomodular-hyperlattice lattice joins
                :extra-axioms extra-axioms :check check))
     (constructors-that-keep-a-state a-state-on-a-hyperlattice))
    ("a state is asked to add at every element of a join"
     (setf (gethash :state-additive *axioms*)
           (cons "broken"
                 (lambda (s)
                   (%pair-witness s (lambda (i j)
                                      (or (not (%orthogonal s i j))
                                          (every (lambda (k)
                                                   (= (svref (state-vector s) k)
                                                      (+ (svref (state-vector s) i) (svref (state-vector s) j))))
                                                 (bitset-indices (operation-set (join-operation s) i j)))))))))
     (a-state-on-a-hyperlattice))
    ("two hyperjoins are mixed as if they were one"
     (defmethod mix-states ((first hyperlattices/quantum-hyperlattice:quantum-hyperlattice)
                            (second hyperlattices/quantum-hyperlattice:quantum-hyperlattice) weight)
       (%with-joins (mix-states (meet-lattice first) (meet-lattice second) weight) (join-operation first)))
     (refusals-of-mixtures-and-products))
    ("the weights of a product are exchanged"
     (defmethod direct-product :around ((first hyperlattices/quantum-lattice:quantum-lattice)
                                        (second hyperlattices/quantum-lattice:quantum-lattice)
                                        &key (check t) weight)
       (call-next-method first second :check check :weight (and weight (- 1 weight))))
     (products-with-a-weight check-5-the-direct-product-is-no-composite))
    ("a product of hyperlattices has the join of the lattice"
     (defun %hyperproduct (first second lattice check)
       (declare (ignore first second))
       (%with-joins lattice (join-operation lattice) :check check))
     (products-of-orthomodular-hyperlattices products-with-a-weight))
    ("the hyperjoin of projections asks for one of its two spans"
     (defmethod in-join-p ((structure hyperlattices/projection-hyperlattice:projection-hyperlattice) z x y)
       (let ((span (hyperlattices/projection-hyperlattice::%span-of x y)))
         (hyperlattices/projection-hyperlattice::%same-p
          span (hyperlattices/projection-hyperlattice::%span-of x z))))
     (a-qubit check-1-the-laws check-2-against-echelon-forms))
    ("a complement is taken without conjugation"
     (defun hyperlattices/projection-hyperlattice::%whole-complement (basis)
       (let* ((vectors (decode-basis basis))
              (null (hyperlattices/matrices:%null-vectors
                     (make-array (list (length vectors)
                                       (hyperlattices/projection-hyperlattice::%dimension basis))
                                 :initial-contents vectors))))
         (canonical-form
          (encode-basis 'hyperlattices/tensor-train:tensor-train (factor-dimensions basis)
                        (loop for i below (array-dimension null 0)
                              collect (loop for j below (array-dimension null 1)
                                            collect (aref null i j)))))))
     (check-2-against-echelon-forms))
    ("a canonical train keeps the cuts it was given"
     (defmethod canonical-form ((basis hyperlattices/tensor-train:tensor-train)) basis)
     (check-2-against-echelon-forms check-2-a-round-trip))
    ("inner products are not conjugated"
     (defmethod inner-products :around ((first hyperlattices/tensor-train:tensor-train)
                                        (second hyperlattices/tensor-train:tensor-train))
       (let ((products (call-next-method)))
         (dotimes (k (array-total-size products) products)
           (setf (row-major-aref products k) (conjugate (row-major-aref products k))))))
     (check-2-operations-of-an-encoding check-2-against-echelon-forms))
    ("a projection of more than half the rank keeps the basis of its range"
     (defun hyperlattices/projection-hyperlattice::%projection (basis &optional complement)
       (make-instance 'hyperlattices/projection-hyperlattice:projection
                      :basis basis :complement (and complement t)))
     (check-2-against-echelon-forms))
    ("the key of a projection leaves out which side is kept"
     (defmethod element-key ((structure hyperlattices/projection-hyperlattice:projection-hyperlattice) element)
       (let ((key 1))
         (write-basis (hyperlattices/projection-hyperlattice::%basis element)
                      (lambda (octet) (setf key (+ octet (* 256 key)))))
         key))
     (an-index-of-a-qubit check-2-against-echelon-forms))
    ("the stream of a train drops signs"
     (defun hyperlattices/tensor-train::%write-rational (x sink)
       (hyperlattices/tensor-train::%write-natural (* 2 (abs (numerator x))) sink)
       (hyperlattices/tensor-train::%write-natural (denominator x) sink))
     (check-2-a-round-trip))
    ("the witness of associativity swaps two of its elements"
     (defmethod associativity-witness
         ((structure hyperlattices/projection-hyperlattice:projection-hyperlattice) x y w z)
       (meet structure
             (hyperlattices/projection-hyperlattice::%span-of y x)
             (hyperlattices/projection-hyperlattice::%span-of w z)))
     (check-1-the-laws))
    ("a join that is infinite is listed as two elements"
     (defun hyperlattices/projection-hyperlattice::%finite-join (structure x y)
       (list (bottom structure) x y))
     (joins-that-can-be-listed))
    ("an index reads its order upside down"
     (defmethod leq ((structure hyperlattices/projection-hyperlattice:projection-index) a b)
       (logbitp b (aref (hyperlattices/projection-hyperlattice::%below structure) a)))
     (an-index-of-a-qubit an-index-agrees-with-the-order))
    ("D has its two arguments the other way round"
     (defmethod decoherence :around
         ((structure hyperlattices/projection-hyperlattice:projection-quantum-hyperlattice) x y)
       (call-next-method structure y x))
     (a-qubit-in-a-state check-3-against-the-lattice-of-a-qubit check-3-kirkwood-dirac-values))
    ("D is half of tr(p R q) and half of tr(q R p)"
     (defmethod decoherence :around
         ((structure hyperlattices/projection-hyperlattice:projection-quantum-hyperlattice) x y)
       (/ (+ (call-next-method) (call-next-method structure y x)) 2))
     (a-qubit-in-a-state check-3-against-the-lattice-of-a-qubit check-3-kirkwood-dirac-values))
    ("vectors of a mixture are taken as normalized"
     (defun hyperlattices/projection-hyperlattice::%components (structure basis)
       (let ((products (inner-products basis (hyperlattices/projection-hyperlattice::%support structure))))
         (values products products)))
     (a-qubit-in-a-state check-3-kirkwood-dirac-values))
    ("a state keeps directions of weight 0"
     (defun hyperlattices/projection-hyperlattice::%canonical-state (vectors weights)
       (let ((basis (canonical-form vectors)))
         (values basis (hyperlattices/projection-hyperlattice::%on-basis basis vectors weights))))
     (mixtures-have-one-density-matrix check-3-after-an-event))
    ("the state after an event is not rescaled"
     (defmethod conditional-state :around
         ((structure hyperlattices/projection-hyperlattice:projection-quantum-hyperlattice) given)
       (let ((after (call-next-method))
             (weight (probability structure given)))
         (hyperlattices/projection-hyperlattice::%with-space
          (class-of after) after
          (hyperlattices/projection-hyperlattice::%support after)
          (hyperlattices/matrices:%product
           (make-array '(1 1) :initial-element weight)
           (hyperlattices/projection-hyperlattice::%weights after)))))
     (a-qubit-in-a-state check-3-after-an-event))
    ("a matrix with a negative eigenvalue makes a state"
     (defun hyperlattices/projection-hyperlattice::%check-density-matrix (matrix dimension)
       (unless (equal (array-dimensions matrix) (list dimension dimension))
         (hl-error "~S is no ~D by ~D matrix." matrix dimension dimension)))
     (refusals-of-states-on-projections))
    ("a partial trace multiplies by the inner products the wrong way round"
     (defun hyperlattices/projection-hyperlattice::%kronecker (a b)
       (let ((rows (array-dimension b 0))
             (columns (array-dimension b 1)))
         (hyperlattices/matrices:%matrix
          (* rows (array-dimension a 0)) (* columns (array-dimension a 1))
          (lambda (row column)
            (* (aref a (floor row rows) (floor column columns))
               (conjugate (aref b (mod row rows) (mod column columns))))))))
     (check-5-reduced-states check-5-composites))
    ("a reduced state counts its factors from the right"
     (defmethod reduced-state :around
         ((structure hyperlattices/projection-hyperlattice:projection-quantum-hyperlattice) positions)
       (let ((last (1- (length (factor-dimensions structure)))))
         (call-next-method structure (reverse (mapcar (lambda (k) (- last k)) positions)))))
     (check-5-reduced-states check-5-composites))
    ("p (x) q is p (x) 1 when q is kept by its complement"
     (defmethod tensor-product :around
         ((first hyperlattices/projection-hyperlattice:projection)
          (second hyperlattices/projection-hyperlattice:projection))
       (if (hyperlattices/projection-hyperlattice::%complement-p second)
           (call-next-method first (hyperlattices/projection-hyperlattice::%projection
                                    (encode-basis 'hyperlattices/tensor-train:tensor-train
                                                  (factor-dimensions second) '())
                                    t))
           (call-next-method)))
     (check-5-composites))
    ("a split train numbers its left part the other way round"
     (defmethod split-basis :around ((basis hyperlattices/tensor-train:tensor-train) count)
       (multiple-value-bind (left right) (call-next-method)
         (let ((size (basis-size left)))
           (values (combine-basis (hyperlattices/matrices:%matrix
                                   size size (lambda (i j) (if (= j (- size 1 i)) 1 0)))
                                  left)
                   right))))
     (check-5-split-bases check-5-a-bell-state))
    ("a Schmidt rank is asked of any projection"
     (defmethod schmidt-ranks :around ((object hyperlattices/projection-hyperlattice:projection))
       (if (< 4 (projection-rank object))
           (call-next-method)
           (cut-sizes (hyperlattices/projection-hyperlattice::%range-basis object))))
     (refusals-of-composites))
    ;; Linear maps
    ("a matrix acts on a core by its transpose"
     (defun hyperlattices/tensor-train::%core-image (core matrix)
       (let* ((d (array-dimension matrix 0))
              (right (floor (array-dimension core 1) d)))
         (hyperlattices/matrices:%matrix
          (array-dimension core 0) (* d right)
          (lambda (i j)
            (multiple-value-bind (value k) (floor j right)
              (loop for b below d sum (* (aref matrix b value) (aref core i (+ k (* b right))))))))))
     (check-images-of-vectors check-states-under-a-map))
    ("only the first matrix of a term acts"
     (defun hyperlattices/tensor-train::%term-image (term train)
       (hyperlattices/tensor-train::%train
        (factor-dimensions train)
        (loop for core in (hyperlattices/tensor-train::tensor-train-cores train)
              for position from 0
              collect (if (eql position (car (first term)))
                          (hyperlattices/tensor-train::%core-image core (cdr (first term)))
                          core))))
     (gates-of-one-and-two-qubits check-images-of-vectors))
    ("only the first two terms of a map count"
     (defmethod transform-basis :around ((map hyperlattices/linear-map:linear-map) basis)
       (if (nthcdr 2 (linear-map-terms map))
           (call-next-method (make-linear-map (factor-dimensions map)
                                              (subseq (linear-map-terms map) 0 2))
                             basis)
           (call-next-method)))
     (check-images-of-vectors))
    ("every map but 0 is a multiple of a unitary one"
     (defmethod unitary-factor :around ((map hyperlattices/linear-map:linear-map))
       (or (call-next-method) (and (linear-map-terms map) 1)))
     (check-unitary-factors a-homomorphism-need-not-be-a-gate))
    ("smaller cuts lose the length of a vector"
     (defun hyperlattices/linear-map::%with-small-cuts (basis) (canonical-form basis))
     (gates-of-one-and-two-qubits check-unitary-factors))
    ("the adjoint of a map is its transpose"
     (defun hyperlattices/linear-map::%adjoint-terms (terms)
       (loop for term in terms
             collect (loop for (position . matrix) in term
                           for d = (array-dimension matrix 0)
                           collect (cons position (hyperlattices/matrices:%matrix
                                                   d d (let ((m matrix)) (lambda (i j) (aref m j i))))))))
     (check-unitary-factors))
    ("the image of an event forgets which side is kept"
     (defmethod transform :around ((map hyperlattices/linear-map:linear-map)
                                   (object hyperlattices/projection-hyperlattice:projection))
       (let ((image (call-next-method)))
         (if (hyperlattices/projection-hyperlattice::%complement-p object)
             (hyperlattices/projection-hyperlattice::%perp-of image)
             image)))
     (check-events-under-a-unitary-map))
    ("the weight of a moved state is always 1"
     (defmethod transform :around ((map hyperlattices/linear-map:linear-map)
                                   (object hyperlattices/projection-hyperlattice:projection-structure))
       (values (call-next-method) 1))
     (gates-of-one-and-two-qubits check-states-under-a-map check-a-projection-as-a-map))
    ("a moved state always has the superposition join"
     (defmethod transform :around ((map hyperlattices/linear-map:linear-map)
                                   (object hyperlattices/projection-hyperlattice:projection-quantum-lattice))
       (multiple-value-bind (state weight) (call-next-method)
         (values (superposition-hyperlattice state) weight)))
     (check-states-under-a-map))
    ("a map keeps the matrices it was given"
     (defun hyperlattices/linear-map::%copied-part (part factors)
       (declare (ignore factors))
       part)
     (refusals-of-linear-maps))
    ("a map that loses rank changes no core after the last it touches"
     (let ((right (fdefinition 'hyperlattices/tensor-train::%from-left)))
       (defun hyperlattices/tensor-train::%from-left (cores factors touched count first last)
         (let* ((part (subseq cores 0 (1+ last)))
                (end (funcall right part factors touched count first last)))
           (replace cores part)
           end)))
     (check-canonical-images check-states-core-by-core far-cuts-shrink))
    ("nothing is handed on past the first core that a map touches"
     (let ((right (fdefinition 'hyperlattices/tensor-train::%from-right)))
       (defun hyperlattices/tensor-train::%from-right (cores factors first end)
         (let ((part (subseq cores first)))
           (funcall right part (subseq factors first) 0 (- end first))
           (replace cores part :start1 first)
           nil)))
     (check-canonical-images check-states-core-by-core gates-of-one-and-two-qubits))
    ("a map touches only what its first term touches"
     (let ((right (fdefinition 'hyperlattices/tensor-train::%touch)))
       (defun hyperlattices/tensor-train::%touch (touched terms)
         (multiple-value-bind (first last) (funcall right touched terms)
           (let ((places (mapcar #'car (or (find-if-not #'null terms) '((0))))))
             (loop for q from first to last
                   unless (<= (reduce #'min places) q (reduce #'max places))
                     do (setf (svref touched q) nil))
             (values (reduce #'min places) (reduce #'max places))))))
     (check-canonical-images check-states-under-a-map))
    ("the matrices of one map stay for the next"
     (let ((right (fdefinition 'hyperlattices/tensor-train::%canonical-cores)))
       (defun hyperlattices/tensor-train::%canonical-cores (cores factors touched terms invertible-p)
         (let ((copy (copy-seq touched)))
           (prog1 (funcall right cores factors copy terms invertible-p)
             (dolist (term terms)
               (loop for (q . matrix) in term
                     do (setf (svref touched q) (loop for nil in terms collect matrix))))))))
     (check-maps-in-turn-on-many-qubits))
    ("every single product is taken for an invertible one"
     (let ((right (fdefinition 'hyperlattices/tensor-train::%canonical-cores)))
       (defun hyperlattices/tensor-train::%canonical-cores (cores factors touched terms invertible-p)
         (declare (ignore invertible-p))
         (funcall right cores factors touched terms t)))
     (check-canonical-images check-maps-in-turn-on-many-qubits))
    ("maps in turn go last one first"
     (defmethod transform-in-turn :around ((maps list) object)
       (if (ignore-errors (list-length maps)) (call-next-method (reverse maps) object) (call-next-method)))
     (check-maps-in-turn-on-many-qubits check-events-in-turn a-circuit-in-turn))
    ("maps in turn leave the density matrix on the support as it was"
     (defmethod %canonical-image-in-turn :around (maps basis)
       (values (call-next-method) (mapcar (constantly nil) maps)))
     (check-maps-in-turn-on-many-qubits check-maps-in-turn-in-another-encoding))
    ("maps in turn forget the trace of a map that has no unitary factor"
     (defmethod transform-in-turn :around ((maps list) (object hyperlattices/projection-hyperlattice:projection-structure))
       (multiple-value-bind (state trace) (call-next-method)
         (values state (if (every #'%placed-factor maps) trace 1))))
     (check-maps-in-turn-on-many-qubits))
    ("the positions of a map in turn are put in order"
     (let ((right (fdefinition '%joined-maps)))
       (defun %joined-maps (maps factors)
         (funcall right (loop for map in maps
                              collect (if (consp map) (cons (first map) (sort (copy-list (rest map)) #'<)) map))
                  factors)))
     (check-maps-in-turn-on-many-qubits check-joined-maps))
    ("a star points to its first legs though a layer follows them"
     (let ((right (fdefinition 'hyperlattices/linear-map::%join-hubs)))
       (defun hyperlattices/linear-map::%join-hubs (joiner hubs factor place-of)
         (funcall right joiner hubs factor place-of)
         (loop for group across (hyperlattices/linear-map::joiner-groups joiner)
               when (and (eq :star (first group)) (null (rest (second group))))
                 do (loop for part in (hyperlattices/linear-map::hub-legs (first (second group)))
                          do (setf (svref (hyperlattices/linear-map::joiner-parts joiner) (car part)) part)))))
     (check-joined-maps))
    ("two stars are joined whatever the matrix of their hub"
     (let ((right (fdefinition 'hyperlattices/linear-map::%joined-hub)))
       (defun hyperlattices/linear-map::%joined-hub (hub other place-of old-part)
         (funcall right hub
                  (make-instance 'hyperlattices/linear-map::hub
                                 :place (hyperlattices/linear-map::hub-place other)
                                 :projection (hyperlattices/linear-map::hub-projection hub)
                                 :rest (hyperlattices/linear-map::hub-rest hub)
                                 :legs (hyperlattices/linear-map::hub-legs other))
                  place-of old-part)))
     (check-joined-maps))
    ("a matrix goes into a layer before the one that is there"
     (let ((right (fdefinition 'hyperlattices/linear-map::%join-matrix)))
       (defun hyperlattices/linear-map::%join-matrix (joiner place matrix)
         (let* ((parts (hyperlattices/linear-map::joiner-parts joiner))
                (number (svref (hyperlattices/linear-map::joiner-last-groups joiner) place))
                (group (and (<= 0 number) (aref (hyperlattices/linear-map::joiner-groups joiner) number))))
           (if (and group (eq :layer (first group)))
               (setf (cdr (svref parts place))
                     (hyperlattices/matrices:%product (cdr (svref parts place)) matrix))
               (funcall right joiner place matrix)))))
     (check-joined-maps))
    ("the square of the root of 2 is 1"
     (defun hyperlattices/root-two::%product-of-parts (x y)
       (let ((p (exact-rational-part x)) (q (exact-root-part x))
             (s (exact-rational-part y)) (u (exact-root-part y)))
         (hyperlattices/root-two:make-root-two-number (+ (* p s) (* q u)) (+ (* p u) (* q s)))))
     (check-exact-numbers))
    ("the sign of a number is that of its part with the larger square, without the 2"
     (defmethod exact-sign ((x hyperlattices/root-two:root-two-number))
       (let ((p (exact-rational-part x)) (q (exact-root-part x)))
         (if (> (* p p) (* q q)) (signum p) (signum q))))
     (check-the-order-of-exact-numbers))
    ("a float is the sum of the floats of both parts"
     (defun hyperlattices/root-two::%real-float (x prototype)
       (+ (float (exact-rational-part x) prototype)
          (* (float (exact-root-part x) prototype) (sqrt (float 2 prototype)))))
     (check-the-order-of-exact-numbers))
    ("two numbers are equal when their rational parts are"
     (defun hyperlattices/root-two::%equal-parts-p (x y)
       (= (exact-rational-part x) (exact-rational-part y)))
     (check-exact-numbers check-equal-states-with-the-root-of-2))
    ("the adjoint of a matrix leaves the root part as it is"
     (defun hyperlattices/root-two-matrices:%root-two-adjoint (a)
       (hyperlattices/root-two-matrices:%root-two-matrix
        (hyperlattices/matrices:%adjoint (hyperlattices/root-two-matrices:%rational-part a))
        (and (hyperlattices/root-two-matrices:%root-part a)
             (hyperlattices/matrices:%matrix
              (hyperlattices/root-two-matrices:%column-count a)
              (hyperlattices/root-two-matrices:%row-count a)
              (lambda (i j) (aref (hyperlattices/root-two-matrices:%root-part a) j i))))))
     (check-values-with-the-root-of-2 check-maps-with-the-root-of-2))
    ("w has the square 1 and not i"
     (setf hyperlattices/linear-map::*root-of-unity*
           (make-array '(2 2) :initial-contents '((0 1) (1 0))))
     (a-t-gate-on-a-qubit check-states-under-maps-with-the-root-of-2))
    ("a map with the root of 2 in two places has w there once"
     (let ((right (fdefinition 'hyperlattices/linear-map::%root-power)))
       (defun hyperlattices/linear-map::%root-power (exponent)
         (funcall right (min 1 exponent))))
     (check-states-under-maps-with-the-root-of-2 check-maps-with-the-root-of-2))
    ("inner products leave out the added factor's part"
     (defun hyperlattices/linear-map::%root-two-products (first second)
       (inner-products first second))
     (check-values-with-the-root-of-2 check-equal-states-with-the-root-of-2))
    ("the unitary factor of a product is that of its first matrix"
     (let ((right (fdefinition 'hyperlattices/linear-map::%root-two-factor)))
       (defun hyperlattices/linear-map::%root-two-factor (map)
         (let ((terms (hyperlattices/linear-map::%simple-terms map)))
           (and (funcall right map)
                (if (rest terms)
                    (funcall right map)
                    (hyperlattices/linear-map::%matrix-factor (cdr (first (first terms)))))))))
     (check-maps-with-the-root-of-2))
    ("vectors that depend on each other with the root of 2 are kept"
     (defun hyperlattices/projection-hyperlattice::%canonical-root-two-state (vectors weights)
       (hyperlattices/projection-hyperlattice::%on-canonical-vectors vectors weights))
     (check-values-with-the-root-of-2 check-equal-states-with-the-root-of-2
      check-composites-with-the-root-of-2))
    ("the least certain event holds one part of each vector"
     (defmethod state-support ((structure hyperlattices/projection-hyperlattice::root-two-quantum-structure))
       (let* ((both (hyperlattices/projection-hyperlattice::%both-parts
                     (hyperlattices/projection-hyperlattice::%root-two-vectors structure)))
              (half (floor (basis-size both) 2)))
         (hyperlattices/projection-hyperlattice::%projection
          (canonical-form
           (combine-basis (hyperlattices/matrices:%matrix half (* 2 half)
                                                          (lambda (i j) (if (= j (* 2 i)) 1 0)))
                          both)))))
     (a-t-gate-on-a-qubit check-values-with-the-root-of-2))
    ("equal states must be kept in the same way"
     (defun hyperlattices/projection-hyperlattice::%equal-root-two-states-p (first second)
       (basis-equal-p (hyperlattices/projection-hyperlattice::%root-two-vectors first)
                      (hyperlattices/projection-hyperlattice::%root-two-vectors second)))
     (check-equal-states-with-the-root-of-2))
    ("the Schmidt ranks count over the complex rationals"
     (defmethod schmidt-ranks :around
         ((object hyperlattices/projection-hyperlattice::root-two-quantum-structure))
       (mapcar (lambda (rank) (* 2 rank)) (call-next-method)))
     (check-composites-with-the-root-of-2))
    ("a mixture has the two weights the other way round"
     (let ((right (fdefinition 'hyperlattices/projection-hyperlattice::%mixed-with-root-two)))
       (defun hyperlattices/projection-hyperlattice::%mixed-with-root-two (first second weight)
         (funcall right second first weight)))
     (check-equal-states-with-the-root-of-2))
    ("a matrix with the root of 2 and a negative eigenvalue makes a state"
     (defun hyperlattices/root-two-matrices:%negative-direction-p (matrix)
       (declare (ignore matrix))
       nil)
     (refusals-with-the-root-of-2))
    ("a measurement gets the rational parts of the probabilities"
     (let ((right (fdefinition '%split-number)))
       (defun %split-number (number weights split)
         (funcall right number (mapcar #'exact-rational-part weights) split)))
     (check-draws-with-the-root-of-2))
    ("a state with the root of 2 has no purity of its own"
     (remove-method (fdefinition 'purity)
                    (find-method (fdefinition 'purity) '()
                                 (list (find-class 'hyperlattices/projection-hyperlattice::root-two-quantum-structure))))
     (every-generic-function-knows-the-root-of-2))
    ("the state of a few factors has their values in reverse order"
     (let ((right (fdefinition 'hyperlattices/tensor-train::%slices-of-core)))
       (defun hyperlattices/tensor-train::%slices-of-core (core d)
         (reverse (funcall right core d))))
     (check-both-ways-to-a-part check-composites-with-the-root-of-2))
    ("nothing is joined"
     (defun hyperlattices/linear-map::%joined-hub (&rest arguments)
       (declare (ignore arguments))
       nil)
     (what-is-joined))
    ("the positions of a map in turn are not checked"
     (defun %check-maps (&rest arguments)
       (declare (ignore arguments)))
     (refusals-of-maps-in-turn))
    ("entries up to 2^63 are taken for small enough"
     (defun hyperlattices/flat-basis::%in-words-p (bound)
       (<= bound (1- (expt 2 63))))
     (check-numbers-of-any-size numbers-grow-out-of-words-and-back))
    ("a row says that its entries are smaller than they are"
     (let ((right (fdefinition 'hyperlattices/flat-basis::%largest-part)))
       (defun hyperlattices/flat-basis::%largest-part (row)
         (floor (funcall right row) 4)))
     (check-numbers-of-any-size numbers-grow-out-of-words-and-back))
    ("a map makes entries at most as large as its largest number says"
     (let ((right (fdefinition 'hyperlattices/flat-basis::%with-room)))
       (defun hyperlattices/flat-basis::%with-room (row growth)
         (funcall right row (min growth 1))))
     (check-numbers-of-any-size numbers-grow-out-of-words-and-back))
    ("a common divisor is taken out and forgotten"
     (let ((right (fdefinition 'hyperlattices/flat-basis::%settled)))
       (defun hyperlattices/flat-basis::%settled (row)
         (let ((scale (hyperlattices/flat-basis::row-scale row))
               (new (funcall right row)))
           (setf (hyperlattices/flat-basis::row-scale new) scale)
           new)))
     (check-numbers-of-any-size check-images-of-vectors))
    ("weights lose their common factor"
     (let ((right (fdefinition 'hyperlattices/flat-basis::%whole-weights)))
       (defun hyperlattices/flat-basis::%whole-weights (weights)
         (values (funcall right weights) 1)))
     (check-numbers-of-any-size check-2-operations-of-an-encoding))
    ("an inner product of rows is conjugate linear in the second"
     (let ((right (fdefinition 'hyperlattices/flat-basis::%inner-product)))
       (defun hyperlattices/flat-basis::%inner-product (first second)
         (conjugate (funcall right first second))))
     (check-2-operations-of-an-encoding check-numbers-of-any-size))
    ("a part of a matrix that has one number is taken for 1"
     (let ((right (fdefinition 'hyperlattices/flat-basis::%matrix-parts)))
       (defun hyperlattices/flat-basis::%matrix-parts (matrix distances)
         (remove 1 (funcall right matrix distances)
                 :key (lambda (part) (length (hyperlattices/flat-basis::part-distances part))))))
     (check-images-of-vectors check-flat-states-on-many-qubits))
    ("entries that a matrix links in one direction only are done apart"
     (let ((right (fdefinition 'hyperlattices/flat-basis::%linked-indices)))
       (defun hyperlattices/flat-basis::%linked-indices (matrix)
         (funcall right (hyperlattices/matrices:%matrix
                         (array-dimension matrix 0) (array-dimension matrix 1)
                         (lambda (i j) (if (<= i j) (aref matrix i j) 0))))))
     (check-images-of-vectors check-numbers-of-any-size))
    ("the last combination of the other factors is left out"
     (let ((right (fdefinition 'hyperlattices/flat-basis::%start-groups)))
       (defun hyperlattices/flat-basis::%start-groups (dimensions positions)
         (destructuring-bind ((count . step) . others) (funcall right dimensions positions)
           (cons (cons (max 1 (1- count)) step) others))))
     (check-images-of-vectors check-flat-states-on-many-qubits))
    ("the first of the touched factors changes fastest"
     (let ((right (fdefinition 'hyperlattices/flat-basis::%distances)))
       (defun hyperlattices/flat-basis::%distances (dimensions positions)
         (sort (copy-seq (funcall right dimensions positions)) #'>)))
     (check-images-of-vectors check-flat-states-on-many-qubits))
    ("a canonical row keeps the sign of its first entry"
     (let ((right (fdefinition 'hyperlattices/flat-basis::%unit-row)))
       (defun hyperlattices/flat-basis::%unit-row (row lead)
         (let ((new (funcall right row lead)))
           (if (minusp (aref (hyperlattices/flat-basis::row-real-parts row) lead))
               (hyperlattices/flat-basis::%sum-of-rows
                '(-1) (list new) (hyperlattices/flat-basis::%row-length new))
               new))))
     (check-2-a-round-trip check-2-against-echelon-forms))
    ("rows that are done keep the leading places of later ones"
     (let ((right (fdefinition 'hyperlattices/flat-basis::%echelon-rows)))
       (defun hyperlattices/flat-basis::%echelon-rows (rows)
         (multiple-value-bind (echelon leads) (funcall right rows)
           (values (if (rest echelon)
                       (cons (hyperlattices/flat-basis::%sum-of-rows
                              '(1 1) (list (first echelon) (second echelon))
                              (hyperlattices/flat-basis::%row-length (first echelon)))
                             (rest echelon))
                       echelon)
                   leads))))
     (check-2-a-round-trip check-canonical-images))
    ("an entry of a row is read as its conjugate"
     (let ((right (fdefinition 'hyperlattices/flat-basis::%row-entry)))
       (defun hyperlattices/flat-basis::%row-entry (row place)
         (conjugate (funcall right row place))))
     (check-canonical-images check-states-core-by-core))
    ("the weights of single places forget the imaginary parts"
     (let ((right (fdefinition 'hyperlattices/flat-basis::%weight-at)))
       (defun hyperlattices/flat-basis::%weight-at (rows weights)
         (if (= 1 (length rows))
             (let ((re (hyperlattices/flat-basis::row-real-parts (svref rows 0))))
               (lambda (place) (expt (aref re place) 2)))
             (funcall right rows weights))))
     (check-draws-against-the-density-matrix check-flat-states-on-many-qubits))
    ("a flat basis of any size is made"
     (setf hyperlattices/flat-basis::*largest-dimension* (expt 2 40))
     (flat-bases-print-and-refuse))
    ("SPLIT is asked where only one value is possible"
     (defun %split-number (number weights split)
       (let ((total (reduce #'+ weights)))
         (funcall split number (loop for weight in weights collect (/ weight total)))))
     (check-what-a-split-is-asked draws-on-many-factors refusals-of-draws))
    ("the numbers of draws go to the values the other way round"
     (let ((right (fdefinition '%split-number)))
       (defun %split-number (number weights split)
         (reverse (funcall right number weights split))))
     (check-draws-against-the-density-matrix draws-on-many-factors))
    ("the coherences between the vectors of a mixture have the wrong sign of i"
     (let ((right (fdefinition '%weight-on)))
       (defun %weight-on (weights products)
         (funcall right (hyperlattices/matrices:%adjoint weights)
                  (hyperlattices/matrices:%matrix (array-dimension products 0) (array-dimension products 1)
                                                  (lambda (i j) (aref products j i))))))
     (check-draws-against-the-density-matrix))
    ("a factor that nobody looks at keeps its coherences"
     (defun hyperlattices/tensor-train::%on-both-values (weights d)
       (let ((size (* d (array-dimension weights 0))))
         (hyperlattices/matrices:%matrix size size (lambda (i j) (aref weights (floor i d) (floor j d))))))
     (check-draws-against-the-density-matrix draws-on-many-factors))
    ("the operator on fewer rows is forgotten"
     (let ((right (fdefinition 'hyperlattices/tensor-train::%fewest-rows)))
       (defun hyperlattices/tensor-train::%fewest-rows (rows weights)
         (multiple-value-bind (new operator) (funcall right rows weights)
           (values new (if (eq new rows) operator (hyperlattices/tensor-train::%unit-matrix (array-dimension new 1)))))))
     (check-draws-against-the-density-matrix))
    ("the factors to the right don't count"
     (let ((right (fdefinition 'hyperlattices/tensor-train::%products-to-the-right)))
       (defun hyperlattices/tensor-train::%products-to-the-right (cores factors)
         (loop for products in (funcall right cores factors)
               collect (hyperlattices/tensor-train::%unit-matrix (array-dimension products 0)))))
     (check-draws-against-the-density-matrix))
    ("the terms of a sum mix between the factors it touches"
     (let ((right (fdefinition 'hyperlattices/tensor-train::%side-by-side)))
       (defun hyperlattices/tensor-train::%side-by-side (parts d)
         (funcall right (loop for part in parts collect (first parts)) d)))
     (check-canonical-images check-maps-on-many-qubits))
    ("a core is taken for its neighbour when it has the same size"
     (defun hyperlattices/tensor-train::%same (new old)
       (if (and old (equal (array-dimensions new) (array-dimensions old))) old new))
     (check-canonical-images check-maps-on-many-qubits))
    ("no core is taken for its neighbour"
     (defun hyperlattices/tensor-train::%same (new old)
       (declare (ignore old))
       new)
     (equal-neighbours-are-one-object))
    ("a product forgets the denominators of its second matrix"
     (let ((right (fdefinition 'hyperlattices/matrices::%one-denominator)))
       (defun hyperlattices/matrices::%one-denominator (matrix)
         (values (funcall right matrix) 1)))
     (check-products-of-matrices check-maps-on-many-qubits))
    ("a product takes each block of columns for the first"
     (let ((right (fdefinition 'hyperlattices/matrices::%plain-product)))
       (defun hyperlattices/matrices::%plain-product (a b blocks)
         (let ((width (array-dimension b 0)))
           (funcall right
                    (hyperlattices/matrices:%matrix
                     (array-dimension a 0) (array-dimension a 1)
                     (lambda (i j) (aref a i (mod j width))))
                    b blocks))))
     (check-products-of-matrices check-maps-on-many-qubits))
    ("an elimination leaves the rows above a pivot as they are"
     (let ((right (fdefinition 'hyperlattices/matrices::%nclear-entry)))
       (defun hyperlattices/matrices::%nclear-entry (row pivot column from)
         (if (< from column) row (funcall right row pivot column from))))
     (check-eliminations))
    ("a row by itself is no echelon form of its own"
     (let ((right (fdefinition 'hyperlattices/matrices::%divided-row)))
       (defun hyperlattices/matrices::%divided-row (matrix)
         (values matrix (nth-value 1 (funcall right matrix)))))
     (check-eliminations))
    ("a row is divided by the content of its real parts"
     (defun hyperlattices/matrices::%content (row from)
       (reduce #'gcd (map 'list #'realpart (subseq row from))))
     (check-eliminations))
    ("a matrix of another array type is taken for one of the usual type"
     (defun hyperlattices/matrices::%exact-matrix (array) array)
     (matrices-of-other-array-types))
    ("0 on a diagonal is no obstacle to scaling"
     (defun hyperlattices/tensor-train::%invertible-diagonal-p (matrix)
       (let ((d (array-dimension matrix 0)))
         (loop for i below d
               always (loop for j below d always (or (= i j) (zerop (aref matrix i j)))))))
     (check-canonical-images check-states-core-by-core))
    ("scaled cores are not divided by their first numbers"
     (defun hyperlattices/tensor-train::%leads (core)
       (make-array (array-dimension core 0) :initial-element 1))
     (check-canonical-images diagonal-matrices-only-scale))
    ("the images are taken for the canonical basis itself"
     (defmethod %canonical-image :around (map basis)
       (let* ((canonical (call-next-method))
              (size (basis-size canonical)))
         (values canonical
                 (hyperlattices/matrices:%matrix size (basis-size basis)
                                                 (lambda (i j) (if (= i j) 1 0))))))
     (check-canonical-images check-states-core-by-core))
    ("an encoding with no way of its own gets the images as they are"
     (defmethod %canonical-image (map basis)
       (let ((size (basis-size basis)))
         (values (transform-basis map basis)
                 (hyperlattices/matrices:%matrix size size (lambda (i j) (if (= i j) 1 0))))))
     (check-an-encoding-of-its-own))
    ("a placed map keeps its factors in the order of the space"
     (defmethod place-linear-map :around (map positions factors)
       (call-next-method map (if (every #'integerp positions) (sort (copy-list positions) #'<) positions)
                         factors))
     (a-map-on-other-factors check-placed-maps))
    ("a placed map is always a multiple of a unitary one"
     (defmethod place-linear-map :around (map positions factors)
       (let ((placed (call-next-method)))
         (unless (unitary-factor placed)
           (setf (slot-value placed 'hyperlattices/linear-map::unitary-factor) 1))
         placed))
     (a-map-on-other-factors check-placed-maps))
    ("the bounds of the projections have no second value"
     (defmethod bottom :around ((structure hyperlattices/projection-hyperlattice:projection-structure))
       (values (call-next-method)))
     (bounds-of-projections-are-found))
    ;; The encodings of 2.0.0
    ("every element is an irreducible but the first"
     (defun hyperlattices/bit-vectors::%irreducibles (towards away representatives)
       (declare (ignore towards away))
       (rest representatives))
     (orders-on-tables every-small-relation))
    ("the last irreducible has no bit"
     (defun hyperlattices/bit-vectors::%selected-bits (rows chosen)
       (map 'simple-vector
            (lambda (row)
              (loop for place in (butlast chosen)
                    for k from 0
                    when (logbitp place row) sum (bit-singleton k)))
            rows))
     (lattices-on-tables orders-on-tables))
    ("the nearest bounds are all bounds"
     (defmethod operation-set ((operation nearest-bounds) i j)
       (call-next-method))
     (multilattices-match-the-model the-crown))
    ("membership in an upset join reads its bits the other way round"
     (defmethod operation-member-p ((operation all-bounds) k i j)
       (bitset-subset-p (%shared-bits operation i j) (svref (bound-bits operation) k)))
     (lattices-on-tables))
    ("membership in a superposition join asks for one of two joins"
     (defmethod operation-member-p ((operation superposition-operation) k i j)
       (= (%shared-bits operation i j) (%shared-bits operation i k)))
     (lattices-on-tables the-superposition-join-of-mo2))
    ("stored sets are looked up with the indices exchanged"
     (defmethod operation-set ((operation stored-operation) i j)
       (svref (hyperlattices/hyperjoin::stored-sets operation)
              (aref (hyperlattices/hyperjoin::stored-numbers operation)
                    (+ (* j (hyperlattices/hyperjoin::stored-size operation)) i))))
     (unlawful-operations-on-tables))
    ("an operation is taken for a rule that agrees on the diagonal only"
     (defun %same-operation-p (first second n)
       (dotimes (i n t)
         (unless (= (operation-set first i i) (operation-set second i i)) (return nil))))
     (unlawful-operations-on-tables what-each-structure-keeps))
    ("no rule is recognized"
     (defun %recognized (operation candidates n)
       (declare (ignore candidates n))
       operation)
     (what-each-structure-keeps))
    ("a functional is conjugated in its first argument"
     (defun state-value (states i j)
       (svref (state-entries states)
              (+ (* j (array-dimension (hyperlattices/state-vectors::state-rows states) 0)) i)))
     (a-functional-is-kept-as-vectors))
    ("an infinite structure is asked for its elements"
     (defun hyperlattices/finite-hyperstructure::%finite-encoding (structure) (encoding structure))
     (what-answers-for-infinite-types))
    ;; The class hierarchy of 2.0.0
    ("a multilattice is only a poset"
     (defclass hyperlattices/multilattice:multilattice (poset) ())
     (every-pair-of-types))
    ("a strong hyperlattice is no ordered superlattice"
     (defclass strong-hyperlattice (hyperlattice) ())
     (every-pair-of-types))
    ("a strong hyperlattice need not be strong"
     (defmethod required-axioms :around ((structure strong-hyperlattice))
       (set-difference (call-next-method) '(:strong :order)))
     (constructors-take-what-the-axioms-say))
    ("a poset need not be antisymmetric"
     (defmethod required-axioms :around ((structure poset))
       (remove :antisymmetric (call-next-method)))
     (constructors-take-what-the-axioms-say each-axiom-of-an-order-fails))
    ("a zero and a unit are never asked for"
     (setf (gethash :bounded *axioms*) (cons "broken" (constantly nil)))
     (a-zero-and-a-unit))))

(defparameter *part*
  (let ((part (uiop:getenv "BREAKS_PART")))
    (if part
        (mapcar #'parse-integer (uiop:split-string part :separator "/"))
        '(1 1)))
  "A list (K N): try only every Nth break, starting at the Kth.")

(setf *breaks* (loop for b in *breaks*
                     for i from 0
                     when (= (mod i (second *part*)) (1- (first *part*))) collect b))

(defun pairs-of-atoms (structure atoms)
  "The orthogonal pairs of ATOMS, indices into STRUCTURE."
  (loop for (a . others) on atoms
        nconc (loop for b in others
                    when (%orthogonal structure a b) collect (list a b))))

(defun test-symbol (name)
  "The test NAME names, in the suite of the library, of probabilistic lattices, of
probabilistic hyperlattices, of quantum measures, of ortholattices, of quantum
lattices, of orthomodular hyperlattices, of quantum hyperlattices, of
projection hyperlattices, or of orders, encodings or the class hierarchy."
  (loop for package in '(:hyperlattices-test :hyperlattices/probabilistic-lattice-test
                         :hyperlattices/probabilistic-hyperlattice-test
                         :hyperlattices/quantum-measure-test
                         :hyperlattices/ortholattice-test
                         :hyperlattices/quantum-lattice-test
                         :hyperlattices/orthomodular-hyperlattice-test
                         :hyperlattices/quantum-hyperlattice-test
                         :hyperlattices/projection-hyperlattice-test
                         :hyperlattices/poset-test
                         :hyperlattices/encodings-test
                         :hyperlattices/hierarchy-test)
        for symbol = (find-symbol (symbol-name name) package)
        when (and symbol (eq (symbol-package symbol) (find-package package))) return symbol
        finally (error "No test is named ~A." name)))

(defun verdicts (tests &optional (seed 20261216))
  (let ((report (cl-falsify:run (mapcar #'test-symbol tests)
                                :seed seed :print nil)))
    (mapcar (lambda (r) (list (cl-falsify:result-name r) (cl-falsify:result-verdict r)))
            (cl-falsify:report-results report))))

(let ((*package* (find-package :hyperlattices/deliberate-breaks)) (caught 0))
  (format t "~&IMPLEMENTATION: ~A ~A~%" (lisp-implementation-type) (lisp-implementation-version))
  (format t "Baseline (fixed source): ~S~%"
          (remove-duplicates (mapcar #'second (verdicts (loop for b in *breaks* append (third b))))))
  (dolist (b *breaks*)
    (destructuring-bind (name form tests) b
      (handler-bind ((warning #'muffle-warning)) (eval form))
      (let* ((vs (verdicts tests))
             (hit (some (lambda (v) (member (second v) '(:falsified :flaky))) vs)))
        (when hit (incf caught))
        (format t "~&~:[MISSED~;caught~]  ~A~%~{    ~{~(~A~) ~S~}~%~}" hit name vs)
        (finish-output))
      (restore)))
  (format t "~&~D of ~D breaks caught; tests failing after restore: ~:[none~;~:*~S~]~%" caught (length *breaks*)
          (remove-if (lambda (v) (eq (second v) :corroborated))
                     (verdicts (remove-duplicates (loop for b in *breaks* append (third b))) 777))))
(uiop:quit 0)
