;;;; packages.lisp -- every package of HYPERLATTICES

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; The library is organized by algebraic data type. One package holds the
;;;; generic interface, one the conditions, and each type has a package of
;;;; its own with its class, its constructors and its methods on the generic
;;;; functions. The top-level package HYPERLATTICES exports every public
;;;; symbol of the others, so code that uses the library needs only that one.
;;;;
;;;;   hyperlattices/generic-interface      the generic functions
;;;;   hyperlattices/conditions             the conditions
;;;;   hyperlattices/hyperstructure         the root of every type, and what an encoding answers
;;;;   hyperlattices/finite-hyperstructure  finite carriers: their encoding, and the methods that list them
;;;;   hyperlattices/preordered-set         carriers with a preorder
;;;;   hyperlattices/poset                  carriers with a partial order
;;;;   hyperlattices/generalized-lattice    partial orders that a join and a meet both give
;;;;   hyperlattices/multilattice           posets with minimal upper and maximal lower bounds
;;;;   hyperlattices/superlattice           superlattices
;;;;   hyperlattices/ordered-superlattice   superlattices with one partial order
;;;;   hyperlattices/hyperlattice           join hyperlattices
;;;;   hyperlattices/strong-hyperlattice    hyperlattices whose join agrees with their order
;;;;   hyperlattices/m-hyperlattice         Morgado hyperlattices
;;;;   hyperlattices/lattice                lattices and their properties
;;;;   hyperlattices/probabilistic-hyperlattice  bounded hyperlattices with a probability
;;;;   hyperlattices/probabilistic-lattice  lattices with an L-probability
;;;;   hyperlattices/quantum-measure        bounded hyperlattices with a quantum measure
;;;;   hyperlattices/orthomodular-hyperlattice  hyperlattices whose meet gives an orthomodular lattice
;;;;   hyperlattices/ortholattice           lattices with an orthocomplement
;;;;   hyperlattices/quantum-hyperlattice   orthomodular hyperlattices with a state
;;;;   hyperlattices/quantum-lattice        orthomodular lattices with a state
;;;;   hyperlattices/root-two               exact numbers with the root of 2
;;;;   hyperlattices/linear-map             linear maps of tensor products of spaces
;;;;   hyperlattices/tensor-train           an encoding of subspaces
;;;;   hyperlattices/flat-basis             another one, with every entry of its vectors
;;;;   hyperlattices/projection-hyperlattice  all projections on a complex space
;;;;   hyperlattices                        all of the above
;;;;
;;;; A type says which axioms hold, and an encoding keeps the carrier and computes
;;;; the operations. Each way to keep something has a package of its own, which is
;;;; not part of the API:
;;;;
;;;;   hyperlattices/bit-vectors            finite orders, and the bounds in them
;;;;   hyperlattices/hyperjoin              hyperoperations by a rule on an order, or as sets
;;;;   hyperlattices/state-vectors          decoherence functionals of finite types
;;;;
;;;; HYPERLATTICES/MATRICES has the exact matrices under the encodings,
;;;; HYPERLATTICES/ROOT-TWO-MATRICES those with the root of 2, and
;;;; HYPERLATTICES/INTERNALS names the helpers that the packages share. They are
;;;; not part of the API either.

(in-package :cl-user)

(defpackage #:hyperlattices/generic-interface
  (:use #:common-lisp)
  (:documentation "The generic functions of HYPERLATTICES. Each type package specializes them
on its class; a call with an argument of no type the function applies to
signals TYPE-ERROR.")
  (:export
   ;; Carrier
   #:elements #:cardinality #:element-p
   ;; Operations
   #:join-set #:meet-set #:join #:meet #:join-sets #:meet-sets
   ;; Axioms
   #:structure-axioms #:axiom-violations #:valid-p #:check-axioms
   #:strong-p #:konstantinidou-mittas-p
   ;; Order
   #:leq #:lt #:join-leq #:covers #:bottom #:top #:bounded-p
   #:principal-ideal #:principal-filter #:longest-chain #:height
   #:maximum-antichain #:width
   ;; Properties
   #:complements #:complemented-p #:distributive-p #:s-distributive-p
   #:subhyperlattice-p #:ideal-p #:filter-p #:prime-ideal-p #:congruence-p
   ;; Morphisms
   #:homomorphism-p #:isomorphism #:isomorphic-p
   ;; Display
   #:print-tables
   ;; Constructions from other structures
   #:upset-hyperlattice #:direct-product
   ;; Lattice properties
   #:modular-p #:boolean-p #:uniquely-complemented-p
   #:pseudocomplement #:pseudocomplemented-p
   #:heyting-implication #:heyting-p
   #:regular-p #:regular-elements #:refutation-join #:refutation-lattice #:stone-p
   ;; Probabilities
   #:make-probabilistic-lattice #:probability #:probabilities
   #:probability-valuation-p #:height-probability #:l-probabilistic-p
   #:make-probabilistic-hyperlattice #:hyper-valuation-p #:probability-reading
   ;; Quantum measures
   #:make-quantum-measure-hyperlattice #:quantum-measure-p #:quantum-measure
   #:quantum-measures #:measure-reading #:interference
   #:make-decoherence-hyperlattice #:decoherence-functional-p #:decoherence
   #:strongly-positive-p
   ;; Ortholattices
   #:make-ortholattice #:make-orthomodular-lattice #:orthocomplement
   #:orthogonal-p #:commutes-p #:orthomodular-p #:blocks #:orthocomplementations
   ;; Orthomodular hyperlattices
   #:make-orthomodular-hyperlattice #:superposition-hyperlattice #:meet-lattice
   ;; Quantum lattices
   #:make-quantum-lattice #:state-p #:find-state #:mix-states #:estimate-state
   #:make-decoherence-quantum-lattice #:conditional-quasiprobability
   #:born-lattice #:representing-density-matrix
   ;; Quantum hyperlattices
   #:make-quantum-hyperlattice #:make-decoherence-quantum-hyperlattice
   ;; Elements compared and joins tested without listing them
   #:equal-elements-p #:in-join-p
   ;; Encodings of a basis
   #:encode-basis #:encode-product #:decode-basis #:factor-dimensions #:basis-size
   #:cut-sizes #:canonical-form #:basis-equal-p #:append-bases #:combine-basis
   #:inner-products #:tensor-basis #:write-basis #:read-basis
   ;; Projection hyperlattices
   #:make-projection-hyperlattice #:make-projection-lattice #:product-vector #:superpose
   #:projection-onto #:projection-rank #:projection-basis #:projection-matrix
   #:associativity-witness #:write-element #:read-element #:element-key
   ;; Indexes of projections
   #:make-projection-index #:index-structure #:store-element #:stored-position
   #:stored-element
   ;; States on projection hyperlattices
   #:make-projection-quantum-hyperlattice #:density-matrix #:state-support #:purity
   #:equal-states-p #:conditional-state
   ;; Composites of quantum systems
   #:split-basis #:tensor-product #:reduced-state #:schmidt-ranks
   ;; Exact numbers
   #:exact-rational-part #:exact-root-part #:exact-sum #:exact-difference #:exact-product
   #:exact-quotient #:exact-conjugate #:exact-equal-p #:exact-sign #:exact-less-p
   #:exact-floor #:exact-float
   ;; Linear maps
   #:make-linear-map #:linear-map-terms #:unitary-factor #:place-linear-map #:transform-basis
   #:transform #:transform-in-turn #:draw-values))

(defpackage #:hyperlattices/conditions
  (:use #:common-lisp)
  (:documentation "The conditions HYPERLATTICES signals.")
  (:export
   #:hyperlattice-error
   #:axiom-violation
   #:axiom-violation-axiom
   #:axiom-violation-witnesses
   #:axiom-violation-structure
   #:not-an-element
   #:not-an-element-object
   #:not-single-valued
   #:infinite-join
   #:not-enumerable))

(defpackage #:hyperlattices/internals
  (:use #:common-lisp)
  (:documentation "Helpers shared by the type packages of HYPERLATTICES. Not part of the API.")
  (:export
   ;; Conditions
   #:hl-error #:simple-hyperlattice-error
   ;; Bitsets
   #:bit-singleton #:singleton-bitset-p #:singleton-index #:bitset-subset-p #:bitset-indices
   ;; Structures and their encodings
   #:encoded-set #:structure-encoding #:encoding #:extra-axioms #:write-carrier-size
   #:encoded-element-p #:encoded-equal-p #:encoded-leq #:encoded-in-join-p
   #:encoded-join-set #:encoded-meet-set #:encoded-join #:encoded-meet
   ;; Finite carriers
   #:finite-encoding #:finite-structure-p #:encoded-order
   #:elements-vector #:carrier-test #:join-operation #:meet-operation
   #:orthocomplement-vector #:values-vector #:decoherence-matrix
   #:operation-set #:operation-index #:operation-member-p #:%same-operation-p
   #:%changed-encoding #:%derive #:%decoherence
   #:%test-name #:%product-test
   #:%cardinality #:%ref #:element-index #:index-element #:bitset-elements #:elements-bitset
   #:proper-list-p #:*carrier-tests* #:%carrier #:%make
   #:%extend #:%leq #:%lt #:%upper-rows #:%row-preorder-witness
   #:%join #:%meet #:%zero #:%unit #:%index-elements #:%greatest #:%direct-product
   ;; Axioms
   #:*axioms* #:required-axioms
   ;; Relations as rows of bits
   #:%rows #:%relation-rows #:%transpose-rows
   ;; Orders
   #:%ordered-encoding #:%product-order #:%preorder-witness #:%antisymmetry-witness
   #:%check-partial-order
   ;; Probabilities
   #:%probability-vector
   ;; Quantum measures and quantum lattices
   #:%element-values #:%decoherence-vector
   #:%positive-semidefinite-witness
   ;; Ortholattices
   #:%perp #:%orthogonal #:%pair-witness
   #:%atoms #:%maximal-orthogonal-sets #:%join-of #:%orthocomplement-vector
   ;; Orthomodular and quantum hyperlattices
   #:lattice-join-operation #:%lattice-join
   #:%rejoin #:%with-joins #:%upset-joins #:%superposition-joins #:%rule-or-stored #:%check-modular #:%hyperproduct
   ;; Encodings
   #:%factors-name #:%check-factors #:%check-numbers #:%check-vector #:%check-same-space
   #:%canonical-image #:%canonical-image-in-turn #:%check-maps #:%placed-factor #:%joined-maps
   #:%joined-for #:%draw-values #:%draw-root-two-values #:%split-number
   #:%root-two-products #:%on-added-factor #:%unfolded-in-turn #:*products-with-the-root* #:*root-of-unity* #:%weight-on #:%traced-out
   #:%write-natural #:%read-natural #:%write-integer #:%read-integer
   #:%write-rational #:%read-rational))

(defpackage #:hyperlattices/hyperstructure
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/conditions
        #:hyperlattices/internals)
  (:documentation "HYPERSTRUCTURE, the class above every type of HYPERLATTICES with a join and
a meet: a carrier with two hyperoperations, which its encoding computes.")
  (:export #:hyperstructure))

(defpackage #:hyperlattices/bit-vectors
  (:use #:common-lisp #:hyperlattices/internals)
  (:documentation "BIT-ORDER: a finite order as the sets, in bits, of the irreducible elements
below and above each element, with its bounds read from the bits. Not part of the
API.")
  (:export #:relation-rows #:upper-rows #:row-joins #:related-p #:%relation
           #:bit-order #:make-bit-order #:partial-order-p
           #:order-joins #:order-meets #:order-members
           #:bound-operation #:bound-bits #:all-bounds #:nearest-bounds
           #:%shared-bits #:%same-side #:missing-bound))

(defpackage #:hyperlattices/hyperjoin
  (:use #:common-lisp #:hyperlattices/internals #:hyperlattices/bit-vectors)
  (:documentation "The hyperoperations on a finite order that the order does not fix: the upset
and the superposition join, by a rule on its bits, and any other as its sets, each
kept once. Not part of the API.")
  (:export #:upset-operation #:nearest-operations #:superposition-operation
           #:stored-operation #:%store #:%store-elements #:%stored #:%recognized))

(defpackage #:hyperlattices/matrices
  (:use #:common-lisp)
  (:documentation "Exact matrices of rationals and complex rationals, for the encodings of
HYPERLATTICES. Not part of the API.")
  (:export #:exact-matrix #:matrix-size
           #:%matrix #:%plus-product #:%product #:%adjoint #:%columns #:%zero-matrix-p
           #:%echelon #:%null-vectors #:%solve #:%one-denominator #:%content #:%common-denominator
           #:%primitive))

(defpackage #:hyperlattices/root-two
  (:use #:common-lisp #:hyperlattices/generic-interface)
  (:documentation "ROOT-TWO-NUMBER: the numbers p + q r for the positive root r of 2 and complex
rationals p and q, in exact arithmetic. EXACT-SUM, EXACT-PRODUCT and the other functions on exact
numbers take them together with the rationals and complex rationals.")
  (:export #:root-two-number #:make-root-two-number))

(defpackage #:hyperlattices/root-two-matrices
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/matrices
        #:hyperlattices/root-two)
  (:documentation "Exact matrices of rationals, complex rationals and ROOT-TWO-NUMBERs. Not part
of the API.")
  (:export #:root-two-matrix #:%rational-part #:%root-part #:%root-two-matrix
           #:%row-count #:%column-count #:%entry #:%matrix-of-numbers #:%array-of-numbers
           #:%root-two-product #:%root-two-adjoint #:%transposed #:%with-each-part #:%root-two-conjugated #:%root-two-scaled
           #:%root-two-kronecker #:%root-two-trace #:%real-number #:%unfolded #:%folded
           #:%root-two-solve #:%root-two-echelon #:%root-two-part #:%negative-direction-p
           #:%jointly-primitive))

(defpackage #:hyperlattices/state-vectors
  (:use #:common-lisp #:hyperlattices/matrices)
  (:documentation "STATE-VECTORS: a functional of two elements of a finite carrier, as a vector
for each element and one matrix. Not part of the API.")
  (:export #:state-vectors #:make-state-vectors #:state-value #:state-entries))

(defpackage #:hyperlattices/finite-hyperstructure
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/conditions
        #:hyperlattices/internals #:hyperlattices/hyperstructure
        #:hyperlattices/bit-vectors
        #:hyperlattices/hyperjoin
        #:hyperlattices/state-vectors)
  (:documentation "FINITE-HYPERSTRUCTURE, the type of the hyperstructures whose elements can be
listed. The methods here go through a whole carrier.")
  (:export #:finite-hyperstructure #:axiom-description #:operation-from-table))

(defpackage #:hyperlattices/preordered-set
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/conditions
        #:hyperlattices/internals #:hyperlattices/hyperstructure
        #:hyperlattices/finite-hyperstructure
        #:hyperlattices/bit-vectors)
  (:documentation "PREORDERED-SET: a carrier with a reflexive and transitive relation. It has
no join or meet of its own.")
  (:export #:preordered-set #:make-preordered-set))

(defpackage #:hyperlattices/poset
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/conditions
        #:hyperlattices/internals #:hyperlattices/hyperstructure
        #:hyperlattices/finite-hyperstructure #:hyperlattices/preordered-set)
  (:documentation "POSET: a carrier with a partial order. It has no join or meet of its own.")
  (:export #:poset #:make-poset))

(defpackage #:hyperlattices/generalized-lattice
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/conditions
        #:hyperlattices/internals #:hyperlattices/hyperstructure
        #:hyperlattices/finite-hyperstructure #:hyperlattices/poset)
  (:documentation "GENERALIZED-LATTICE: a partial order with two hyperoperations that agree
with it, the type above lattices, strong hyperlattices, ordered superlattices
and multilattices.")
  (:export #:generalized-lattice #:make-generalized-lattice))

(defpackage #:hyperlattices/multilattice
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/conditions
        #:hyperlattices/internals #:hyperlattices/hyperstructure
        #:hyperlattices/finite-hyperstructure #:hyperlattices/poset
        #:hyperlattices/generalized-lattice
        #:hyperlattices/bit-vectors
        #:hyperlattices/hyperjoin)
  (:documentation "MULTILATTICE: a poset with the minimal upper bounds for its join and the
maximal lower bounds for its meet (Benado, 1955), also called a generalised
lattice.")
  (:export #:multilattice #:make-multilattice))

(defpackage #:hyperlattices/superlattice
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/conditions
        #:hyperlattices/internals #:hyperlattices/hyperstructure
        #:hyperlattices/finite-hyperstructure)
  (:documentation "SUPERLATTICE: join and meet both hyperoperations (Mittas and
Konstantinidou, 1989).")
  (:export #:superlattice #:make-superlattice))

(defpackage #:hyperlattices/ordered-superlattice
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/conditions
        #:hyperlattices/internals #:hyperlattices/hyperstructure
        #:hyperlattices/finite-hyperstructure #:hyperlattices/generalized-lattice
        #:hyperlattices/superlattice)
  (:documentation "ORDERED-SUPERLATTICE: a superlattice whose operations give one partial order,
the superlattice of the literature (Jakubik, 1994).")
  (:export #:ordered-superlattice))

(defpackage #:hyperlattices/hyperlattice
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/conditions
        #:hyperlattices/internals #:hyperlattices/hyperstructure
        #:hyperlattices/finite-hyperstructure #:hyperlattices/poset
        #:hyperlattices/superlattice)
  (:documentation "HYPERLATTICE: a join hyperlattice, with a hyperoperation for join and an
ordinary meet (Konstantinidou and Mittas, 1977).")
  (:export #:hyperlattice #:make-hyperlattice #:lashkenari-davvaz-hyperlattice))

(defpackage #:hyperlattices/strong-hyperlattice
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/conditions
        #:hyperlattices/internals #:hyperlattices/hyperstructure
        #:hyperlattices/finite-hyperstructure #:hyperlattices/hyperlattice
        #:hyperlattices/ordered-superlattice)
  (:documentation "STRONG-HYPERLATTICE: a hyperlattice in which y is in x join y only when
x <= y (Rasouli and Davvaz, 2010).")
  (:export #:strong-hyperlattice))

(defpackage #:hyperlattices/m-hyperlattice
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/conditions
        #:hyperlattices/internals #:hyperlattices/hyperstructure
        #:hyperlattices/finite-hyperstructure #:hyperlattices/preordered-set
        #:hyperlattices/superlattice
        #:hyperlattices/bit-vectors
        #:hyperlattices/hyperjoin)
  (:documentation "M-HYPERLATTICE: Morgado's hyperlattice of a preorder.")
  (:export #:m-hyperlattice #:make-m-hyperlattice))

(defpackage #:hyperlattices/lattice
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/conditions
        #:hyperlattices/internals #:hyperlattices/hyperstructure
        #:hyperlattices/finite-hyperstructure #:hyperlattices/multilattice
        #:hyperlattices/superlattice #:hyperlattices/hyperlattice
        #:hyperlattices/strong-hyperlattice #:hyperlattices/m-hyperlattice
        #:hyperlattices/bit-vectors
        #:hyperlattices/hyperjoin)
  (:documentation "LATTICE: join and meet both single-valued. Its methods add the lattice
properties: modularity, unique complementation, pseudocomplements, Heyting
implication, the refutation lattice and Stone lattices.")
  (:export #:lattice #:make-lattice #:lattice-from-order
           #:chain-lattice #:boolean-lattice #:diamond-lattice #:pentagon-lattice))

(defpackage #:hyperlattices/probabilistic-hyperlattice
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/conditions
        #:hyperlattices/internals #:hyperlattices/hyperstructure
        #:hyperlattices/finite-hyperstructure
        #:hyperlattices/hyperlattice #:hyperlattices/strong-hyperlattice
        #:hyperlattices/lattice)
  (:documentation "PROBABILISTIC-HYPERLATTICE: a bounded join hyperlattice with a
probability P into the rationals, ordered by its meet, with P(0) = 0,
P(1) = 1, x < y implies P(x) < P(y), and a hyper-valuation law that says
which elements of x join y it speaks of: the least value of P on x join y
(reading :LEAST), every value (:EVERY), or a bound on every value (:BOUND).
The postulate of the 1.2.0 roadmap.")
  (:export #:probabilistic-hyperlattice))

(defpackage #:hyperlattices/probabilistic-lattice
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/conditions
        #:hyperlattices/internals #:hyperlattices/hyperstructure
        #:hyperlattices/finite-hyperstructure
        #:hyperlattices/lattice #:hyperlattices/probabilistic-hyperlattice)
  (:documentation "PROBABILISTIC-LATTICE: a lattice with an L-probability function
(L. Narens, Probabilistic Lattices, World Scientific 2015, Def. 4.8): a map P
into the rationals with P(0) = 0, P(1) = 1, x < y implies P(x) < P(y), and
P(x join y) + P(x meet y) = P(x) + P(y) for all x and y.")
  (:export #:probabilistic-lattice))

(defpackage #:hyperlattices/quantum-measure
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/conditions
        #:hyperlattices/internals #:hyperlattices/hyperstructure
        #:hyperlattices/finite-hyperstructure
        #:hyperlattices/hyperlattice #:hyperlattices/strong-hyperlattice
        #:hyperlattices/lattice
        #:hyperlattices/state-vectors)
  (:documentation "QUANTUM-MEASURE-HYPERLATTICE: a bounded join hyperlattice with a
quantum measure mu in the sense of Sorkin (Mod. Phys. Lett. A 9 (1994)):
mu(0) = 0, mu(1) = 1, mu >= 0 and the third sum rule I3 = 0 on every triple
of non-zero elements with pairwise meets 0, the join of a join set read as
its least value of mu (reading :LEAST) or as every value (:EVERY).
DECOHERENCE-HYPERLATTICE adds a Hermitian decoherence functional D, additive
in each argument on disjoint pairs, with mu(x) = D(x, x). QUANTUM-MEASURE-LATTICE
and DECOHERENCE-LATTICE are their versions on a lattice. The postulate of the
1.3.0 roadmap.")
  (:export #:quantum-measure-hyperlattice #:strong-quantum-measure-hyperlattice
           #:quantum-measure-lattice #:decoherence-hyperlattice
           #:strong-decoherence-hyperlattice #:decoherence-lattice))

(defpackage #:hyperlattices/orthomodular-hyperlattice
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/conditions
        #:hyperlattices/internals #:hyperlattices/hyperstructure
        #:hyperlattices/finite-hyperstructure
        #:hyperlattices/hyperlattice #:hyperlattices/strong-hyperlattice
        #:hyperlattices/lattice
        #:hyperlattices/bit-vectors
        #:hyperlattices/hyperjoin)
  (:documentation "ORTHOMODULAR-HYPERLATTICE: a strong join hyperlattice whose meet gives
an orthomodular lattice L, with the join of x and y in L among the elements of
x join y whenever x <= y'. Part of the 1.5.0 roadmap.")
  (:export #:orthomodular-hyperlattice))

(defpackage #:hyperlattices/ortholattice
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/conditions
        #:hyperlattices/internals #:hyperlattices/hyperstructure
        #:hyperlattices/finite-hyperstructure
        #:hyperlattices/lattice #:hyperlattices/orthomodular-hyperlattice)
  (:documentation "ORTHOLATTICE: a lattice with an orthocomplement, an
order-reversing involution that sends each element to a complement of it.
ORTHOMODULAR-LATTICE adds the orthomodular law, x <= y implies
y = x join (x' meet y). HORIZONTAL-LATTICE and PASTED-LATTICE make examples.
Part of the 1.4.0 roadmap.")
  (:export #:ortholattice #:orthomodular-lattice #:horizontal-lattice #:pasted-lattice))

(defpackage #:hyperlattices/quantum-hyperlattice
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/conditions
        #:hyperlattices/internals #:hyperlattices/hyperstructure
        #:hyperlattices/finite-hyperstructure
        #:hyperlattices/orthomodular-hyperlattice #:hyperlattices/ortholattice)
  (:documentation "QUANTUM-HYPERLATTICE: an orthomodular hyperlattice with a state s of the
lattice L of its meet. DECOHERENCE-QUANTUM-HYPERLATTICE has the state
s(x) = D(x, x) of a decoherence functional D of L. Both are read at the join
of L, so they are the states and functionals of L. The postulate of the 1.5.0
roadmap.")
  (:export #:quantum-hyperlattice #:decoherence-quantum-hyperlattice))

(defpackage #:hyperlattices/quantum-lattice
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/conditions
        #:hyperlattices/internals #:hyperlattices/hyperstructure
        #:hyperlattices/finite-hyperstructure
        #:hyperlattices/lattice #:hyperlattices/ortholattice
        #:hyperlattices/quantum-hyperlattice
        #:hyperlattices/state-vectors)
  (:documentation "QUANTUM-LATTICE: an orthomodular lattice with a state s:
s >= 0, s(1) = 1 and s(x join y) = s(x) + s(y) when x <= y'.
DECOHERENCE-QUANTUM-LATTICE has the state s(x) = D(x, x) of a decoherence
functional D that is Hermitian, additive on orthogonal pairs, 0 on them and
strongly positive. Exact in rationals and complex rationals. The postulate of
the 1.4.0 roadmap.")
  (:export #:quantum-lattice #:decoherence-quantum-lattice))

(defpackage #:hyperlattices/linear-map
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/internals
        #:hyperlattices/matrices #:hyperlattices/root-two
        #:hyperlattices/root-two-matrices)
  (:documentation "LINEAR-MAP: a linear map of a tensor product of spaces to itself, as a sum
of products of one matrix for each factor it touches, in exact arithmetic.
TRANSFORM-BASIS applies one to the vectors of a basis, and TRANSFORM to an event or
to a structure with a state. A map U with U* U = c for a number c > 0, its
UNITARY-FACTOR, keeps the order, the operations and the orthocomplement of the
projections. A ROOT-TWO-MAP is one with the root of 2 in its matrices.")
  (:export #:linear-map #:root-two-map))

(defpackage #:hyperlattices/tensor-train
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/internals
        #:hyperlattices/matrices #:hyperlattices/root-two #:hyperlattices/root-two-matrices
        #:hyperlattices/linear-map)
  (:documentation "TENSOR-TRAIN: a list of vectors in a tensor product of spaces, as one matrix
for each factor, in exact arithmetic. In canonical form each matrix is in
reduced row echelon form, so that lists with one span have one train. The
first encoding of the 1.6.0 roadmap.")
  (:export #:tensor-train))

(defpackage #:hyperlattices/flat-basis
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/internals
        #:hyperlattices/matrices #:hyperlattices/root-two #:hyperlattices/root-two-matrices
        #:hyperlattices/linear-map #:hyperlattices/tensor-train)
  (:documentation "FLAT-BASIS: a list of vectors in a tensor product of spaces, with every entry,
in exact arithmetic. Its size is that of the space, whatever the vectors are, and small whole
numbers are kept in machine words. The second encoding, for deep circuits on few qubits.")
  (:export #:flat-basis))

(defpackage #:hyperlattices/projection-hyperlattice
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/conditions
        #:hyperlattices/internals #:hyperlattices/hyperstructure #:hyperlattices/poset
        #:hyperlattices/orthomodular-hyperlattice #:hyperlattices/ortholattice
        #:hyperlattices/quantum-hyperlattice #:hyperlattices/quantum-lattice
        #:hyperlattices/matrices #:hyperlattices/root-two #:hyperlattices/root-two-matrices
        #:hyperlattices/linear-map #:hyperlattices/tensor-train)
  (:documentation "PROJECTION-HYPERLATTICE: all projections on a finite-dimensional complex
space, or all its subspaces, with the superposition join { z : x + z = y + z =
x + y }. PROJECTION-LATTICE has the span for its join, and PROJECTION-STRUCTURE is
the class above both. Their elements are
instances of PROJECTION, computed when asked for, and a PROJECTION-INDEX stores
some of them under unique keys with their order. With a density matrix R they
become a PROJECTION-QUANTUM-HYPERLATTICE and a PROJECTION-QUANTUM-LATTICE, with
s(P) = tr(P R) and D(P, Q) = tr(P R Q), or a ROOT-TWO-QUANTUM-HYPERLATTICE and a
ROOT-TWO-QUANTUM-LATTICE when R has the root of 2 in it. TENSOR-PRODUCT makes the composite of two
systems, of their states and of their events. The postulate of the 1.6.0
roadmap.")
  (:export #:projection-structure #:projection-hyperlattice #:projection-lattice
           #:projection #:projection-index
           #:projection-quantum-hyperlattice #:projection-quantum-lattice
           #:root-two-quantum-hyperlattice #:root-two-quantum-lattice))

(defpackage #:hyperlattices
  (:use)
  (:documentation "Lattices and their multi-valued generalizations, organized by algebraic data
type. One type is under another exactly when its axioms entail the other's, for
operations that mean the same.

A HYPERLATTICE here is a join hyperlattice in the sense of Konstantinidou and
Mittas (1977): a set with a multi-valued join (a hyperoperation into the
non-empty subsets) and a single-valued meet. A SUPERLATTICE makes both
operations multi-valued, and an M-HYPERLATTICE is Morgado's structure built
from a preorder. Every LATTICE is a HYPERLATTICE, and every HYPERLATTICE is a
SUPERLATTICE. A PREORDERED-SET and a POSET have an order alone. In a
GENERALIZED-LATTICE a multi-valued join and meet agree with a partial order. A
MULTILATTICE is one with the nearest bounds, an ORDERED-SUPERLATTICE one that is
a SUPERLATTICE, and a STRONG-HYPERLATTICE one that is a HYPERLATTICE. A
PROBABILISTIC-LATTICE is a LATTICE with an L-probability function, and a
PROBABILISTIC-HYPERLATTICE a bounded STRONG-HYPERLATTICE with a probability; every
PROBABILISTIC-LATTICE is a PROBABILISTIC-HYPERLATTICE. A
QUANTUM-MEASURE-HYPERLATTICE is a bounded HYPERLATTICE with a quantum measure,
which need not be monotone, so it is not a probabilistic type; a
DECOHERENCE-HYPERLATTICE adds a decoherence functional to one. An
ORTHOLATTICE is a LATTICE with an orthocomplement, an ORTHOMODULAR-LATTICE one
that satisfies the orthomodular law, and a QUANTUM-LATTICE an
ORTHOMODULAR-LATTICE with a state; a DECOHERENCE-QUANTUM-LATTICE takes its
state from a decoherence functional that is additive on orthogonal elements.
An ORTHOMODULAR-HYPERLATTICE is a STRONG-HYPERLATTICE whose meet gives an
orthomodular lattice, a QUANTUM-HYPERLATTICE one with a state of that lattice,
and a DECOHERENCE-QUANTUM-HYPERLATTICE one with a decoherence functional;
every ORTHOMODULAR-LATTICE, QUANTUM-LATTICE and DECOHERENCE-QUANTUM-LATTICE is
one of these with a single-valued join.

A type may be infinite, and a FINITE-HYPERSTRUCTURE is one whose elements can be
listed. A PROJECTION-HYPERLATTICE holds all projections on a finite-dimensional
complex space, with the superposition join. It is an ORTHOMODULAR-HYPERLATTICE, and a
PROJECTION-LATTICE, the same projections with the span for a single-valued join, is an
ORTHOMODULAR-LATTICE. They compute an operation when it is asked for, and keep a
PROJECTION as a TENSOR-TRAIN. A LINEAR-MAP acts on their elements and states with
TRANSFORM. A PROJECTION-INDEX stores projections under unique keys. A
PROJECTION-QUANTUM-HYPERLATTICE and a PROJECTION-QUANTUM-LATTICE have a density
matrix, which gives them a state and a decoherence functional. TENSOR-PRODUCT
makes the composite of two systems, whose events include the entangled ones.

This package exports every public symbol of HYPERLATTICES/GENERIC-INTERFACE,
HYPERLATTICES/CONDITIONS and the type packages. No global nicknames are
defined. Use a package-local nickname if you want a short prefix, e.g.
(:local-nicknames (#:hl #:hyperlattices)).")
  (:import-from #:hyperlattices/generic-interface
                #:exact-conjugate #:exact-difference #:exact-equal-p #:exact-float #:exact-floor
                #:exact-less-p #:exact-product #:exact-quotient #:exact-rational-part
                #:exact-root-part #:exact-sign #:exact-sum
                #:linear-map-terms #:make-linear-map #:place-linear-map #:transform
                #:transform-basis #:transform-in-turn #:draw-values #:unitary-factor
                #:axiom-violations #:boolean-p #:bottom #:bounded-p #:cardinality
                #:check-axioms #:complemented-p #:complements #:congruence-p #:covers
                #:direct-product #:distributive-p #:element-p #:elements #:filter-p
                #:height #:height-probability #:heyting-implication #:heyting-p
                #:homomorphism-p #:hyper-valuation-p #:ideal-p #:isomorphic-p
                #:isomorphism #:join #:join-leq #:join-set #:join-sets
                #:konstantinidou-mittas-p #:l-probabilistic-p #:leq #:longest-chain #:lt
                #:make-probabilistic-hyperlattice #:make-probabilistic-lattice
                #:maximum-antichain #:meet #:meet-set #:meet-sets #:modular-p
                #:prime-ideal-p #:principal-filter #:principal-ideal #:print-tables
                #:probabilities #:probability #:probability-reading
                #:probability-valuation-p #:pseudocomplement #:pseudocomplemented-p
                #:refutation-join #:refutation-lattice #:regular-elements #:regular-p
                #:s-distributive-p #:stone-p #:strong-p #:structure-axioms
                #:subhyperlattice-p #:top #:uniquely-complemented-p #:upset-hyperlattice
                #:valid-p #:width
                #:decoherence #:decoherence-functional-p #:interference
                #:make-decoherence-hyperlattice #:make-quantum-measure-hyperlattice
                #:measure-reading #:quantum-measure #:quantum-measure-p #:quantum-measures
                #:strongly-positive-p
                #:blocks #:commutes-p #:make-ortholattice #:make-orthomodular-lattice
                #:orthocomplement #:orthocomplementations #:orthogonal-p #:orthomodular-p
                #:born-lattice #:conditional-quasiprobability #:estimate-state #:find-state
                #:make-decoherence-quantum-lattice #:make-quantum-lattice #:mix-states
                #:representing-density-matrix #:state-p
                #:make-decoherence-quantum-hyperlattice #:make-orthomodular-hyperlattice
                #:make-quantum-hyperlattice #:meet-lattice #:superposition-hyperlattice
                #:equal-elements-p #:in-join-p
                #:append-bases #:basis-equal-p #:basis-size #:canonical-form #:combine-basis
                #:cut-sizes #:decode-basis #:encode-basis #:encode-product
                #:factor-dimensions #:inner-products #:read-basis #:tensor-basis #:write-basis
                #:associativity-witness #:element-key #:index-structure
                #:make-projection-hyperlattice #:make-projection-index #:make-projection-lattice
                #:product-vector #:projection-basis #:projection-matrix #:projection-onto
                #:projection-rank #:read-element #:store-element #:stored-element
                #:stored-position #:superpose #:write-element
                #:conditional-state #:density-matrix #:equal-states-p
                #:make-projection-quantum-hyperlattice #:purity #:state-support
                #:reduced-state #:schmidt-ranks #:split-basis #:tensor-product)
  (:import-from #:hyperlattices/conditions
                #:axiom-violation #:axiom-violation-axiom #:axiom-violation-structure
                #:axiom-violation-witnesses #:hyperlattice-error #:infinite-join #:not-an-element
                #:not-an-element-object #:not-enumerable #:not-single-valued)
  (:import-from #:hyperlattices/hyperstructure
                #:hyperstructure)
  (:import-from #:hyperlattices/finite-hyperstructure
                #:axiom-description #:finite-hyperstructure #:operation-from-table)
  (:import-from #:hyperlattices/preordered-set
                #:make-preordered-set #:preordered-set)
  (:import-from #:hyperlattices/poset
                #:make-poset #:poset)
  (:import-from #:hyperlattices/generalized-lattice
                #:generalized-lattice #:make-generalized-lattice)
  (:import-from #:hyperlattices/multilattice
                #:make-multilattice #:multilattice)
  (:import-from #:hyperlattices/superlattice
                #:make-superlattice #:superlattice)
  (:import-from #:hyperlattices/ordered-superlattice
                #:ordered-superlattice)
  (:import-from #:hyperlattices/hyperlattice
                #:hyperlattice #:lashkenari-davvaz-hyperlattice #:make-hyperlattice)
  (:import-from #:hyperlattices/strong-hyperlattice
                #:strong-hyperlattice)
  (:import-from #:hyperlattices/lattice
                #:boolean-lattice #:chain-lattice #:diamond-lattice #:lattice
                #:lattice-from-order #:make-lattice #:pentagon-lattice)
  (:import-from #:hyperlattices/m-hyperlattice
                #:m-hyperlattice #:make-m-hyperlattice)
  (:import-from #:hyperlattices/probabilistic-hyperlattice
                #:probabilistic-hyperlattice)
  (:import-from #:hyperlattices/probabilistic-lattice
                #:probabilistic-lattice)
  (:import-from #:hyperlattices/quantum-measure
                #:decoherence-hyperlattice #:decoherence-lattice
                #:quantum-measure-hyperlattice #:quantum-measure-lattice
                #:strong-decoherence-hyperlattice #:strong-quantum-measure-hyperlattice)
  (:import-from #:hyperlattices/orthomodular-hyperlattice
                #:orthomodular-hyperlattice)
  (:import-from #:hyperlattices/ortholattice
                #:horizontal-lattice #:ortholattice #:orthomodular-lattice #:pasted-lattice)
  (:import-from #:hyperlattices/quantum-hyperlattice
                #:decoherence-quantum-hyperlattice #:quantum-hyperlattice)
  (:import-from #:hyperlattices/quantum-lattice
                #:decoherence-quantum-lattice #:quantum-lattice)
  (:import-from #:hyperlattices/root-two
                #:make-root-two-number #:root-two-number)
  (:import-from #:hyperlattices/linear-map #:linear-map #:root-two-map)
  (:import-from #:hyperlattices/tensor-train
                #:tensor-train)
  (:import-from #:hyperlattices/flat-basis
                #:flat-basis)
  (:import-from #:hyperlattices/projection-hyperlattice
                #:projection #:projection-hyperlattice #:projection-index #:projection-lattice
                #:projection-quantum-hyperlattice #:projection-quantum-lattice
                #:projection-structure #:root-two-quantum-hyperlattice #:root-two-quantum-lattice)
  (:export #:axiom-description #:axiom-violation #:axiom-violation-axiom
           #:axiom-violation-structure #:axiom-violation-witnesses #:axiom-violations
           #:boolean-lattice #:boolean-p #:bottom #:bounded-p #:cardinality
           #:chain-lattice #:check-axioms #:complemented-p #:complements #:congruence-p
           #:covers #:diamond-lattice #:direct-product #:distributive-p #:element-p
           #:elements #:filter-p #:finite-hyperstructure #:height #:height-probability
           #:heyting-implication #:heyting-p #:homomorphism-p #:hyper-valuation-p
           #:hyperstructure #:preordered-set #:make-preordered-set #:poset #:make-poset
           #:generalized-lattice #:make-generalized-lattice #:multilattice #:make-multilattice
           #:ordered-superlattice #:strong-hyperlattice #:strong-quantum-measure-hyperlattice
           #:strong-decoherence-hyperlattice
           #:hyperlattice #:hyperlattice-error #:ideal-p #:isomorphic-p #:isomorphism
           #:join #:join-leq #:join-set #:join-sets #:konstantinidou-mittas-p
           #:l-probabilistic-p #:lashkenari-davvaz-hyperlattice #:lattice
           #:lattice-from-order #:leq #:longest-chain #:lt #:m-hyperlattice
           #:make-hyperlattice #:make-lattice #:make-m-hyperlattice
           #:make-probabilistic-hyperlattice #:make-probabilistic-lattice
           #:make-superlattice #:maximum-antichain #:meet #:meet-set #:meet-sets
           #:modular-p #:not-an-element #:not-an-element-object #:not-enumerable #:not-single-valued
           #:operation-from-table #:pentagon-lattice #:prime-ideal-p #:principal-filter
           #:principal-ideal #:print-tables #:probabilistic-hyperlattice
           #:probabilistic-lattice #:probabilities #:probability #:probability-reading
           #:probability-valuation-p #:pseudocomplement #:pseudocomplemented-p
           #:refutation-join #:refutation-lattice #:regular-elements #:regular-p
           #:s-distributive-p #:stone-p #:strong-p #:structure-axioms #:subhyperlattice-p
           #:superlattice #:top #:uniquely-complemented-p #:upset-hyperlattice #:valid-p
           #:width
           #:decoherence #:decoherence-functional-p #:decoherence-hyperlattice
           #:decoherence-lattice #:interference #:make-decoherence-hyperlattice
           #:make-quantum-measure-hyperlattice #:measure-reading #:quantum-measure
           #:quantum-measure-hyperlattice #:quantum-measure-lattice #:quantum-measure-p
           #:quantum-measures #:strongly-positive-p
           #:blocks #:born-lattice #:commutes-p #:conditional-quasiprobability
           #:decoherence-quantum-lattice #:estimate-state #:find-state
           #:horizontal-lattice #:make-decoherence-quantum-lattice #:make-ortholattice
           #:make-orthomodular-lattice #:make-quantum-lattice #:mix-states
           #:orthocomplement #:orthocomplementations #:ortholattice #:orthogonal-p
           #:orthomodular-lattice #:orthomodular-p #:pasted-lattice #:quantum-lattice
           #:representing-density-matrix #:state-p
           #:decoherence-quantum-hyperlattice #:make-decoherence-quantum-hyperlattice
           #:make-orthomodular-hyperlattice #:make-quantum-hyperlattice #:meet-lattice
           #:orthomodular-hyperlattice #:quantum-hyperlattice
           #:superposition-hyperlattice
           #:append-bases #:associativity-witness #:basis-equal-p #:basis-size
           #:canonical-form #:combine-basis #:cut-sizes #:decode-basis #:element-key
           #:encode-basis #:encode-product #:equal-elements-p #:factor-dimensions
           #:flat-basis #:in-join-p #:index-structure #:infinite-join #:inner-products
           #:make-projection-hyperlattice #:make-projection-index #:make-projection-lattice
           #:product-vector #:projection #:projection-basis #:projection-hyperlattice
           #:projection-index #:projection-lattice #:projection-matrix #:projection-onto
           #:projection-rank #:read-basis #:read-element #:store-element #:stored-element
           #:stored-position #:superpose #:tensor-basis #:tensor-train #:write-basis
           #:write-element
           #:conditional-state #:density-matrix #:equal-states-p
           #:make-projection-quantum-hyperlattice #:projection-quantum-hyperlattice
           #:projection-quantum-lattice #:projection-structure #:purity #:state-support
           #:reduced-state #:schmidt-ranks #:split-basis #:tensor-product
           #:exact-conjugate #:exact-difference #:exact-equal-p #:exact-float #:exact-floor
           #:exact-less-p #:exact-product #:exact-quotient #:exact-rational-part #:exact-root-part
           #:exact-sign #:exact-sum #:make-root-two-number #:root-two-map #:root-two-number
           #:root-two-quantum-hyperlattice #:root-two-quantum-lattice
           #:linear-map #:linear-map-terms #:make-linear-map #:place-linear-map #:transform
           #:transform-basis #:transform-in-turn #:draw-values #:unitary-factor))
