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
;;;;   hyperlattices/finite-hyperstructure  the base type and the methods every type shares
;;;;   hyperlattices/superlattice           superlattices
;;;;   hyperlattices/hyperlattice           join hyperlattices
;;;;   hyperlattices/lattice                lattices and their properties
;;;;   hyperlattices/m-hyperlattice         Morgado hyperlattices
;;;;   hyperlattices/probabilistic-hyperlattice  bounded hyperlattices with a probability
;;;;   hyperlattices/probabilistic-lattice  lattices with an L-probability
;;;;   hyperlattices                        all of the above
;;;;
;;;; HYPERLATTICES/INTERNALS names the helpers the type packages share. It is
;;;; not part of the API.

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
   #:make-probabilistic-hyperlattice #:hyper-valuation-p #:probability-reading))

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
   #:not-single-valued))

(defpackage #:hyperlattices/internals
  (:use #:common-lisp)
  (:documentation "Helpers shared by the type packages of HYPERLATTICES. Not part of the API.")
  (:export
   ;; Conditions
   #:hl-error #:simple-hyperlattice-error
   ;; Bitsets
   #:bit-singleton #:singleton-bitset-p #:singleton-index #:bitset-subset-p #:do-bits
   ;; Structures
   #:elements-vector #:index-table #:carrier-test #:join-table #:meet-table #:extra-axioms
   #:%cardinality #:%ref #:element-index #:index-element #:bitset-elements #:elements-bitset
   #:proper-list-p #:*carrier-tests* #:%carrier #:%fill-table #:%make
   #:%extend #:%op #:%single #:%leq #:%lt
   #:%join #:%meet #:%zero #:%unit #:%index-elements #:%greatest #:%direct-product
   ;; Axioms
   #:*axioms* #:define-axiom #:fail #:required-axioms
   ;; Orders and tables
   #:%relation-rows #:%transpose-rows #:%check-partial-order
   ;; The generic interface
   #:*generic-signatures*
   ;; Probabilities
   #:probability-vector #:%probability-vector))

(defpackage #:hyperlattices/finite-hyperstructure
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/conditions
        #:hyperlattices/internals)
  (:documentation "FINITE-HYPERSTRUCTURE, the type every other type of HYPERLATTICES
specializes: a finite carrier with two hyperoperations stored as tables of
bitsets. Its methods implement every generic function that applies to all
types.")
  (:export #:finite-hyperstructure #:axiom-description #:operation-from-table))

(defpackage #:hyperlattices/superlattice
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/conditions
        #:hyperlattices/internals #:hyperlattices/finite-hyperstructure)
  (:documentation "SUPERLATTICE: join and meet both hyperoperations (Mittas and
Konstantinidou, 1989).")
  (:export #:superlattice #:make-superlattice))

(defpackage #:hyperlattices/hyperlattice
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/conditions
        #:hyperlattices/internals #:hyperlattices/finite-hyperstructure
        #:hyperlattices/superlattice)
  (:documentation "HYPERLATTICE: a join hyperlattice, with a hyperoperation for join and an
ordinary meet (Konstantinidou and Mittas, 1977).")
  (:export #:hyperlattice #:make-hyperlattice #:lashkenari-davvaz-hyperlattice))

(defpackage #:hyperlattices/lattice
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/conditions
        #:hyperlattices/internals #:hyperlattices/finite-hyperstructure
        #:hyperlattices/superlattice #:hyperlattices/hyperlattice)
  (:documentation "LATTICE: join and meet both single-valued. Its methods add the lattice
properties: modularity, unique complementation, pseudocomplements, Heyting
implication, the refutation lattice and Stone lattices.")
  (:export #:lattice #:make-lattice #:lattice-from-order
           #:chain-lattice #:boolean-lattice #:diamond-lattice #:pentagon-lattice))

(defpackage #:hyperlattices/m-hyperlattice
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/conditions
        #:hyperlattices/internals #:hyperlattices/finite-hyperstructure)
  (:documentation "M-HYPERLATTICE: Morgado's hyperlattice of a preorder.")
  (:export #:m-hyperlattice #:make-m-hyperlattice))

(defpackage #:hyperlattices/probabilistic-hyperlattice
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/conditions
        #:hyperlattices/internals #:hyperlattices/finite-hyperstructure
        #:hyperlattices/hyperlattice #:hyperlattices/lattice)
  (:documentation "PROBABILISTIC-HYPERLATTICE: a finite bounded join hyperlattice with a
probability P into the rationals, ordered by its meet, with P(0) = 0,
P(1) = 1, x < y implies P(x) < P(y), and a hyper-valuation law that says
which elements of x join y it speaks of: the least value of P on x join y
(reading :LEAST), every value (:EVERY), or a bound on every value (:BOUND).
The postulate of the 1.2.0 roadmap.")
  (:export #:probabilistic-hyperlattice))

(defpackage #:hyperlattices/probabilistic-lattice
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/conditions
        #:hyperlattices/internals #:hyperlattices/finite-hyperstructure
        #:hyperlattices/lattice #:hyperlattices/probabilistic-hyperlattice)
  (:documentation "PROBABILISTIC-LATTICE: a finite lattice with an L-probability function
(L. Narens, Probabilistic Lattices, World Scientific 2015, Def. 4.8): a map P
into the rationals with P(0) = 0, P(1) = 1, x < y implies P(x) < P(y), and
P(x join y) + P(x meet y) = P(x) + P(y) for all x and y.")
  (:export #:probabilistic-lattice))

(in-package #:hyperlattices/internals)

(defmacro define-umbrella-package (name documentation &rest packages)
  "Define the package NAME, which exports every external symbol of PACKAGES."
  (let ((symbols (loop for p in packages
                       collect (cons p (let ((names '()))
                                         (do-external-symbols (s p) (push (symbol-name s) names))
                                         (sort names #'string<))))))
    `(defpackage ,name
       (:use)
       (:documentation ,documentation)
       ,@(loop for (p . names) in symbols
               collect `(:import-from ,p ,@(mapcar #'make-symbol names)))
       (:export ,@(loop for (nil . names) in symbols
                        append (mapcar #'make-symbol names))))))

(define-umbrella-package #:hyperlattices
  "Finite lattices and their multi-valued generalizations, organized by
algebraic data type.

A HYPERLATTICE here is a join hyperlattice in the sense of Konstantinidou and
Mittas (1977): a set with a multi-valued join (a hyperoperation into the
non-empty subsets) and a single-valued meet. A SUPERLATTICE makes both
operations multi-valued, and an M-HYPERLATTICE is Morgado's structure built
from a preorder. Every LATTICE is a HYPERLATTICE, and every HYPERLATTICE is a
SUPERLATTICE; the class hierarchy follows that inclusion. A
PROBABILISTIC-LATTICE is a LATTICE with an L-probability function, and a
PROBABILISTIC-HYPERLATTICE a bounded HYPERLATTICE with a probability; every
PROBABILISTIC-LATTICE is a PROBABILISTIC-HYPERLATTICE.

This package exports every public symbol of HYPERLATTICES/GENERIC-INTERFACE,
HYPERLATTICES/CONDITIONS and the type packages. No global nicknames are
defined. Use a package-local nickname if you want a short prefix, e.g.
(:local-nicknames (#:hl #:hyperlattices))."
  #:hyperlattices/generic-interface
  #:hyperlattices/conditions
  #:hyperlattices/finite-hyperstructure
  #:hyperlattices/superlattice
  #:hyperlattices/hyperlattice
  #:hyperlattices/lattice
  #:hyperlattices/m-hyperlattice
  #:hyperlattices/probabilistic-hyperlattice
  #:hyperlattices/probabilistic-lattice)
