;;;; package.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(defpackage #:hyperlattices
  (:use #:common-lisp)
  (:documentation
   "Finite lattices and their multi-valued generalizations.

A HYPERLATTICE here is a join hyperlattice in the sense of Konstantinidou and
Mittas (1977): a set with a multi-valued join (a hyperoperation into the
non-empty subsets) and a single-valued meet. A SUPERLATTICE makes both
operations multi-valued, and an M-HYPERLATTICE is Morgado's structure built
from a preorder. Every LATTICE is a HYPERLATTICE, and every HYPERLATTICE is a
SUPERLATTICE; the class hierarchy follows that inclusion.

No global nicknames are defined. Use a package-local nickname if you want a
short prefix, e.g. (:local-nicknames (#:hl #:hyperlattices)).")
  (:export
   ;; Conditions
   #:hyperlattice-error
   #:axiom-violation
   #:axiom-violation-axiom
   #:axiom-violation-witnesses
   #:axiom-violation-structure
   #:not-an-element
   #:not-an-element-object
   #:not-single-valued
   ;; Classes
   #:finite-hyperstructure
   #:superlattice
   #:hyperlattice
   #:lattice
   #:m-hyperlattice
   ;; Constructors
   #:make-lattice
   #:make-hyperlattice
   #:make-superlattice
   #:make-m-hyperlattice
   #:lattice-from-order
   #:upset-hyperlattice
   #:direct-product
   #:operation-from-table
   ;; Carrier
   #:elements
   #:cardinality
   #:element-p
   ;; Operations
   #:join-set
   #:meet-set
   #:join
   #:meet
   #:join-sets
   #:meet-sets
   ;; Axioms
   #:structure-axioms
   #:axiom-description
   #:axiom-violations
   #:valid-p
   #:check-axioms
   #:strong-p
   #:konstantinidou-mittas-p
   ;; Order
   #:leq
   #:lt
   #:join-leq
   #:covers
   #:bottom
   #:top
   #:bounded-p
   #:principal-ideal
   #:principal-filter
   #:longest-chain
   #:height
   #:maximum-antichain
   #:width
   ;; Properties
   #:complements
   #:complemented-p
   #:distributive-p
   #:s-distributive-p
   #:subhyperlattice-p
   #:ideal-p
   #:filter-p
   #:prime-ideal-p
   #:congruence-p
   ;; Morphisms
   #:homomorphism-p
   #:isomorphism
   #:isomorphic-p
   ;; Display
   #:print-tables
   ;; Examples
   #:chain-lattice
   #:boolean-lattice
   #:diamond-lattice
   #:pentagon-lattice
   #:lashkenari-davvaz-hyperlattice))
