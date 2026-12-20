;;;; probability/package.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(defpackage #:hyperlattices/probability
  (:use #:common-lisp #:hyperlattices)
  ;; Internals of HYPERLATTICES that this system builds on.  Both systems
  ;; ship together and share one version, so these stay in step.
  (:import-from #:hyperlattices
                #:define-axiom #:fail #:required-axioms
                #:hl-error #:proper-list-p
                #:elements-vector #:index-table #:carrier-test #:extra-axioms
                #:join-table #:meet-table #:%ref #:%leq #:%lt
                #:element-index #:index-element #:singleton-index)
  (:documentation
   "Probabilistic lattices in the sense of Narens, and the lattice properties
they rest on: modularity, unique complementation, pseudocomplements, Heyting
implication, the refutation lattice of regular elements and Stone lattices.

A PROBABILISTIC-LATTICE is a finite lattice with an L-probability function
(L. Narens, Probabilistic Lattices, World Scientific 2015, Def. 4.8): a map P
into the rationals with P(0) = 0, P(1) = 1, x < y implies P(x) < P(y), and
P(x join y) + P(x meet y) = P(x) + P(y) for all x and y. Probabilities are
Common Lisp rationals, so every axiom check is exact.

This package belongs to the system HYPERLATTICES/PROBABILITY and leaves the
HYPERLATTICES package and its API unchanged. No global nicknames are defined.")
  (:export
   ;; Lattice properties
   #:modular-p
   #:boolean-p
   #:uniquely-complemented-p
   #:pseudocomplement
   #:pseudocomplemented-p
   #:heyting-implication
   #:heyting-p
   #:regular-p
   #:regular-elements
   #:refutation-join
   #:refutation-lattice
   #:stone-p
   ;; Probabilistic lattices
   #:probabilistic-lattice
   #:make-probabilistic-lattice
   #:probability
   #:probabilities
   #:probability-valuation-p
   #:height-probability
   #:l-probabilistic-p))
