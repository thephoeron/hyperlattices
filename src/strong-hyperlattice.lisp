;;;; strong-hyperlattice.lisp -- hyperlattices whose join agrees with their order

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; Source: S. Rasouli, B. Davvaz, "Lattices derived from hyperlattices", Comm.
;;;; Algebra 38 (2010) 2720-2737. A hyperlattice is strong exactly when it is an
;;;; ordered superlattice (P2 of ROADMAP.md).

(in-package #:hyperlattices/strong-hyperlattice)

(defclass strong-hyperlattice (hyperlattice ordered-superlattice) ()
  (:documentation "A HYPERLATTICE in which y is in x join y only when x <= y. MAKE-HYPERLATTICE
makes one unless told otherwise."))

(defmethod required-axioms append ((structure strong-hyperlattice))
  "In a hyperlattice :STRONG gives :ORDER, and is asked first, since it names
what is wrong with the join."
  '(:strong :order))

(defmethod direct-product ((first strong-hyperlattice) (second strong-hyperlattice)
                           &key (check t))
  "A join of pairs is strong when it is in both places."
  (%direct-product 'strong-hyperlattice first second check))
