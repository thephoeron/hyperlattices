;;;; ordered-superlattice.lisp -- superlattices whose operations give one partial order

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; Source: J. Jakubik, "On strong superlattices", Math. Slovaca 44 (1994)
;;;; 131-138, Definition 1.1, whose six axioms are those of a SUPERLATTICE and
;;;; the axiom :ORDER.

(in-package #:hyperlattices/ordered-superlattice)

(defclass ordered-superlattice (generalized-lattice superlattice) ()
  (:documentation "A superlattice in which x <= y, y in x join y, and x in x meet y say the same,
and <= is a partial order: the superlattice of the literature (Jakubik, 1994,
Definition 1.1). MAKE-SUPERLATTICE makes one unless told otherwise."))

(defmethod direct-product ((first ordered-superlattice) (second ordered-superlattice)
                           &key (check t))
  "The order of the product is given by both operations too."
  (%direct-product 'ordered-superlattice first second check))
