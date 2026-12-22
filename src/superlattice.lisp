;;;; superlattice.lisp -- superlattices: both operations multi-valued

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; Source: J. Mittas, M. Konstantinidou, "Sur une nouvelle generation de la
;;;; notion de treillis. Les supertreillis et certaines de leurs proprietes
;;;; generales", Ann. Sci. Univ. Clermont Math. 94, no. 25 (1989) 61-83.

(in-package #:hyperlattices/superlattice)

(defclass superlattice (hyperstructure) ()
  (:documentation "Join and meet are both hyperoperations, each idempotent, commutative and
associative, with absorption stated as membership (Mittas and Konstantinidou, 1989).
It need not have an order: ORDERED-SUPERLATTICE adds one."))

(defmethod required-axioms append ((structure superlattice))
  '(:join-nonempty :meet-nonempty
    :join-idempotent :meet-idempotent
    :join-commutative :meet-commutative
    :join-associative :meet-associative
    :absorption))

(defun make-superlattice (elements join meet
                          &key (test 'equal) (check t) (ordered t) extra-axioms)
  "Make an ORDERED-SUPERLATTICE on ELEMENTS, or with ORDERED NIL a SUPERLATTICE,
whose operations need not give one partial order. JOIN and MEET both return lists
of elements. See MAKE-LATTICE for TEST and CHECK."
  (%make (if ordered 'hyperlattices/ordered-superlattice:ordered-superlattice 'superlattice)
         elements join t meet t
         :test test :check check :extra-axioms extra-axioms))

(defmethod direct-product ((first superlattice) (second superlattice) &key (check t))
  (%direct-product 'superlattice first second check))
