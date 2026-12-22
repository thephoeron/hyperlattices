;;;; orthomodular-hyperlattice.lisp -- strong hyperlattices whose meet gives an orthomodular lattice

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; The postulate of milestone 1.5.0 of ROADMAP.md. The meet of a finite
;;;; hyperlattice with a unit gives a lattice L. Its join is written x u y
;;;; here, and the hyperjoin, a set, x v y. An orthomodular hyperlattice is
;;;; strong (y is in x v y only when x <= y), L has an orthocomplement x' that
;;;; makes it orthomodular, and x u y is in x v y whenever x <= y'.
;;;;
;;;; The axioms of the orthocomplement and the orthomodular law are those of
;;;; an ORTHOMODULAR-LATTICE, registered in ortholattice.lisp. Here they speak
;;;; of L, so the joins in them are joins of L.
;;;;
;;;; Sources for the superposition join:
;;;;   T. Nakano, "Rings and partly ordered systems", Math. Z. 99 (1967)
;;;;     355-376: not read, cited through the next paper.
;;;;   N. Cangiotti, A. Linzi, E. Talotti, "L-mosaics and orthomodular
;;;;     lattices", Ital. J. Pure Appl. Math. 54 (2025) 39-55, arXiv
;;;;     2501.14793v1: Def. 3.1 (p. 45), and Fact 4.4 (p. 51), that it is
;;;;     associative exactly when the lattice is modular.

(in-package #:hyperlattices/orthomodular-hyperlattice)

;;; The class

(defclass orthomodular-hyperlattice (strong-hyperlattice)
  ()
  (:documentation "A finite strong hyperlattice whose meet gives an orthomodular lattice L with
the orthocomplement x', and in which x v y holds the join of x and y in L
whenever x <= y'. Make instances with MAKE-ORTHOMODULAR-HYPERLATTICE,
UPSET-HYPERLATTICE or SUPERPOSITION-HYPERLATTICE."))

(defmethod required-axioms append ((structure orthomodular-hyperlattice))
  "An orthomodular hyperlattice adds a zero and a unit, the axioms of an orthomodular lattice, asked
of the lattice of its meet, and that joins of orthogonal elements hold their join
in that lattice, to those of a strong hyperlattice."
  '(:bounded :orthocomplement-involution :orthocomplement-order-reversing :orthocomplement-complement
    :orthomodular :orthogonal-join))

;;; Index-level helpers, shared with the ortholattices

(declaim (inline %perp %orthogonal))

(defun %perp (structure i)
  "Index of the orthocomplement of the element with index I."
  (svref (orthocomplement-vector structure) i))

(defun %orthogonal (structure i j)
  "True when the element with index I is at or below the orthocomplement of
the one with index J."
  (%leq structure i (%perp structure j)))

;;; The lattice of the meet

(defun %least-upper-bounds (structure)
  "The join operation of the lattice whose order is the meet order of STRUCTURE,
for a structure made without a check whose meet gives no partial order. The
upper bounds of i and j are the elements above both, and their least element,
when there is one, is the element that has exactly those above it."
  (let* ((above (%upper-rows structure))
         (n (length above))
         (least (make-hash-table)))
    (dotimes (i n)
      (setf (gethash (svref above i) least) i))
    (%store-elements n (lambda (i j)
                         (or (gethash (logand (svref above i) (svref above j)) least)
                             (%no-least-upper-bound structure i j))))))

(defun %no-least-upper-bound (structure i j)
  "Signal HYPERLATTICE-ERROR for the elements of STRUCTURE with indices I and J."
  (hl-error "~S and ~S have no least upper bound in the order of the meet of ~S."
            (index-element structure i) (index-element structure j) structure))

(defgeneric lattice-join-operation (structure)
  (:documentation "The join operation of the lattice of the meet of STRUCTURE."))

(defmethod lattice-join-operation ((structure orthomodular-hyperlattice))
  "The least upper bounds in the order, which must all exist."
  (let ((order (encoded-order (encoding structure))))
    (if (typep order 'relation-rows)
        (or (row-joins order)
            (setf (row-joins order) (%least-upper-bounds structure)))
        (let ((missing (missing-bound (order-joins order))))
          (when missing
            (apply #'%no-least-upper-bound structure missing))
          (order-joins order)))))

(defmethod lattice-join-operation ((structure lattice))
  "A lattice is the lattice of its own meet."
  (join-operation structure))

(defun %lattice-join (structure i j)
  "Index of the join, in the lattice of the meet of STRUCTURE, of the elements
with indices I and J."
  (operation-index (lattice-join-operation structure) i j))

(defun %rejoin (class structure joins &rest initargs)
  "An instance of CLASS like STRUCTURE but with the operation JOINS for its join,
and with INITARGS. It has no extra axioms unless INITARGS name them."
  (apply #'make-instance class
         :encoding (%changed-encoding (encoding structure) :joins joins)
         initargs))

(defgeneric %with-joins (lattice joins &key extra-axioms check)
  (:documentation "The hyperlattice with the carrier, the meet and the orthocomplement of the
orthomodular LATTICE, and its state or decoherence functional when it has one,
with the operation JOINS for its join."))

(defmethod meet-lattice ((structure orthomodular-hyperlattice))
  "The orthomodular lattice L, with no state."
  (%rejoin 'hyperlattices/ortholattice:orthomodular-lattice structure
           (lattice-join-operation structure)))

;;; The axiom on joins of orthogonal elements

(defun %orthogonal-join-witness (s)
  "A pair x <= y' whose join in the lattice of the meet is not in x v y, or
NIL."
  (%pair-witness s (lambda (i j)
                     (or (not (%orthogonal s i j))
                         (operation-member-p (join-operation s) (%lattice-join s i j) i j)))))

(setf (gethash :orthogonal-join *axioms*)
      (cons "the least upper bound of x and y is in x join y when x <= y'"
            #'%orthogonal-join-witness))

;;; Construction

(defmethod make-orthomodular-hyperlattice ((hyperlattice hyperlattice) orthocomplement
                                           &key (check t))
  "Read ORTHOCOMPLEMENT, and check that HYPERLATTICE has a zero and a unit, then
make the orthomodular hyperlattice."
  (unless (bounded-p hyperlattice)
    (hl-error "~S has no ~:[zero~;unit~], so its meet gives no lattice."
              hyperlattice (nth-value 1 (bottom hyperlattice))))
  (%derive 'orthomodular-hyperlattice hyperlattice
           (list :orthocomplements (%orthocomplement-vector hyperlattice orthocomplement))
           :check check))

(defmethod make-orthomodular-hyperlattice ((lattice lattice) orthocomplement &key (check t))
  "A lattice makes an ORTHOMODULAR-LATTICE."
  (make-orthomodular-lattice lattice orthocomplement :check check))

;;; Operations

(defmethod orthocomplement ((structure orthomodular-hyperlattice) x)
  "X', from the orthocomplement vector."
  (index-element structure (%perp structure (element-index structure x))))

(defmethod orthogonal-p ((structure orthomodular-hyperlattice) x y)
  "Check X <= Y' on the indices."
  (%orthogonal structure (element-index structure x) (element-index structure y)))

(defmethod commutes-p ((structure orthomodular-hyperlattice) x y)
  "Ask the lattice of the meet."
  (commutes-p (meet-lattice structure) x y))

;;; The superposition join

(defun %superposition-joins (lattice)
  "The operation { z : x u z = y u z = x u y } on LATTICE."
  (let ((n (%cardinality lattice)))
    (%rule-or-stored lattice #'superposition-operation
                     (lambda (i j)
                       (let ((k (%join lattice i j)))
                         (loop for z below n
                               when (and (eql k (%join lattice i z)) (eql k (%join lattice j z)))
                                 sum (bit-singleton z)))))))

(defun %check-modular (lattice)
  "Signal HYPERLATTICE-ERROR unless LATTICE is modular."
  (multiple-value-bind (modular witnesses) (modular-p lattice)
    (unless modular
      (hl-error "~S is not modular (x, y, z = ~{~S~^, ~}), so its superposition join is not associative (Nakano, 1967)."
                lattice witnesses))))

(defmethod superposition-hyperlattice ((lattice lattice) &key (check t))
  "Check that LATTICE is modular, then make a STRONG-HYPERLATTICE."
  (%check-modular lattice)
  (%derive 'strong-hyperlattice lattice
           (list :joins (%superposition-joins lattice))
           :extra-axioms '()
           :check check))

;;; Products

(defun %hyperproduct (first second lattice check)
  "LATTICE, a product of the lattices of the meets of FIRST and SECOND, with the
product of their hyperjoins."
  (%with-joins lattice (join-operation (%direct-product 'strong-hyperlattice first second nil))
               :check check))

(defmethod direct-product ((first orthomodular-hyperlattice) (second orthomodular-hyperlattice)
                           &key (check t))
  "The product of the hyperlattices, with (x . y)' = (x' . y')."
  (%hyperproduct first second
                 (direct-product (meet-lattice first) (meet-lattice second) :check nil)
                 check))
