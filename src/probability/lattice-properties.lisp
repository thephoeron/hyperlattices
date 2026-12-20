;;;; probability/lattice-properties.lisp -- modularity, complements,
;;;; pseudocomplements, Heyting implication and Stone lattices

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; Sources:
;;;;   G. Birkhoff, Lattice Theory, 3rd ed., AMS Colloquium Publications 25
;;;;     (1967): modularity, complements, pseudocomplements.
;;;;   L. Narens, Probabilistic Lattices: With Applications to Psychology,
;;;;     World Scientific (2015), sections 3.4-3.5: Thm. 3.13 (properties of
;;;;     the pseudocomplement), Def. 3.9 (the refutation lattice and its join),
;;;;     Thm. 3.16 (the refutation lattice is Boolean), Def. 3.10 (stone
;;;;     lattices). Statement 6 of Thm. 3.15 is printed with the lattice join
;;;;     where the refutation join is meant; see ROADMAP.md.
;;;;
;;;; Every function here takes a LATTICE (single-valued join and meet) and
;;;; works on the index tables. Predicates that can fail return a second
;;;; value: the witnesses.

(in-package #:hyperlattices/probability)

;;; Index-level operations on a lattice

(declaim (inline %join %meet))

(defun %join (lattice i j)
  (singleton-index (%ref (join-table lattice) (cardinality lattice) i j)))

(defun %meet (lattice i j)
  (singleton-index (%ref (meet-table lattice) (cardinality lattice) i j)))

(defun %zero (lattice)
  (element-index lattice (bottom lattice)))

(defun %unit (lattice)
  (element-index lattice (top lattice)))

(defun %elements (lattice &rest indices)
  (mapcar (lambda (i) (index-element lattice i)) indices))

(defun %greatest (lattice predicate)
  "The index of the greatest element satisfying PREDICATE (a function of an
index), or NIL when the elements satisfying it have no greatest one. The
greatest one, when there is one, is the join of them all, so it is enough to
form that join and test it."
  (let ((join nil))
    (dotimes (i (cardinality lattice))
      (when (funcall predicate i)
        (setf join (if join (%join lattice join i) i))))
    (and join (funcall predicate join) join)))

;;; Modularity and complements

(defun modular-p (lattice)
  "True when x <= z implies x join (y meet z) = (x join y) meet z for all x, y,
z. The second value is a failing triple (x y z)."
  (check-type lattice lattice)
  (let ((n (cardinality lattice)))
    (dotimes (x n (values t nil))
      (dotimes (z n)
        (when (%leq lattice x z)
          (dotimes (y n)
            (unless (= (%join lattice x (%meet lattice y z))
                       (%meet lattice (%join lattice x y) z))
              (return-from modular-p (values nil (%elements lattice x y z))))))))))

(defun boolean-p (lattice)
  "True when LATTICE is a Boolean lattice: distributive and complemented."
  (check-type lattice lattice)
  (if (and (distributive-p lattice) (complemented-p lattice)) t nil))

(defun uniquely-complemented-p (lattice)
  "True when every element of LATTICE has exactly one complement. The second
value is an element with none or with more than one."
  (check-type lattice lattice)
  (dolist (x (elements lattice) (values t nil))
    (unless (= 1 (length (complements lattice x)))
      (return (values nil x)))))

;;; Pseudocomplements

(defun %pseudocomplement (lattice i)
  "Index of the pseudocomplement of the element with index I, or NIL."
  (let ((zero (%zero lattice)))
    (%greatest lattice (lambda (j) (= zero (%meet lattice i j))))))

(defun %pseudocomplement* (lattice i)
  (or (%pseudocomplement lattice i)
      (hl-error "~S has no pseudocomplement in ~S: the elements whose meet with it ~
                 is the zero have no greatest one."
                (index-element lattice i) lattice)))

(defun pseudocomplement (lattice x)
  "The pseudocomplement x* of X: the greatest element whose meet with X is the
zero. Signals a HYPERLATTICE-ERROR when there is none."
  (check-type lattice lattice)
  (index-element lattice (%pseudocomplement* lattice (element-index lattice x))))

(defun pseudocomplemented-p (lattice)
  "True when every element of LATTICE has a pseudocomplement. The second value
is an element without one."
  (check-type lattice lattice)
  (dotimes (i (cardinality lattice) (values t nil))
    (unless (%pseudocomplement lattice i)
      (return (values nil (index-element lattice i))))))

;;; Heyting implication

(defun %implication (lattice i j)
  (%greatest lattice (lambda (k) (%leq lattice (%meet lattice i k) j))))

(defun heyting-implication (lattice x y)
  "The relative pseudocomplement x -> y: the greatest z with x meet z <= y.
Signals a HYPERLATTICE-ERROR when there is none."
  (check-type lattice lattice)
  (let* ((i (element-index lattice x))
         (j (element-index lattice y))
         (k (%implication lattice i j)))
    (unless k
      (hl-error "~S -> ~S does not exist in ~S: the elements z with ~S meet z <= ~S ~
                 have no greatest one."
                x y lattice x y))
    (index-element lattice k)))

(defun heyting-p (lattice)
  "True when x -> y exists for all x and y, so that LATTICE is a Heyting
lattice. A finite lattice is Heyting exactly when it is distributive. The
second value is a pair (x y) without an implication."
  (check-type lattice lattice)
  (let ((n (cardinality lattice)))
    (dotimes (i n (values t nil))
      (dotimes (j n)
        (unless (%implication lattice i j)
          (return-from heyting-p (values nil (%elements lattice i j))))))))

;;; Regular elements and the refutation lattice

(defun %regular-p (lattice i)
  (= i (%pseudocomplement* lattice (%pseudocomplement* lattice i))))

(defun regular-p (lattice x)
  "True when X = x**. Signals a HYPERLATTICE-ERROR when a pseudocomplement it
needs does not exist."
  (check-type lattice lattice)
  (%regular-p lattice (element-index lattice x)))

(defun %pseudocomplements (lattice)
  "Simple vector of the index of each element's pseudocomplement. Signals a
HYPERLATTICE-ERROR when an element has none."
  (let* ((n (cardinality lattice))
         (pc (make-array n)))
    (dotimes (i n pc)
      (setf (svref pc i) (%pseudocomplement* lattice i)))))

(defun %regular-indices (lattice pc)
  (loop for i below (cardinality lattice)
        when (= i (svref pc (svref pc i))) collect i))

(defun regular-elements (lattice)
  "The regular elements of LATTICE (those with x** = x), in carrier order. In a
pseudocomplemented lattice they are exactly the pseudocomplements. Signals a
HYPERLATTICE-ERROR when LATTICE is not pseudocomplemented."
  (check-type lattice lattice)
  (mapcar (lambda (i) (index-element lattice i))
          (%regular-indices lattice (%pseudocomplements lattice))))

(defun refutation-join (lattice x y)
  "The join of the refutation lattice, (x join y)**, for regular X and Y
(Narens, Def. 3.9). Signals a HYPERLATTICE-ERROR when X or Y is not regular."
  (check-type lattice lattice)
  (let ((i (element-index lattice x))
        (j (element-index lattice y)))
    (dolist (k (list i j))
      (unless (%regular-p lattice k)
        (hl-error "~S is not a regular element of ~S, so the refutation join is undefined."
                  (index-element lattice k) lattice)))
    (index-element lattice (%pseudocomplement* lattice
                                               (%pseudocomplement* lattice (%join lattice i j))))))

(defun refutation-lattice (lattice &key (check t))
  "The refutation lattice of LATTICE: its regular elements with the lattice's
meet and the refutation join (Narens, Def. 3.9). For a pseudocomplemented
distributive lattice it is Boolean, with the pseudocomplement as its
complement (Narens, Thm. 3.16). With CHECK the lattice axioms are verified."
  (check-type lattice lattice)
  (let ((pc (%pseudocomplements lattice)))
    (make-lattice (mapcar (lambda (i) (index-element lattice i)) (%regular-indices lattice pc))
                  (lambda (a b)
                    (let ((j (%join lattice (element-index lattice a) (element-index lattice b))))
                      (index-element lattice (svref pc (svref pc j)))))
                  (lambda (a b) (meet lattice a b))
                  :test (carrier-test lattice)
                  :check check)))

(defun stone-p (lattice)
  "True when the regular elements of LATTICE are closed under its join, so
that the refutation join is the lattice's own join (Narens, Def. 3.10). On
every finite distributive lattice searched this agrees with the Stone identity
x* join x** = 1. The second value is a pair of regular elements whose join is
not regular. Signals a HYPERLATTICE-ERROR when LATTICE is not
pseudocomplemented."
  (check-type lattice lattice)
  (let* ((pc (%pseudocomplements lattice))
         (regular (%regular-indices lattice pc)))
    (dolist (i regular (values t nil))
      (dolist (j regular)
        (let ((k (%join lattice i j)))
          (unless (= k (svref pc (svref pc k)))
            (return-from stone-p (values nil (%elements lattice i j)))))))))
