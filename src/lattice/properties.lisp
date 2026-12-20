;;;; lattice/properties.lisp -- modularity, complements,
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
;;;; Every method here is specialized on LATTICE (single-valued join and meet) and
;;;; works on the index tables. Predicates that can fail return a second
;;;; value: the witnesses.

(in-package #:hyperlattices/lattice)

;;; Modularity and complements

(defmethod modular-p ((lattice lattice))
  (let ((n (%cardinality lattice)))
    (dotimes (x n (values t nil))
      (dotimes (z n)
        (when (%leq lattice x z)
          (dotimes (y n)
            (unless (= (%join lattice x (%meet lattice y z))
                       (%meet lattice (%join lattice x y) z))
              (return-from modular-p (values nil (%index-elements lattice x y z))))))))))

(defmethod boolean-p ((lattice lattice))
  (if (and (distributive-p lattice) (complemented-p lattice)) t nil))

(defmethod uniquely-complemented-p ((lattice lattice))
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

(defmethod pseudocomplement ((lattice lattice) x)
  (index-element lattice (%pseudocomplement* lattice (element-index lattice x))))

(defmethod pseudocomplemented-p ((lattice lattice))
  (dotimes (i (%cardinality lattice) (values t nil))
    (unless (%pseudocomplement lattice i)
      (return (values nil (index-element lattice i))))))

;;; Heyting implication

(defun %implication (lattice i j)
  (%greatest lattice (lambda (k) (%leq lattice (%meet lattice i k) j))))

(defmethod heyting-implication ((lattice lattice) x y)
  (let* ((i (element-index lattice x))
         (j (element-index lattice y))
         (k (%implication lattice i j)))
    (unless k
      (hl-error "~S -> ~S does not exist in ~S: the elements z with ~S meet z <= ~S ~
                 have no greatest one."
                x y lattice x y))
    (index-element lattice k)))

(defmethod heyting-p ((lattice lattice))
  (let ((n (%cardinality lattice)))
    (dotimes (i n (values t nil))
      (dotimes (j n)
        (unless (%implication lattice i j)
          (return-from heyting-p (values nil (%index-elements lattice i j))))))))

;;; Regular elements and the refutation lattice

(defun %regular-p (lattice i)
  (= i (%pseudocomplement* lattice (%pseudocomplement* lattice i))))

(defmethod regular-p ((lattice lattice) x)
  (%regular-p lattice (element-index lattice x)))

(defun %pseudocomplements (lattice)
  "Simple vector of the index of each element's pseudocomplement. Signals a
HYPERLATTICE-ERROR when an element has none."
  (let* ((n (%cardinality lattice))
         (pc (make-array n)))
    (dotimes (i n pc)
      (setf (svref pc i) (%pseudocomplement* lattice i)))))

(defun %regular-indices (lattice pc)
  (loop for i below (%cardinality lattice)
        when (= i (svref pc (svref pc i))) collect i))

(defmethod regular-elements ((lattice lattice))
  (mapcar (lambda (i) (index-element lattice i))
          (%regular-indices lattice (%pseudocomplements lattice))))

(defmethod refutation-join ((lattice lattice) x y)
  (let ((i (element-index lattice x))
        (j (element-index lattice y)))
    (dolist (k (list i j))
      (unless (%regular-p lattice k)
        (hl-error "~S is not a regular element of ~S, so the refutation join is undefined."
                  (index-element lattice k) lattice)))
    (index-element lattice (%pseudocomplement* lattice
                                               (%pseudocomplement* lattice (%join lattice i j))))))

(defmethod refutation-lattice ((lattice lattice) &key (check t))
  (let ((pc (%pseudocomplements lattice)))
    (make-lattice (mapcar (lambda (i) (index-element lattice i)) (%regular-indices lattice pc))
                  (lambda (a b)
                    (let ((j (%join lattice (element-index lattice a) (element-index lattice b))))
                      (index-element lattice (svref pc (svref pc j)))))
                  (lambda (a b) (meet lattice a b))
                  :test (carrier-test lattice)
                  :check check)))

(defmethod stone-p ((lattice lattice))
  (let* ((pc (%pseudocomplements lattice))
         (regular (%regular-indices lattice pc)))
    (dolist (i regular (values t nil))
      (dolist (j regular)
        (let ((k (%join lattice i j)))
          (unless (= k (svref pc (svref pc k)))
            (return-from stone-p (values nil (%index-elements lattice i j)))))))))
