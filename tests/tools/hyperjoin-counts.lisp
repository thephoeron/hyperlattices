;;;; tests/tools/hyperjoin-counts.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

;;;; Counts the hyperjoins that satisfy the postulate of ROADMAP.md, milestone
;;;; 1.5.0, on small lattices.  From the repository root:
;;;;   sbcl --non-interactive --no-userinit --load tests/tools/hyperjoin-counts.lisp
;;;;
;;;; For an ortholattice L, with join u, orthocomplement x' and its own meet,
;;;; it counts the ways to join the pairs x <= y' that some strong hyperjoin v
;;;; completes, those included in which x v y lacks x u y for some such pair.
;;;; Two conditions are put on the hyperjoins:
;;;;
;;;;   none     only the axioms of a strong hyperlattice;
;;;;   earlier  y is in x v (x' ^ y) whenever x <= y, the condition this
;;;;            roadmap had before 1.5.0 was planned.  On an orthomodular L it
;;;;            says that x u y is in x v y for x <= y', which is the last
;;;;            condition of the postulate, so there these are the hyperjoins
;;;;            that satisfy it.
;;;;
;;;; Where a row says "all", every automorphism of L preserves the hyperjoin.
;;;; The search is VISIT-HYPERJOINS in tests/orthomodular-hyperlattice/, which
;;;; the test suite checks on the smaller rows.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(push (uiop:getcwd) asdf:*central-registry*)
(ql:quickload "hyperlattices/test" :silent t)

(defpackage #:hyperlattices/hyperjoin-counts
  (:use #:common-lisp #:hyperlattices/ortholattice-test
        #:hyperlattices/orthomodular-hyperlattice-test)
  (:shadowing-import-from #:hyperlattices/orthomodular-hyperlattice-test #:all)
  (:import-from #:hyperlattices/probabilistic-lattice-test
                #:model-n #:model-leq #:model-join))

(in-package #:hyperlattices/hyperjoin-counts)

(defun larger-of-comparable (m i j)
  "The bit mask of the elements that absorption puts in the join of I and J: the
larger one, when they are comparable."
  (logior (if (model-leq m i j) (ash 1 j) 0)
          (if (model-leq m j i) (ash 1 i) 0)))

(defun count-hyperjoins (m group condition)
  "The number of ways to join the orthogonal pairs of the model M that a strong
hyperjoin preserved by GROUP completes under CONDITION, and the number of
those without the lattice's join in some of these joins."
  (let ((ways 0)
        (without 0))
    (flet ((visit (joins)
             (incf ways)
             (unless (loop for (x y join) in joins
                           always (logbitp (model-join m x y) join))
               (incf without))))
      (if (eq condition :none)
          (visit-hyperjoins m group #'visit :strong t :forced #'larger-of-comparable)
          (visit-hyperjoins m group #'visit :strong t)))
    (values ways without)))

(defun model-with (size automorphisms orthomodular)
  "The ortholattice model of SIZE elements with AUTOMORPHISMS of them that is
ORTHOMODULAR or not."
  (find-if (lambda (m)
             (and (= size (model-n m))
                  (eq orthomodular (and (model-orthomodular-p m) t))
                  (= automorphisms (length (automorphisms m)))))
           (small-ortholattices size)))

(let ((square (model-with 4 2 t))
      (mo2 (model-with 6 8 t))
      (mo3 (model-with 8 48 t))
      (cube (model-with 8 6 t))
      (hexagon (model-with 6 2 nil)))
  (format t "~&IMPLEMENTATION: ~A ~A~%" (lisp-implementation-type) (lisp-implementation-version))
  (format t "~&~6A ~10A ~10A ~6@A ~A~%" "L" "preserved" "condition" "ways" "without x u y")
  (loop for (name m group condition) in (list (list "2^2" square nil :none)
                                              (list "2^2" square nil :earlier)
                                              (list "MO2" mo2 nil :none)
                                              (list "MO2" mo2 nil :earlier)
                                              (list "MO2" mo2 t :none)
                                              (list "MO2" mo2 t :earlier)
                                              (list "MO3" mo3 t :none)
                                              (list "MO3" mo3 t :earlier)
                                              (list "2^3" cube t :none)
                                              (list "2^3" cube t :earlier)
                                              (list "O6" hexagon t :none)
                                              (list "O6" hexagon t :earlier))
        do (multiple-value-bind (ways without)
               (count-hyperjoins m (if group (automorphisms m) (identity-group m)) condition)
             (format t "~6A ~10A ~10A ~6D ~D~%" name (if group "all" "-") (string-downcase condition)
                     ways without)
             (finish-output))))
(uiop:quit 0)
