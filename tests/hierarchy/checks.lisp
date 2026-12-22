;;;; tests/hierarchy/checks.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/hierarchy-test)

;;; What entails what, and by which proof of ROADMAP.md

(defparameter *proved*
  '((poset preordered-set "definition")
    (ordered-hyperstructure preordered-set "definition")
    (generalized-lattice poset "definition")
    (generalized-lattice ordered-hyperstructure "definition")
    (ordered-superlattice generalized-lattice "definition")
    (multilattice generalized-lattice "P10")
    (m-hyperlattice ordered-hyperstructure "P11")
    (lattice multilattice "P12")
    (hyperlattice poset "P13")
    (strong-quantum-measure-hyperlattice/least strong-hyperlattice "definition")
    (strong-quantum-measure-hyperlattice/least quantum-measure-hyperlattice/least "definition")
    (strong-quantum-measure-hyperlattice/every quantum-measure-hyperlattice/every "definition")
    (strong-quantum-measure-hyperlattice/every
     strong-quantum-measure-hyperlattice/least "P6")
    (strong-decoherence-hyperlattice decoherence-hyperlattice "definition")
    (strong-decoherence-hyperlattice strong-quantum-measure-hyperlattice/every "definition")
    (quantum-measure-lattice strong-quantum-measure-hyperlattice/every "P1, P7")
    (decoherence-lattice strong-decoherence-hyperlattice "P1")
    (ordered-superlattice superlattice "definition")
    (hyperlattice superlattice "definition")
    (strong-hyperlattice hyperlattice "definition")
    (strong-hyperlattice ordered-superlattice "P2")
    (m-hyperlattice superlattice "P3")
    (lattice strong-hyperlattice "P1")
    (lattice m-hyperlattice "P4")
    (probabilistic-hyperlattice/bound strong-hyperlattice "P5")
    (probabilistic-hyperlattice/least probabilistic-hyperlattice/bound "P6")
    (probabilistic-hyperlattice/every probabilistic-hyperlattice/least "P6")
    (probabilistic-hyperlattice/every probabilistic-lattice "P9")
    (probabilistic-lattice lattice "definition")
    (probabilistic-lattice probabilistic-hyperlattice/every "P7")
    (quantum-measure-hyperlattice/least hyperlattice "definition")
    (quantum-measure-hyperlattice/every quantum-measure-hyperlattice/least "P6")
    (quantum-measure-lattice lattice "definition")
    (quantum-measure-lattice quantum-measure-hyperlattice/every "P7")
    (decoherence-hyperlattice quantum-measure-hyperlattice/every "definition")
    (decoherence-lattice decoherence-hyperlattice "definition")
    (decoherence-lattice quantum-measure-lattice "definition")
    (ortholattice lattice "definition")
    (orthomodular-hyperlattice strong-hyperlattice "definition")
    (orthomodular-lattice ortholattice "definition")
    (orthomodular-lattice orthomodular-hyperlattice "P8")
    (quantum-hyperlattice orthomodular-hyperlattice "definition")
    (quantum-lattice quantum-hyperlattice "P8")
    (quantum-lattice orthomodular-lattice "definition")
    (decoherence-quantum-hyperlattice quantum-hyperlattice "definition")
    (decoherence-quantum-lattice decoherence-quantum-hyperlattice "P8")
    (decoherence-quantum-lattice quantum-lattice "definition"))
  "The entailments that ROADMAP.md proves, each with the number of its proof.")

(defun proved-p (from to &optional seen)
  "True when a chain of *PROVED* leads from the type FROM to the type TO. SEEN
holds the types passed already, since equivalent types lead to each other."
  (or (eq from to)
      (loop for (a b) in *proved*
              thereis (and (eq a from) (not (member b seen))
                           (proved-p b to (cons from seen))))))

;;; The classes of the library

(defparameter *class-names*
  '((ordered-hyperstructure . nil)
    (strong-quantum-measure-hyperlattice/least . strong-quantum-measure-hyperlattice)
    (strong-quantum-measure-hyperlattice/every . strong-quantum-measure-hyperlattice)
    (probabilistic-hyperlattice/bound . probabilistic-hyperlattice)
    (probabilistic-hyperlattice/least . probabilistic-hyperlattice)
    (probabilistic-hyperlattice/every . probabilistic-hyperlattice)
    (quantum-measure-hyperlattice/least . quantum-measure-hyperlattice)
    (quantum-measure-hyperlattice/every . quantum-measure-hyperlattice))
  "The types whose class has another name. The readings of a law share one, and
ORDERED-HYPERSTRUCTURE has none.")

(defun class-of-type (type)
  "The class of the library for TYPE, or NIL."
  (let* ((entry (assoc type *class-names*))
         (name (if entry (rest entry) type)))
    (and name (find-class (find-symbol (symbol-name name) :hyperlattices)))))

(defun reading-of (type)
  "The reading in the name of TYPE, or NIL."
  (let ((slash (position #\/ (symbol-name type))))
    (and slash (intern (subseq (symbol-name type) (1+ slash)) :keyword))))

(defun class-may-miss-p (a b)
  "True when the class of A can't be under that of B although A entails B. A class
holds all readings of its law, so it can't tell them apart, and a structure that
satisfies reading :EVERY of a probability gets the class of the lattices when it
is made (P9)."
  (or (eq (class-of-type a) (class-of-type b))
      (and (eq a 'probabilistic-hyperlattice/every)
           (subtypep (class-of-type 'probabilistic-lattice) (class-of-type b)))))

(defsuite hierarchy :parent all
  :documentation "Entailments between types against proofs, counterexamples and classes.")

(deftest every-pair-of-types
    (:suite hierarchy
     :claim "Of the 870 ordered pairs of types, 246 have a proof that the first entails the second and no counterexample, and 624 have a counterexample and no proof. One class is under another exactly when its type entails the other's")
  (let* ((names (mapcar #'first *types*))
         (types (mapcar #'types-of *samples*))
         (entailed 0)
         (refuted 0)
         (wrong '()))
    (dolist (a names)
      (dolist (b names)
        (unless (eq a b)
          (let ((proof (proved-p a b))
                (counterexample (some (lambda (known) (and (member a known) (not (member b known))))
                                      types))
                (class-a (class-of-type a))
                (class-b (class-of-type b)))
            (when proof (incf entailed))
            (when counterexample (incf refuted))
            (unless (if proof (not counterexample) counterexample)
              (push (list a b (if proof :wrong-proof :open)) wrong))
            (when (and class-a class-b (not (eq class-a class-b)))
              (let ((under (and (subtypep class-a class-b) t)))
                (cond ((and proof (not under) (not (class-may-miss-p a b)))
                       (push (list a b :missing-subclass) wrong))
                      ;; A subclass is false only when no reading of A entails B.
                      ((and under (not proof)
                            (notany (lambda (other) (and (eq class-b (class-of-type other))
                                                         (proved-p a other)))
                                    names))
                       (push (list a b :false-subclass) wrong)))))))))
    (expect-equal '() wrong)
    (expect-equal '(246 624) (list entailed refuted))))

;;; The constructors on the same samples

(defun set-function (table n)
  "TABLE as a function of two elements that gives a list."
  (lambda (i j) (members (entry table n i j))))

(defun element-function (table n)
  "TABLE as a function of two elements that gives one, which signals an error of the
library where TABLE has several."
  (lambda (i j)
    (let ((set (entry table n i j)))
      (if (singleton-p set) (member-of set) :several))))

(defun same-operations-p (structure s)
  "True when STRUCTURE has the join and the meet of the sample S."
  (every-pair-p s (lambda (i j)
                    (and (equal (hyperlattices:join-set structure i j) (members (join-of s i j)))
                         (equal (hyperlattices:meet-set structure i j) (members (meet-of s i j)))))))

(defun made (type s)
  "The structure that the constructor for TYPE makes from the sample S, or NIL when
S lacks something it needs."
  (let* ((n (size s))
         (elements (loop for i below n collect i))
         (join (set-function (joins s) n))
         (meet (set-function (meets s) n))
         (only-meet (element-function (meets s) n))
         (leq (lambda (i j) (below-p s i j)))
         (reading (reading-of type)))
    (labels ((value-of (i) (svref (value s) i))
             (form-of (i j) (entry (form s) n i j))
             (perp-of (i) (svref (perp s) i))
             (base (strong)
               (hyperlattices:make-hyperlattice elements join only-meet :strong strong))
             (lattice ()
               (hyperlattices:make-lattice elements (element-function (joins s) n) only-meet))
             (orthomodular (base)
               (hyperlattices:make-orthomodular-hyperlattice base #'perp-of))
             (with-operations (structure)
               (and (same-operations-p structure s) structure)))
      (ecase type
        (preordered-set (hyperlattices:make-preordered-set elements leq))
        (poset (hyperlattices:make-poset elements leq))
        (generalized-lattice (hyperlattices:make-generalized-lattice elements join meet))
        (multilattice (with-operations (hyperlattices:make-multilattice elements leq)))
        (superlattice (hyperlattices:make-superlattice elements join meet :ordered nil))
        (ordered-superlattice (hyperlattices:make-superlattice elements join meet))
        (m-hyperlattice (with-operations (hyperlattices:make-m-hyperlattice elements leq)))
        (hyperlattice (base nil))
        (strong-hyperlattice (base t))
        (lattice (lattice))
        ((probabilistic-hyperlattice/bound probabilistic-hyperlattice/least
                                           probabilistic-hyperlattice/every)
         (and (value s)
              (hyperlattices:make-probabilistic-hyperlattice (base nil) #'value-of
                                                             :reading reading)))
        (probabilistic-lattice
         (and (value s) (hyperlattices:make-probabilistic-lattice (lattice) #'value-of)))
        ((quantum-measure-hyperlattice/least quantum-measure-hyperlattice/every)
         (and (value s)
              (hyperlattices:make-quantum-measure-hyperlattice (base nil) #'value-of
                                                               :reading reading)))
        ((strong-quantum-measure-hyperlattice/least strong-quantum-measure-hyperlattice/every)
         (and (value s)
              (hyperlattices:make-quantum-measure-hyperlattice (base t) #'value-of
                                                               :reading reading)))
        (quantum-measure-lattice
         (and (value s)
              (hyperlattices:make-quantum-measure-hyperlattice (lattice) #'value-of)))
        (decoherence-hyperlattice
         (and (form s) (hyperlattices:make-decoherence-hyperlattice (base nil) #'form-of)))
        (strong-decoherence-hyperlattice
         (and (form s) (hyperlattices:make-decoherence-hyperlattice (base t) #'form-of)))
        (decoherence-lattice
         (and (form s) (hyperlattices:make-decoherence-hyperlattice (lattice) #'form-of)))
        (ortholattice
         (and (perp s) (hyperlattices:make-ortholattice (lattice) #'perp-of)))
        (orthomodular-lattice (and (perp s) (orthomodular (lattice))))
        (orthomodular-hyperlattice (and (perp s) (orthomodular (base nil))))
        (quantum-lattice
         (and (perp s) (value s)
              (hyperlattices:make-quantum-hyperlattice (orthomodular (lattice)) #'value-of)))
        (quantum-hyperlattice
         (and (perp s) (value s)
              (hyperlattices:make-quantum-hyperlattice (orthomodular (base nil)) #'value-of)))
        (decoherence-quantum-lattice
         (and (perp s) (form s)
              (hyperlattices:make-decoherence-quantum-hyperlattice (orthomodular (lattice))
                                                                   #'form-of)))
        (decoherence-quantum-hyperlattice
         (and (perp s) (form s)
              (hyperlattices:make-decoherence-quantum-hyperlattice (orthomodular (base nil))
                                                                   #'form-of)))))))

(defun accepted-p (type s)
  "True when the constructor for TYPE makes a structure of its class from S."
  (let ((structure (handler-case (made type s)
                     (hyperlattices:hyperlattice-error () nil))))
    (and structure
         (typep structure (class-of-type type))
         (hyperlattices:valid-p structure))))

(deftest constructors-take-what-the-axioms-say
    (:suite hierarchy
     :claim "On each of the samples every constructor accepts exactly what satisfies the axioms of its type, written again without the library")
  (let ((wrong '()))
    (dolist (s *samples*)
      (let ((types (types-of s)))
        (loop for (type) in *types*
              when (and (class-of-type type)
                        (not (eq (and (member type types) t) (accepted-p type s))))
                do (push (list (name s) type (if (member type types) :refused :accepted)) wrong))))
    (expect-equal '() wrong)))
