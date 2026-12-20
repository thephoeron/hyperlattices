;;;; generic-interface.lisp -- the generic functions of HYPERLATTICES

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; One generic function for every operation on a structure. The type
;;;; packages specialize them on their classes: methods for every type are
;;;; on FINITE-HYPERSTRUCTURE, the lattice properties are on LATTICE, and the
;;;; probabilities are on LATTICE and PROBABILISTIC-LATTICE. Each generic
;;;; function also has a method on T for the structure arguments it names,
;;;; which signals TYPE-ERROR for an argument of no type it applies to.

(in-package #:hyperlattices/generic-interface)

(defvar hyperlattices/internals:*generic-signatures* '()
  "Each generic function DEFINE-GENERIC defined, as a list of its name, its
lambda list and the types its leading required arguments must have, in the
order they were defined.")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %lambda-list-variables (lambda-list)
    (loop for item in lambda-list
          unless (member item lambda-list-keywords)
            append (if (consp item)
                       (let ((variable (first item)))
                         (cons (if (consp variable) (second variable) variable)
                               (and (third item) (list (third item)))))
                       (list item)))))

(defmacro define-generic (name lambda-list expects documentation)
  "Define the generic function NAME with LAMBDA-LIST and DOCUMENTATION, and
a method on T that signals TYPE-ERROR when one of the leading required
arguments is not of the type EXPECTS lists for it."
  (let ((variables (%lambda-list-variables lambda-list)))
    `(progn
       (setf hyperlattices/internals:*generic-signatures*
             (append (remove ',name hyperlattices/internals:*generic-signatures* :key #'first)
                     (list '(,name ,lambda-list ,expects))))
       (defgeneric ,name ,lambda-list (:documentation ,documentation))
       (defmethod ,name ,lambda-list
         (declare (ignorable ,@variables))
         ,@(loop for type in expects
                 for variable in variables
                 collect `(unless (typep ,variable ',type)
                            (error 'type-error :datum ,variable :expected-type ',type)))
         (error "No method of ~S applies to ~S." ',name (list ,@(subseq variables 0 (length expects))))))))

;;; Every type

(define-generic elements (structure)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "A fresh list of STRUCTURE's elements, in index order.")

(define-generic cardinality (structure)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "Number of elements in STRUCTURE's carrier.")

(define-generic element-p (structure object)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "True when OBJECT is an element of STRUCTURE.")

(define-generic join-set (structure a b)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "The list of elements in A join B.")

(define-generic meet-set (structure a b)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "The list of elements in A meet B.")

(define-generic join (structure a b)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "The element A join B. Signals NOT-SINGLE-VALUED when the join is a set of
more than one element; use JOIN-SET in that case.")

(define-generic meet (structure a b)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "The element A meet B. Signals NOT-SINGLE-VALUED when the meet is a set of
more than one element; use MEET-SET in that case.")

(define-generic join-sets (structure as bs)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "The join of the lists of elements AS and BS: the union of a join b over them.")

(define-generic meet-sets (structure as bs)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "The meet of the lists of elements AS and BS: the union of a meet b over them.")

(define-generic structure-axioms (structure)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "Every axiom STRUCTURE is required to satisfy: its class's, then its extras.")

(define-generic axiom-violations (structure &key axioms)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "Check AXIOMS against STRUCTURE. Return a list of (AXIOM . WITNESSES), one
for each failing axiom, where WITNESSES are elements for which it fails.")

(define-generic valid-p (structure &key axioms)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "True when STRUCTURE satisfies every one of AXIOMS.")

(define-generic check-axioms (structure &key axioms)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "Signal AXIOM-VIOLATION for the first of AXIOMS that STRUCTURE fails.
Return STRUCTURE otherwise.")

(define-generic strong-p (structure)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "True when y in x join y implies x meet y = x: a strong join hyperlattice
in the sense of Rasouli and Davvaz (2010). On any structure with commutative
join and meet this is the same condition as KONSTANTINIDOU-MITTAS-P.")

(define-generic konstantinidou-mittas-p (structure)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "True when x in x join y implies x meet y = y, the fifth axiom of
Konstantinidou and Mittas (1977). Equivalent to STRONG-P whenever join and
meet are commutative; Kehayopulu (2019) recommends treating it as an extra
property rather than part of the definition, as this library does.")

(define-generic leq (structure a b)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "True when A <= B, i.e. A is in A meet B.")

(define-generic lt (structure a b)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "True when A <= B and not B <= A.")

(define-generic join-leq (structure a b)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "True when B is in A join B: the order read from the join side. It agrees
with LEQ on lattices; STRONG-P holds when it implies LEQ.")

(define-generic covers (structure)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "List of (A . B) such that B covers A: A < B with nothing strictly between.")

(define-generic bottom (structure)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "The least element (zero) and T, or NIL and NIL when there is none.")

(define-generic top (structure)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "The greatest element (unit) and T, or NIL and NIL when there is none.")

(define-generic bounded-p (structure)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "True when STRUCTURE has both a zero and a unit.")

(define-generic principal-ideal (structure a)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "The elements below A (the down-set of A).")

(define-generic principal-filter (structure a)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "The elements above A (the up-set of A).")

(define-generic longest-chain (structure)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "A longest chain, listed from the bottom up.")

(define-generic height (structure)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "The length of a longest chain, counted as its number of elements minus one
(Graetzer's convention).")

(define-generic maximum-antichain (structure)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "An antichain of maximum size. Uses Konig's theorem on a maximum matching of
the comparability graph, so it runs in polynomial time.")

(define-generic width (structure)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "The size of a largest antichain.")

(define-generic complements (structure x)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "The complements of X: elements y with the unit in x join y and the zero in
x meet y. Signals an error when STRUCTURE is not bounded.")

(define-generic complemented-p (structure)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "True when STRUCTURE is bounded and every element has a complement.")

(define-generic distributive-p (structure)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "True when x meet (y join z) = (x meet y) join (x meet z) for all x, y, z.
The second value is a failing triple.")

(define-generic s-distributive-p (structure)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "True when x join (y meet z) = (x join y) meet (x join z) for all x, y, z.
For lattices this coincides with DISTRIBUTIVE-P; for hyperlattices it need not.
The second value is a failing triple.")

(define-generic subhyperlattice-p (structure subset)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "True when the non-empty SUBSET is closed under join and meet.")

(define-generic ideal-p (structure subset)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "True when the non-empty SUBSET contains x join y for all its x and y, and
every element below one of its members.")

(define-generic filter-p (structure subset)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "True when the non-empty SUBSET contains x meet y for all its x and y, and
every element above one of its members.")

(define-generic prime-ideal-p (structure subset)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "True when SUBSET is a proper ideal and x meet y meeting SUBSET implies x or
y is in SUBSET.")

(define-generic congruence-p (structure classes)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "True when the partition CLASSES (a list of lists of elements) is a
congruence: x ~ y implies (x join z) ~ (y join z) and (x meet z) ~ (y meet z),
where two sets are related when each element of either is related to some
element of the other. The second value is a failing (x y z).")

(define-generic print-tables (structure &optional stream)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "Print STRUCTURE's join and meet tables. Sets print as {a,b}.")

(define-generic homomorphism-p (source target function &key mode)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "True when FUNCTION, mapping elements of SOURCE to elements of TARGET,
preserves both operations.

MODE :STRONG requires f(x join y) = f(x) join f(y) and likewise for meet, with
f applied elementwise to sets. MODE :WEAK requires only inclusion of the left
side in the right. Terminology for hyperlattice morphisms varies between
papers, so both are offered. The second value is a failing pair (x y).")

(define-generic isomorphism (source target)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "An isomorphism from SOURCE to TARGET as an alist (x . f(x)), or NIL.
Backtracking search pruned by invariants; exponential in the worst case, but
quick for the small structures one usually tabulates by hand.")

(define-generic isomorphic-p (source target)
    (hyperlattices/finite-hyperstructure:finite-hyperstructure hyperlattices/finite-hyperstructure:finite-hyperstructure)
  "True when SOURCE and TARGET are isomorphic.")

(define-generic upset-hyperlattice (lattice &key check)
    (hyperlattices/lattice:lattice)
  "The HYPERLATTICE on LATTICE's elements with a join b = the set of elements
above the lattice join of a and b, and the lattice's own meet. This standard
example is strong and satisfies the Konstantinidou-Mittas axiom, and both are
checked.")

;;; Products: the method chosen is the one for the most specific class both
;;; factors share, so a product of a lattice and a hyperlattice is a
;;; hyperlattice. There is no method on T: the default signals
;;; HYPERLATTICE-ERROR, as in 1.0.

(defgeneric direct-product (first second &key check)
  (:documentation "The direct product of FIRST and SECOND, with elements (a . b) and both
operations computed componentwise. The result is a LATTICE, HYPERLATTICE or
SUPERLATTICE according to the most specific class both factors share."))

;;; Lattices and probabilistic lattices

(define-generic modular-p (lattice)
    (hyperlattices/lattice:lattice)
  "True when x <= z implies x join (y meet z) = (x join y) meet z for all x, y,
z. The second value is a failing triple (x y z).")

(define-generic boolean-p (lattice)
    (hyperlattices/lattice:lattice)
  "True when LATTICE is a Boolean lattice: distributive and complemented.")

(define-generic uniquely-complemented-p (lattice)
    (hyperlattices/lattice:lattice)
  "True when every element of LATTICE has exactly one complement. The second
value is an element with none or with more than one.")

(define-generic pseudocomplement (lattice x)
    (hyperlattices/lattice:lattice)
  "The pseudocomplement x* of X: the greatest element whose meet with X is the
zero. Signals a HYPERLATTICE-ERROR when there is none.")

(define-generic pseudocomplemented-p (lattice)
    (hyperlattices/lattice:lattice)
  "True when every element of LATTICE has a pseudocomplement. The second value
is an element without one.")

(define-generic heyting-implication (lattice x y)
    (hyperlattices/lattice:lattice)
  "The relative pseudocomplement x -> y: the greatest z with x meet z <= y.
Signals a HYPERLATTICE-ERROR when there is none.")

(define-generic heyting-p (lattice)
    (hyperlattices/lattice:lattice)
  "True when x -> y exists for all x and y, so that LATTICE is a Heyting
lattice. A finite lattice is Heyting exactly when it is distributive. The
second value is a pair (x y) without an implication.")

(define-generic regular-p (lattice x)
    (hyperlattices/lattice:lattice)
  "True when X = x**. Signals a HYPERLATTICE-ERROR when a pseudocomplement it
needs does not exist.")

(define-generic regular-elements (lattice)
    (hyperlattices/lattice:lattice)
  "The regular elements of LATTICE (those with x** = x), in carrier order. In a
pseudocomplemented lattice they are exactly the pseudocomplements. Signals a
HYPERLATTICE-ERROR when LATTICE is not pseudocomplemented.")

(define-generic refutation-join (lattice x y)
    (hyperlattices/lattice:lattice)
  "The join of the refutation lattice, (x join y)**, for regular X and Y
(Narens, Def. 3.9). Signals a HYPERLATTICE-ERROR when X or Y is not regular.")

(define-generic refutation-lattice (lattice &key check)
    (hyperlattices/lattice:lattice)
  "The refutation lattice of LATTICE: its regular elements with the lattice's
meet and the refutation join (Narens, Def. 3.9). For a pseudocomplemented
distributive lattice it is Boolean, with the pseudocomplement as its
complement (Narens, Thm. 3.16). With CHECK the lattice axioms are verified.")

(define-generic stone-p (lattice)
    (hyperlattices/lattice:lattice)
  "True when the regular elements of LATTICE are closed under its join, so
that the refutation join is the lattice's own join (Narens, Def. 3.10). On
every finite distributive lattice searched this agrees with the Stone identity
x* join x** = 1. The second value is a pair of regular elements whose join is
not regular. Signals a HYPERLATTICE-ERROR when LATTICE is not
pseudocomplemented.")

(define-generic make-probabilistic-lattice (lattice probability &key check)
    (hyperlattices/lattice:lattice)
  "Make a PROBABILISTIC-LATTICE from LATTICE and PROBABILITY, a function of an
element or an alist from elements to values. Every value must be a rational.
With CHECK (the default) the lattice axioms and the three probability axioms
are verified, and an AXIOM-VIOLATION is signalled on failure.")

(define-generic probability-valuation-p (lattice probability)
    (hyperlattices/lattice:lattice)
  "True when PROBABILITY, given as for MAKE-PROBABILISTIC-LATTICE, is a
probability valuation on LATTICE: P(0) = 0, P(1) = 1, monotone (not
necessarily strictly) and satisfying the valuation law. This is the form of
Narens (2017) for topological algebras, where a non-null event may have
probability 0. The second value is (AXIOM . WITNESSES) for the first axiom
that fails.")

(define-generic height-probability (lattice)
    (hyperlattices/lattice:lattice)
  "The PROBABILISTIC-LATTICE whose probability is the height of each element
(the length of a longest chain from the zero up to it) divided by the height
of the lattice. On a finite modular lattice the height function is a strictly
monotone valuation, so this is an L-probability. Signals a HYPERLATTICE-ERROR
when LATTICE is not modular (Narens, Thm. 4.11) or has only one element.")

(define-generic l-probabilistic-p (lattice)
    (hyperlattices/lattice:lattice)
  "True when LATTICE carries an L-probability function with rational values.
For a finite lattice this holds exactly when it is modular and has at least
two elements. The second value is the HEIGHT-PROBABILITY of LATTICE when it
does, and otherwise a triple (x y z) on which modularity fails, or NIL for a
one-element lattice.")

(define-generic probability (structure x)
    (hyperlattices/probabilistic-hyperlattice:probabilistic-hyperlattice)
  "The probability of the element X.")

(define-generic probabilities (structure)
    (hyperlattices/probabilistic-hyperlattice:probabilistic-hyperlattice)
  "A fresh alist of (element . probability), in carrier order.")

;;; Probabilistic hyperlattices

(defgeneric make-probabilistic-hyperlattice (hyperlattice probability &key reading check)
  (:documentation "Make a PROBABILISTIC-HYPERLATTICE from the bounded HYPERLATTICE and
PROBABILITY, a function of an element or an alist from elements to values,
every value a rational. READING is :LEAST (the default), :EVERY or :BOUND,
and says which elements of x join y the hyper-valuation law speaks of. With
CHECK (the default) the hyperlattice axioms, P(0) = 0, P(1) = 1, strict
monotonicity and the law are verified, and an AXIOM-VIOLATION is signalled
on failure. Given a LATTICE, it returns a PROBABILISTIC-LATTICE, which asks
the valuation law of Narens whatever the reading. On a lattice :LEAST and
:EVERY are that law and :BOUND is only its inequality, so a lattice that
satisfies :BOUND alone is refused here, though HYPER-VALUATION-P accepts it.")
  (:method ((hyperlattice t) probability &key reading check)
    (declare (ignore probability reading check))
    (error 'type-error :datum hyperlattice
                       :expected-type 'hyperlattices/hyperlattice:hyperlattice)))

(defgeneric hyper-valuation-p (hyperlattice probability &key reading)
  (:documentation "True when PROBABILITY, given as for MAKE-PROBABILISTIC-HYPERLATTICE, is
a probability valuation on the bounded HYPERLATTICE under READING: P(0) = 0,
P(1) = 1, monotone (not necessarily strictly) and satisfying the
hyper-valuation law. The second value is (AXIOM . WITNESSES) for the first
axiom that fails.")
  (:method ((hyperlattice t) probability &key reading)
    (declare (ignore probability reading))
    (error 'type-error :datum hyperlattice
                       :expected-type 'hyperlattices/hyperlattice:hyperlattice)))

(defgeneric probability-reading (structure)
  (:documentation "The reading of the hyper-valuation law that STRUCTURE satisfies: :LEAST,
:EVERY or :BOUND. A probabilistic lattice satisfies the valuation law, and
so all three.")
  (:method ((structure t))
    (error 'type-error :datum structure
                       :expected-type 'hyperlattices/probabilistic-hyperlattice:probabilistic-hyperlattice)))
