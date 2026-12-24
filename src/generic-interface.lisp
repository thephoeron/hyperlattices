;;;; generic-interface.lisp -- the generic functions of HYPERLATTICES

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; One generic function for every operation on a structure. The type
;;;; packages specialize them on their classes: methods for every type with a
;;;; join and a meet are on HYPERSTRUCTURE, those that need no more than an order
;;;; are on a class above it, the lattice properties are on LATTICE, and the
;;;; probabilities are on HYPERLATTICE, LATTICE and PROBABILISTIC-HYPERLATTICE,
;;;; the quantum measures on HYPERLATTICE and QUANTUM-MEASURE-HYPERLATTICE, and
;;;; the operations of quantum lattices on LATTICE, ORTHOLATTICE,
;;;; ORTHOMODULAR-LATTICE and QUANTUM-LATTICE.
;;;; Each generic function also has a method on T for the structure
;;;; arguments it names, which signals TYPE-ERROR for an argument of no type
;;;; it applies to. A method that goes through a whole carrier signals
;;;; NOT-ENUMERABLE, which is a TYPE-ERROR too, for a structure whose elements
;;;; can't be listed.

(in-package #:hyperlattices/generic-interface)

(defun %no-method-applies (name arguments types)
  "Signal TYPE-ERROR for the first of ARGUMENTS that is not of its type in
TYPES, and otherwise an error saying that no method of NAME applies to
ARGUMENTS. The method on T of each generic function calls it with the
leading required arguments it has types for."
  (loop for argument in arguments
        for type in types
        unless (typep argument type)
          do (error 'type-error :datum argument :expected-type type))
  (error "No method of ~S applies to ~S." name arguments))

;;; Every type

(defgeneric elements (structure)
  (:documentation "A fresh list of STRUCTURE's elements, in index order.")
  (:method (structure)
    (%no-method-applies 'elements (list structure)
                        '((or hyperlattices/finite-hyperstructure:finite-hyperstructure
                              hyperlattices/preordered-set:preordered-set
                              hyperlattices/projection-hyperlattice:projection-index)))))

(defgeneric cardinality (structure)
  (:documentation "Number of elements in STRUCTURE's carrier.")
  (:method (structure)
    (%no-method-applies 'cardinality (list structure)
                        '((or hyperlattices/finite-hyperstructure:finite-hyperstructure
                              hyperlattices/preordered-set:preordered-set
                              hyperlattices/projection-hyperlattice:projection-index)))))

(defgeneric element-p (structure object)
  (:documentation "True when OBJECT is an element of STRUCTURE.")
  (:method (structure object)
    (declare (ignore object))
    (%no-method-applies 'element-p (list structure)
                        '((or hyperlattices/hyperstructure:hyperstructure
                              hyperlattices/preordered-set:preordered-set
                              hyperlattices/projection-hyperlattice:projection-index)))))

(defgeneric join-set (structure a b)
  (:documentation "The list of elements in A join B.")
  (:method (structure a b)
    (declare (ignore a b))
    (%no-method-applies 'join-set (list structure)
                        '(hyperlattices/hyperstructure:hyperstructure))))

(defgeneric meet-set (structure a b)
  (:documentation "The list of elements in A meet B.")
  (:method (structure a b)
    (declare (ignore a b))
    (%no-method-applies 'meet-set (list structure)
                        '(hyperlattices/hyperstructure:hyperstructure))))

(defgeneric join (structure a b)
  (:documentation "The element A join B. Signals NOT-SINGLE-VALUED when the join is a set of
more than one element; use JOIN-SET in that case.")
  (:method (structure a b)
    (declare (ignore a b))
    (%no-method-applies 'join (list structure)
                        '(hyperlattices/hyperstructure:hyperstructure))))

(defgeneric meet (structure a b)
  (:documentation "The element A meet B. Signals NOT-SINGLE-VALUED when the meet is a set of
more than one element; use MEET-SET in that case.")
  (:method (structure a b)
    (declare (ignore a b))
    (%no-method-applies 'meet (list structure)
                        '(hyperlattices/hyperstructure:hyperstructure))))

(defgeneric join-sets (structure as bs)
  (:documentation "The join of the lists of elements AS and BS: the union of a join b over them.")
  (:method (structure as bs)
    (declare (ignore as bs))
    (%no-method-applies 'join-sets (list structure)
                        '(hyperlattices/finite-hyperstructure:finite-hyperstructure))))

(defgeneric meet-sets (structure as bs)
  (:documentation "The meet of the lists of elements AS and BS: the union of a meet b over them.")
  (:method (structure as bs)
    (declare (ignore as bs))
    (%no-method-applies 'meet-sets (list structure)
                        '(hyperlattices/finite-hyperstructure:finite-hyperstructure))))

(defgeneric structure-axioms (structure)
  (:documentation "Every axiom STRUCTURE is required to satisfy: its class's, then its extras.")
  (:method (structure)
    (%no-method-applies 'structure-axioms (list structure)
                        '((or hyperlattices/finite-hyperstructure:finite-hyperstructure
                              hyperlattices/preordered-set:preordered-set)))))

(defgeneric axiom-violations (structure &key axioms)
  (:documentation "Check AXIOMS against STRUCTURE. Return a list of (AXIOM . WITNESSES), one
for each failing axiom, where WITNESSES are elements for which it fails.")
  (:method (structure &key axioms)
    (declare (ignore axioms))
    (%no-method-applies 'axiom-violations (list structure)
                        '((or hyperlattices/finite-hyperstructure:finite-hyperstructure
                              hyperlattices/preordered-set:preordered-set)))))

(defgeneric valid-p (structure &key axioms)
  (:documentation "True when STRUCTURE satisfies every one of AXIOMS.")
  (:method (structure &key axioms)
    (declare (ignore axioms))
    (%no-method-applies 'valid-p (list structure)
                        '((or hyperlattices/finite-hyperstructure:finite-hyperstructure
                              hyperlattices/preordered-set:preordered-set)))))

(defgeneric check-axioms (structure &key axioms)
  (:documentation "Signal AXIOM-VIOLATION for the first of AXIOMS that STRUCTURE fails.
Return STRUCTURE otherwise.")
  (:method (structure &key axioms)
    (declare (ignore axioms))
    (%no-method-applies 'check-axioms (list structure)
                        '((or hyperlattices/finite-hyperstructure:finite-hyperstructure
                              hyperlattices/preordered-set:preordered-set)))))

(defgeneric strong-p (structure)
  (:documentation "True when y in x join y implies x meet y = x: a strong join hyperlattice
in the sense of Rasouli and Davvaz (2010). On any structure with commutative
join and meet this is the same condition as KONSTANTINIDOU-MITTAS-P.")
  (:method (structure)
    (%no-method-applies 'strong-p (list structure)
                        '(hyperlattices/hyperstructure:hyperstructure))))

(defgeneric konstantinidou-mittas-p (structure)
  (:documentation "True when x in x join y implies x meet y = y, the fifth axiom of
Konstantinidou and Mittas (1977). Equivalent to STRONG-P whenever join and
meet are commutative; Kehayopulu (2019) recommends treating it as an extra
property rather than part of the definition, as this library does.")
  (:method (structure)
    (%no-method-applies 'konstantinidou-mittas-p (list structure)
                        '(hyperlattices/hyperstructure:hyperstructure))))

(defgeneric leq (structure a b)
  (:documentation "True when A <= B, i.e. A is in A meet B.")
  (:method (structure a b)
    (declare (ignore a b))
    (%no-method-applies 'leq (list structure)
                        '((or hyperlattices/hyperstructure:hyperstructure
                              hyperlattices/preordered-set:preordered-set
                              hyperlattices/projection-hyperlattice:projection-index)))))

(defgeneric lt (structure a b)
  (:documentation "True when A <= B and not B <= A.")
  (:method (structure a b)
    (declare (ignore a b))
    (%no-method-applies 'lt (list structure)
                        '((or hyperlattices/hyperstructure:hyperstructure
                              hyperlattices/preordered-set:preordered-set
                              hyperlattices/projection-hyperlattice:projection-index)))))

(defgeneric join-leq (structure a b)
  (:documentation "True when B is in A join B: the order read from the join side. It agrees
with LEQ on lattices; STRONG-P holds when it implies LEQ.")
  (:method (structure a b)
    (declare (ignore a b))
    (%no-method-applies 'join-leq (list structure)
                        '(hyperlattices/finite-hyperstructure:finite-hyperstructure))))

(defgeneric covers (structure)
  (:documentation "List of (A . B) such that B covers A: A < B with nothing strictly between.")
  (:method (structure)
    (%no-method-applies 'covers (list structure)
                        '((or hyperlattices/finite-hyperstructure:finite-hyperstructure
                              hyperlattices/preordered-set:preordered-set
                              hyperlattices/projection-hyperlattice:projection-index)))))

(defgeneric bottom (structure)
  (:documentation "The least element (zero) and T, or NIL and NIL when there is none.")
  (:method (structure)
    (%no-method-applies 'bottom (list structure)
                        '((or hyperlattices/hyperstructure:hyperstructure
                              hyperlattices/preordered-set:preordered-set)))))

(defgeneric top (structure)
  (:documentation "The greatest element (unit) and T, or NIL and NIL when there is none.")
  (:method (structure)
    (%no-method-applies 'top (list structure)
                        '((or hyperlattices/hyperstructure:hyperstructure
                              hyperlattices/preordered-set:preordered-set)))))

(defgeneric bounded-p (structure)
  (:documentation "True when STRUCTURE has both a zero and a unit.")
  (:method (structure)
    (%no-method-applies 'bounded-p (list structure)
                        '((or hyperlattices/hyperstructure:hyperstructure
                              hyperlattices/preordered-set:preordered-set)))))

(defgeneric principal-ideal (structure a)
  (:documentation "The elements below A (the down-set of A).")
  (:method (structure a)
    (declare (ignore a))
    (%no-method-applies 'principal-ideal (list structure)
                        '((or hyperlattices/finite-hyperstructure:finite-hyperstructure
                              hyperlattices/preordered-set:preordered-set)))))

(defgeneric principal-filter (structure a)
  (:documentation "The elements above A (the up-set of A).")
  (:method (structure a)
    (declare (ignore a))
    (%no-method-applies 'principal-filter (list structure)
                        '((or hyperlattices/finite-hyperstructure:finite-hyperstructure
                              hyperlattices/preordered-set:preordered-set)))))

(defgeneric longest-chain (structure)
  (:documentation "A longest chain, listed from the bottom up.")
  (:method (structure)
    (%no-method-applies 'longest-chain (list structure)
                        '((or hyperlattices/finite-hyperstructure:finite-hyperstructure
                              hyperlattices/preordered-set:preordered-set)))))

(defgeneric height (structure)
  (:documentation "The length of a longest chain, counted as its number of elements minus one
(Graetzer's convention).")
  (:method (structure)
    (%no-method-applies 'height (list structure)
                        '((or hyperlattices/hyperstructure:hyperstructure
                              hyperlattices/preordered-set:preordered-set)))))

(defgeneric maximum-antichain (structure)
  (:documentation "An antichain of maximum size. Uses Konig's theorem on a maximum matching of
the comparability graph, so it runs in polynomial time.")
  (:method (structure)
    (%no-method-applies 'maximum-antichain (list structure)
                        '((or hyperlattices/finite-hyperstructure:finite-hyperstructure
                              hyperlattices/preordered-set:preordered-set)))))

(defgeneric width (structure)
  (:documentation "The size of a largest antichain.")
  (:method (structure)
    (%no-method-applies 'width (list structure)
                        '((or hyperlattices/finite-hyperstructure:finite-hyperstructure
                              hyperlattices/preordered-set:preordered-set)))))

(defgeneric complements (structure x)
  (:documentation "The complements of X: elements y with the unit in x join y and the zero in
x meet y. Signals an error when STRUCTURE is not bounded.")
  (:method (structure x)
    (declare (ignore x))
    (%no-method-applies 'complements (list structure)
                        '(hyperlattices/finite-hyperstructure:finite-hyperstructure))))

(defgeneric complemented-p (structure)
  (:documentation "True when STRUCTURE is bounded and every element has a complement.")
  (:method (structure)
    (%no-method-applies 'complemented-p (list structure)
                        '(hyperlattices/finite-hyperstructure:finite-hyperstructure))))

(defgeneric distributive-p (structure)
  (:documentation "True when x meet (y join z) = (x meet y) join (x meet z) for all x, y, z.
The second value is a failing triple.")
  (:method (structure)
    (%no-method-applies 'distributive-p (list structure)
                        '(hyperlattices/hyperstructure:hyperstructure))))

(defgeneric s-distributive-p (structure)
  (:documentation "True when x join (y meet z) = (x join y) meet (x join z) for all x, y, z.
For lattices this coincides with DISTRIBUTIVE-P; for hyperlattices it need not.
The second value is a failing triple.")
  (:method (structure)
    (%no-method-applies 's-distributive-p (list structure)
                        '(hyperlattices/finite-hyperstructure:finite-hyperstructure))))

(defgeneric subhyperlattice-p (structure subset)
  (:documentation "True when the non-empty SUBSET is closed under join and meet.")
  (:method (structure subset)
    (declare (ignore subset))
    (%no-method-applies 'subhyperlattice-p (list structure)
                        '(hyperlattices/finite-hyperstructure:finite-hyperstructure))))

(defgeneric ideal-p (structure subset)
  (:documentation "True when the non-empty SUBSET contains x join y for all its x and y, and
every element below one of its members.")
  (:method (structure subset)
    (declare (ignore subset))
    (%no-method-applies 'ideal-p (list structure)
                        '(hyperlattices/finite-hyperstructure:finite-hyperstructure))))

(defgeneric filter-p (structure subset)
  (:documentation "True when the non-empty SUBSET contains x meet y for all its x and y, and
every element above one of its members.")
  (:method (structure subset)
    (declare (ignore subset))
    (%no-method-applies 'filter-p (list structure)
                        '(hyperlattices/finite-hyperstructure:finite-hyperstructure))))

(defgeneric prime-ideal-p (structure subset)
  (:documentation "True when SUBSET is a proper ideal and x meet y meeting SUBSET implies x or
y is in SUBSET.")
  (:method (structure subset)
    (declare (ignore subset))
    (%no-method-applies 'prime-ideal-p (list structure)
                        '(hyperlattices/finite-hyperstructure:finite-hyperstructure))))

(defgeneric congruence-p (structure classes)
  (:documentation "True when the partition CLASSES (a list of lists of elements) is a
congruence: x ~ y implies (x join z) ~ (y join z) and (x meet z) ~ (y meet z),
where two sets are related when each element of either is related to some
element of the other. The second value is a failing (x y z).")
  (:method (structure classes)
    (declare (ignore classes))
    (%no-method-applies 'congruence-p (list structure)
                        '(hyperlattices/finite-hyperstructure:finite-hyperstructure))))

(defgeneric print-tables (structure &optional stream)
  (:documentation "Print STRUCTURE's join and meet tables. Sets print as {a,b}.")
  (:method (structure &optional stream)
    (declare (ignore stream))
    (%no-method-applies 'print-tables (list structure)
                        '(hyperlattices/finite-hyperstructure:finite-hyperstructure))))

(defgeneric homomorphism-p (source target function &key mode)
  (:documentation "True when FUNCTION, mapping elements of SOURCE to elements of TARGET,
preserves both operations.

MODE :STRONG requires f(x join y) = f(x) join f(y) and likewise for meet, with
f applied elementwise to sets. MODE :WEAK requires only inclusion of the left
side in the right. Terminology for hyperlattice morphisms varies between
papers, so both are offered. The second value is a failing pair (x y).")
  (:method (source target function &key mode)
    (declare (ignore function mode))
    (%no-method-applies 'homomorphism-p (list source target)
                        '(hyperlattices/finite-hyperstructure:finite-hyperstructure
 hyperlattices/finite-hyperstructure:finite-hyperstructure))))

(defgeneric isomorphism (source target)
  (:documentation "An isomorphism from SOURCE to TARGET as an alist (x . f(x)), or NIL.
Backtracking search pruned by invariants; exponential in the worst case, but
quick for the small structures one usually tabulates by hand.")
  (:method (source target)
    (%no-method-applies 'isomorphism (list source target)
                        '(hyperlattices/finite-hyperstructure:finite-hyperstructure
 hyperlattices/finite-hyperstructure:finite-hyperstructure))))

(defgeneric isomorphic-p (source target)
  (:documentation "True when SOURCE and TARGET are isomorphic.")
  (:method (source target)
    (%no-method-applies 'isomorphic-p (list source target)
                        '(hyperlattices/finite-hyperstructure:finite-hyperstructure
 hyperlattices/finite-hyperstructure:finite-hyperstructure))))

(defgeneric upset-hyperlattice (lattice &key check)
  (:documentation "The HYPERLATTICE on LATTICE's elements with a join b = the set of elements
above the lattice join of a and b, and the lattice's own meet. This standard
example is strong and satisfies the Konstantinidou-Mittas axiom, and both are
checked. That of an ORTHOMODULAR-LATTICE is an ORTHOMODULAR-HYPERLATTICE with
the same orthocomplement, and it keeps the state or the decoherence functional
of a quantum lattice.")
  (:method (lattice &key check)
    (declare (ignore check))
    (%no-method-applies 'upset-hyperlattice (list lattice) '(hyperlattices/lattice:lattice))))

;;; Products: the method chosen is the one for the most specific class both
;;; factors share, so a product of a lattice and a hyperlattice is a
;;; hyperlattice. There is no method on T: the default signals
;;; HYPERLATTICE-ERROR, as in 1.0.

(defgeneric direct-product (first second &key check)
  (:documentation "The direct product of FIRST and SECOND, with elements (a . b) and both
operations computed componentwise. The result is a LATTICE, HYPERLATTICE or
SUPERLATTICE according to the most specific class both factors share, and two
ortholattices make an ORTHOLATTICE, orthomodular when both factors are. Two
orthomodular hyperlattices make an ORTHOMODULAR-HYPERLATTICE.

When both factors have a state, as quantum lattices and hyperlattices do, the
keyword WEIGHT, a rational from 0 to 1, gives the product one: WEIGHT s1(x) +
(1 - WEIGHT) s2(y) at (x . y), and likewise for two decoherence functionals.
Without it the product has no state. The product is not the quantum composite
of two systems: (1 . 0) and (0 . 1) are orthogonal in it, so it describes one
system or the other."))

;;; Lattices and probabilistic lattices

(defgeneric modular-p (lattice)
  (:documentation "True when x <= z implies x join (y meet z) = (x join y) meet z for all x, y,
z. The second value is a failing triple (x y z).")
  (:method (lattice)
    (%no-method-applies 'modular-p (list lattice) '(hyperlattices/lattice:lattice))))

(defgeneric boolean-p (lattice)
  (:documentation "True when LATTICE is a Boolean lattice: distributive and complemented.")
  (:method (lattice)
    (%no-method-applies 'boolean-p (list lattice) '(hyperlattices/lattice:lattice))))

(defgeneric uniquely-complemented-p (lattice)
  (:documentation "True when every element of LATTICE has exactly one complement. The second
value is an element with none or with more than one.")
  (:method (lattice)
    (%no-method-applies 'uniquely-complemented-p (list lattice) '(hyperlattices/lattice:lattice))))

(defgeneric pseudocomplement (lattice x)
  (:documentation "The pseudocomplement x* of X: the greatest element whose meet with X is the
zero. Signals a HYPERLATTICE-ERROR when there is none.")
  (:method (lattice x)
    (declare (ignore x))
    (%no-method-applies 'pseudocomplement (list lattice) '(hyperlattices/lattice:lattice))))

(defgeneric pseudocomplemented-p (lattice)
  (:documentation "True when every element of LATTICE has a pseudocomplement. The second value
is an element without one.")
  (:method (lattice)
    (%no-method-applies 'pseudocomplemented-p (list lattice) '(hyperlattices/lattice:lattice))))

(defgeneric heyting-implication (lattice x y)
  (:documentation "The relative pseudocomplement x -> y: the greatest z with x meet z <= y.
Signals a HYPERLATTICE-ERROR when there is none.")
  (:method (lattice x y)
    (declare (ignore x y))
    (%no-method-applies 'heyting-implication (list lattice) '(hyperlattices/lattice:lattice))))

(defgeneric heyting-p (lattice)
  (:documentation "True when x -> y exists for all x and y, so that LATTICE is a Heyting
lattice. A finite lattice is Heyting exactly when it is distributive. The
second value is a pair (x y) without an implication.")
  (:method (lattice)
    (%no-method-applies 'heyting-p (list lattice) '(hyperlattices/lattice:lattice))))

(defgeneric regular-p (lattice x)
  (:documentation "True when X = x**. Signals a HYPERLATTICE-ERROR when a pseudocomplement it
needs does not exist.")
  (:method (lattice x)
    (declare (ignore x))
    (%no-method-applies 'regular-p (list lattice) '(hyperlattices/lattice:lattice))))

(defgeneric regular-elements (lattice)
  (:documentation "The regular elements of LATTICE (those with x** = x), in carrier order. In a
pseudocomplemented lattice they are exactly the pseudocomplements. Signals a
HYPERLATTICE-ERROR when LATTICE is not pseudocomplemented.")
  (:method (lattice)
    (%no-method-applies 'regular-elements (list lattice) '(hyperlattices/lattice:lattice))))

(defgeneric refutation-join (lattice x y)
  (:documentation "The join of the refutation lattice, (x join y)**, for regular X and Y
(Narens, Def. 3.9). Signals a HYPERLATTICE-ERROR when X or Y is not regular.")
  (:method (lattice x y)
    (declare (ignore x y))
    (%no-method-applies 'refutation-join (list lattice) '(hyperlattices/lattice:lattice))))

(defgeneric refutation-lattice (lattice &key check)
  (:documentation "The refutation lattice of LATTICE: its regular elements with the lattice's
meet and the refutation join (Narens, Def. 3.9). For a pseudocomplemented
distributive lattice it is Boolean, with the pseudocomplement as its
complement (Narens, Thm. 3.16). With CHECK the lattice axioms are verified.")
  (:method (lattice &key check)
    (declare (ignore check))
    (%no-method-applies 'refutation-lattice (list lattice) '(hyperlattices/lattice:lattice))))

(defgeneric stone-p (lattice)
  (:documentation "True when the regular elements of LATTICE are closed under its join, so
that the refutation join is the lattice's own join (Narens, Def. 3.10). On
every finite distributive lattice searched this agrees with the Stone identity
x* join x** = 1. The second value is a pair of regular elements whose join is
not regular. Signals a HYPERLATTICE-ERROR when LATTICE is not
pseudocomplemented.")
  (:method (lattice)
    (%no-method-applies 'stone-p (list lattice) '(hyperlattices/lattice:lattice))))

(defgeneric make-probabilistic-lattice (lattice probability &key check)
  (:documentation "Make a PROBABILISTIC-LATTICE from LATTICE and PROBABILITY, a function of an
element or an alist from elements to values. Every value must be a rational.
With CHECK (the default) the lattice axioms and the three probability axioms
are verified, and an AXIOM-VIOLATION is signalled on failure.")
  (:method (lattice probability &key check)
    (declare (ignore probability check))
    (%no-method-applies 'make-probabilistic-lattice (list lattice)
                        '(hyperlattices/lattice:lattice))))

(defgeneric probability-valuation-p (lattice probability)
  (:documentation "True when PROBABILITY, given as for MAKE-PROBABILISTIC-LATTICE, is a
probability valuation on LATTICE: P(0) = 0, P(1) = 1, monotone (not
necessarily strictly) and satisfying the valuation law. This is the form of
Narens (2017) for topological algebras, where a non-null event may have
probability 0. The second value is (AXIOM . WITNESSES) for the first axiom
that fails.")
  (:method (lattice probability)
    (declare (ignore probability))
    (%no-method-applies 'probability-valuation-p (list lattice) '(hyperlattices/lattice:lattice))))

(defgeneric height-probability (lattice)
  (:documentation "The PROBABILISTIC-LATTICE whose probability is the height of each element
(the length of a longest chain from the zero up to it) divided by the height
of the lattice. On a finite modular lattice the height function is a strictly
monotone valuation, so this is an L-probability. Signals a HYPERLATTICE-ERROR
when LATTICE is not modular (Narens, Thm. 4.11) or has only one element.")
  (:method (lattice)
    (%no-method-applies 'height-probability (list lattice) '(hyperlattices/lattice:lattice))))

(defgeneric l-probabilistic-p (lattice)
  (:documentation "True when LATTICE carries an L-probability function with rational values.
For a finite lattice this holds exactly when it is modular and has at least
two elements. The second value is the HEIGHT-PROBABILITY of LATTICE when it
does, and otherwise a triple (x y z) on which modularity fails, or NIL for a
one-element lattice.")
  (:method (lattice)
    (%no-method-applies 'l-probabilistic-p (list lattice) '(hyperlattices/lattice:lattice))))

(defgeneric probability (structure x)
  (:documentation "The probability of the element X: in a quantum lattice or hyperlattice, its
value in the state.")
  (:method (structure x)
    (declare (ignore x))
    (%no-method-applies 'probability (list structure)
                        '((or hyperlattices/probabilistic-hyperlattice:probabilistic-hyperlattice
                              hyperlattices/quantum-hyperlattice:quantum-hyperlattice)))))

(defgeneric probabilities (structure)
  (:documentation "A fresh alist of (element . probability), in carrier order.")
  (:method (structure)
    (%no-method-applies 'probabilities (list structure)
                        '((or hyperlattices/probabilistic-hyperlattice:probabilistic-hyperlattice
                              hyperlattices/quantum-hyperlattice:quantum-hyperlattice)))))

;;; Probabilistic hyperlattices

(defgeneric make-probabilistic-hyperlattice (hyperlattice probability &key reading check)
  (:documentation "Make a PROBABILISTIC-HYPERLATTICE from the bounded HYPERLATTICE and
PROBABILITY, a function of an element or an alist from elements to values,
every value a rational. READING is :LEAST (the default), :EVERY or :BOUND,
and says which elements of x join y the hyper-valuation law speaks of. With
CHECK (the default) the hyperlattice axioms, P(0) = 0, P(1) = 1, strict
monotonicity and the law are verified, and an AXIOM-VIOLATION is signalled
on failure. Given a LATTICE, it returns a PROBABILISTIC-LATTICE, which asks
the valuation law of Narens. On a lattice :LEAST and :EVERY are that law and
:BOUND is only its inequality, so a lattice that satisfies :BOUND alone makes a
PROBABILISTIC-HYPERLATTICE. Only a lattice satisfies :EVERY, so with that
reading and CHECK the result is a PROBABILISTIC-LATTICE.")
  (:method (hyperlattice probability &key reading check)
    (declare (ignore probability reading check))
    (%no-method-applies 'make-probabilistic-hyperlattice (list hyperlattice)
                        '(hyperlattices/hyperlattice:hyperlattice))))

(defgeneric hyper-valuation-p (hyperlattice probability &key reading)
  (:documentation "True when PROBABILITY, given as for MAKE-PROBABILISTIC-HYPERLATTICE, is
a probability valuation on the bounded HYPERLATTICE under READING: P(0) = 0,
P(1) = 1, monotone (not necessarily strictly) and satisfying the
hyper-valuation law. The second value is (AXIOM . WITNESSES) for the first
axiom that fails.")
  (:method (hyperlattice probability &key reading)
    (declare (ignore probability reading))
    (%no-method-applies 'hyper-valuation-p (list hyperlattice)
                        '(hyperlattices/hyperlattice:hyperlattice))))

(defgeneric probability-reading (structure)
  (:documentation "The reading of the hyper-valuation law that STRUCTURE satisfies: :LEAST,
:EVERY or :BOUND. A probabilistic lattice satisfies the valuation law, and
so all three.")
  (:method (structure)
    (%no-method-applies 'probability-reading (list structure)
                        '(hyperlattices/probabilistic-hyperlattice:probabilistic-hyperlattice))))

;;; Quantum measures

(defgeneric make-quantum-measure-hyperlattice (hyperlattice measure &key reading check)
  (:documentation "Make a QUANTUM-MEASURE-HYPERLATTICE from the bounded HYPERLATTICE and
MEASURE, a function of an element or an alist from elements to values, every
value a rational. READING is :LEAST (the default) or :EVERY, and says how the
quantum measure of a join that is a set is read: its least value, or every
value. With CHECK (the default) the hyperlattice axioms, mu(0) = 0,
mu(1) = 1, mu >= 0 and the third sum rule (Sorkin's I3 = 0 on every triple
of non-zero elements with pairwise meets 0) are verified, and an
AXIOM-VIOLATION is signalled on failure. Given a LATTICE, it returns a
QUANTUM-MEASURE-LATTICE.")
  (:method (hyperlattice measure &key reading check)
    (declare (ignore measure reading check))
    (%no-method-applies 'make-quantum-measure-hyperlattice (list hyperlattice)
                        '(hyperlattices/hyperlattice:hyperlattice))))

(defgeneric quantum-measure-p (hyperlattice measure &key reading)
  (:documentation "True when MEASURE, given as for MAKE-QUANTUM-MEASURE-HYPERLATTICE, is a
quantum measure on the bounded HYPERLATTICE under READING: mu(0) = 0,
mu(1) = 1, mu >= 0 and the third sum rule. The second value is
(AXIOM . WITNESSES) for the first axiom that fails.")
  (:method (hyperlattice measure &key reading)
    (declare (ignore measure reading))
    (%no-method-applies 'quantum-measure-p (list hyperlattice)
                        '(hyperlattices/hyperlattice:hyperlattice))))

(defgeneric quantum-measure (structure x)
  (:documentation "The quantum measure of the element X.")
  (:method (structure x)
    (declare (ignore x))
    (%no-method-applies 'quantum-measure (list structure)
                        '(hyperlattices/quantum-measure:quantum-measure-hyperlattice))))

(defgeneric quantum-measures (structure)
  (:documentation "A fresh alist of (element . quantum measure), in carrier order.")
  (:method (structure)
    (%no-method-applies 'quantum-measures (list structure)
                        '(hyperlattices/quantum-measure:quantum-measure-hyperlattice))))

(defgeneric measure-reading (structure)
  (:documentation "The reading of the third sum rule that STRUCTURE satisfies: :LEAST or
:EVERY. A decoherence structure always has :EVERY. On a lattice the two
readings agree.")
  (:method (structure)
    (%no-method-applies 'measure-reading (list structure)
                        '(hyperlattices/quantum-measure:quantum-measure-hyperlattice))))

(defgeneric interference (structure &rest elements)
  (:documentation "Sorkin's interference term I_n of the n ELEMENTS (Mod. Phys. Lett. A 9
(1994), eq. (1)): the sum, over every non-empty subset S of ELEMENTS, of
(-1)^(n - |S|) times the quantum measure of the join of S. The ELEMENTS must be
non-zero with pairwise meets 0; otherwise a HYPERLATTICE-ERROR is signalled.
The first value reads the measure of a join that is a set as its least
value; the second is the sorted list of the values over every choice of an
element from each join. On a lattice the list is the first value alone.")
  (:method (structure &rest elements)
    (declare (ignore elements))
    (%no-method-applies 'interference (list structure)
                        '(hyperlattices/quantum-measure:quantum-measure-hyperlattice))))

(defgeneric make-decoherence-hyperlattice (hyperlattice functional &key check)
  (:documentation "Make a DECOHERENCE-HYPERLATTICE from the bounded HYPERLATTICE and
FUNCTIONAL, a function of two elements or an alist from conses (x . y) to
values, every value a rational or a complex rational such as #C(1/2 -1/3).
With CHECK (the default) the hyperlattice axioms, Hermitian symmetry, additivity
in each argument on disjoint pairs (for every element of their join, with
D(0, z) = 0) and the axioms of the quantum measure mu(x) = D(x, x) under
reading :EVERY are verified, and an AXIOM-VIOLATION is signalled on failure.
Given a LATTICE, it returns a DECOHERENCE-LATTICE.")
  (:method (hyperlattice functional &key check)
    (declare (ignore functional check))
    (%no-method-applies 'make-decoherence-hyperlattice (list hyperlattice)
                        '(hyperlattices/hyperlattice:hyperlattice))))

(defgeneric decoherence-functional-p (hyperlattice functional)
  (:documentation "True when FUNCTIONAL, given as for MAKE-DECOHERENCE-HYPERLATTICE, is a
decoherence functional on the bounded HYPERLATTICE. The second value is
(AXIOM . WITNESSES) for the first axiom that fails.")
  (:method (hyperlattice functional)
    (declare (ignore functional))
    (%no-method-applies 'decoherence-functional-p (list hyperlattice)
                        '(hyperlattices/hyperlattice:hyperlattice))))

(defgeneric decoherence (structure x y)
  (:documentation "The value D(X, Y) of the decoherence functional.")
  (:method (structure x y)
    (declare (ignore x y))
    (%no-method-applies 'decoherence (list structure)
                        '((or hyperlattices/quantum-measure:decoherence-hyperlattice
                              hyperlattices/quantum-hyperlattice:decoherence-quantum-hyperlattice)))))

(defgeneric strongly-positive-p (structure)
  (:documentation "True when the decoherence functional of STRUCTURE is strongly positive
(Martin, O'Connor and Sorkin, Phys. Rev. D 71 (2005) 024029, Definition 1):
every matrix [D(x_i, x_j)] over finitely many elements is positive
semidefinite, which holds exactly when the matrix over all the elements is.
It is an axiom of a DECOHERENCE-QUANTUM-LATTICE and of a
DECOHERENCE-QUANTUM-HYPERLATTICE. Checked in exact arithmetic. The second
value is a list of elements whose matrix has a negative determinant, or NIL.")
  (:method (structure)
    (%no-method-applies 'strongly-positive-p (list structure)
                        '((or hyperlattices/quantum-measure:decoherence-hyperlattice
                              hyperlattices/quantum-hyperlattice:decoherence-quantum-hyperlattice)))))

;;; Ortholattices

(defgeneric make-ortholattice (lattice orthocomplement &key check)
  (:documentation "Make an ORTHOLATTICE from LATTICE and ORTHOCOMPLEMENT, a function of an
element or an alist from elements to elements. With CHECK (the default) the
lattice axioms and those of an orthocomplement (x'' = x, x <= y implies
y' <= x', x meet x' = 0 and x join x' = 1) are verified, and an
AXIOM-VIOLATION is signalled on failure.")
  (:method (lattice orthocomplement &key check)
    (declare (ignore orthocomplement check))
    (%no-method-applies 'make-ortholattice (list lattice)
                        '(hyperlattices/lattice:lattice))))

(defgeneric make-orthomodular-lattice (lattice orthocomplement &key check)
  (:documentation "Make an ORTHOMODULAR-LATTICE from LATTICE and ORTHOCOMPLEMENT, given as for
MAKE-ORTHOLATTICE. With CHECK (the default) the orthomodular law, x <= y
implies y = x join (x' meet y), is verified too.")
  (:method (lattice orthocomplement &key check)
    (declare (ignore orthocomplement check))
    (%no-method-applies 'make-orthomodular-lattice (list lattice)
                        '(hyperlattices/lattice:lattice))))

(defgeneric orthocomplement (structure x)
  (:documentation "The orthocomplement X' of the element X.")
  (:method (structure x)
    (declare (ignore x))
    (%no-method-applies 'orthocomplement (list structure)
                        '((or hyperlattices/ortholattice:ortholattice
                              hyperlattices/orthomodular-hyperlattice:orthomodular-hyperlattice)))))

(defgeneric orthogonal-p (structure x y)
  (:documentation "True when X <= Y'. The relation is symmetric, and the zero is orthogonal to
every element.")
  (:method (structure x y)
    (declare (ignore x y))
    (%no-method-applies 'orthogonal-p (list structure)
                        '((or hyperlattices/ortholattice:ortholattice
                              hyperlattices/orthomodular-hyperlattice:orthomodular-hyperlattice)))))

(defgeneric commutes-p (structure x y)
  (:documentation "True when X commutes with Y: X = (X meet Y) join (X meet Y'). In an
orthomodular lattice, and only there, the relation is symmetric. In an
orthomodular hyperlattice the join is that of its MEET-LATTICE.")
  (:method (structure x y)
    (declare (ignore x y))
    (%no-method-applies 'commutes-p (list structure)
                        '((or hyperlattices/ortholattice:ortholattice
                              hyperlattices/orthomodular-hyperlattice:orthomodular-hyperlattice)))))

(defgeneric orthomodular-p (structure)
  (:documentation "True when STRUCTURE satisfies the orthomodular law. The second value is a
list of two elements x <= y with y /= x join (x' meet y), or NIL.")
  (:method (structure)
    (%no-method-applies 'orthomodular-p (list structure)
                        '(hyperlattices/ortholattice:ortholattice))))

(defgeneric blocks (structure)
  (:documentation "The blocks of STRUCTURE, its maximal Boolean subalgebras, each a list of
elements in carrier order. In a quantum lattice a block is a context: the
events that one measurement can decide.")
  (:method (structure)
    (%no-method-applies 'blocks (list structure)
                        '(hyperlattices/ortholattice:orthomodular-lattice))))

(defgeneric orthocomplementations (lattice)
  (:documentation "Every orthocomplement that LATTICE admits, each an alist of
(element . orthocomplement) in carrier order, as MAKE-ORTHOLATTICE takes it.
NIL when there is none. The search is exhaustive.")
  (:method (lattice)
    (%no-method-applies 'orthocomplementations (list lattice)
                        '(hyperlattices/lattice:lattice))))

;;; Orthomodular hyperlattices

(defgeneric make-orthomodular-hyperlattice (hyperlattice orthocomplement &key check)
  (:documentation "Make an ORTHOMODULAR-HYPERLATTICE from the bounded HYPERLATTICE and
ORTHOCOMPLEMENT, a function of an element or an alist from elements to
elements. With CHECK (the default) these are verified, and an AXIOM-VIOLATION
is signalled on failure: the hyperlattice axioms, that it is strong, that
ORTHOCOMPLEMENT makes the lattice of the meet orthomodular, and that x join y
holds the least upper bound of x and y whenever x <= y'. Given a LATTICE, it
returns an ORTHOMODULAR-LATTICE.")
  (:method (hyperlattice orthocomplement &key check)
    (declare (ignore orthocomplement check))
    (%no-method-applies 'make-orthomodular-hyperlattice (list hyperlattice)
                        '(hyperlattices/hyperlattice:hyperlattice))))

(defgeneric superposition-hyperlattice (lattice &key check)
  (:documentation "The strong hyperlattice on the modular LATTICE with the hyperjoin of Nakano:
x join y = { z : x u z = y u z = x u y }, for the join x u y of LATTICE, and
LATTICE's own meet. When LATTICE is an ORTHOMODULAR-LATTICE the result is an
ORTHOMODULAR-HYPERLATTICE, which keeps its state or decoherence functional,
and for x <= y' the elements of x join y other than x u y commute with neither
x nor y: where the elements are events of a quantum system, they are
superpositions. Signals HYPERLATTICE-ERROR when LATTICE is not modular, since
the hyperjoin is then not associative.")
  (:method (lattice &key check)
    (declare (ignore check))
    (%no-method-applies 'superposition-hyperlattice (list lattice)
                        '(hyperlattices/lattice:lattice))))

(defgeneric meet-lattice (structure)
  (:documentation "The orthomodular lattice of the meet of STRUCTURE: the same elements, order
and orthocomplement, with the least upper bound for its join. That of a
quantum hyperlattice is a quantum lattice with the same state, or the same
decoherence functional. An ORTHOMODULAR-LATTICE is its own.")
  (:method (structure)
    (%no-method-applies 'meet-lattice (list structure)
                        '(hyperlattices/orthomodular-hyperlattice:orthomodular-hyperlattice))))

;;; Quantum lattices

(defgeneric make-quantum-lattice (lattice state &key check)
  (:documentation "Make a QUANTUM-LATTICE from the orthomodular LATTICE and STATE, a function of
an element or an alist from elements to values, every value a rational. With
CHECK (the default) the axioms of an orthomodular lattice and of a state
(s(0) = 0, s(1) = 1, s >= 0, and s(x join y) = s(x) + s(y) when x <= y') are
verified, and an AXIOM-VIOLATION is signalled on failure.")
  (:method (lattice state &key check)
    (declare (ignore state check))
    (%no-method-applies 'make-quantum-lattice (list lattice)
                        '(hyperlattices/ortholattice:orthomodular-lattice))))

(defgeneric state-p (lattice state)
  (:documentation "True when STATE, given as for MAKE-QUANTUM-LATTICE, is a state on the
orthomodular LATTICE, or on an orthomodular hyperlattice, whose states are
those of its MEET-LATTICE. The second value is (AXIOM . WITNESSES) for the
first axiom that fails.")
  (:method (lattice state)
    (declare (ignore state))
    (%no-method-applies 'state-p (list lattice)
                        '(hyperlattices/orthomodular-hyperlattice:orthomodular-hyperlattice))))

(defgeneric find-state (lattice)
  (:documentation "A QUANTUM-LATTICE on the orthomodular LATTICE with some state, or NIL when it
has none, which is decided exactly. In that case the second value proves it:
an alist from sets of atoms, each the atoms of a block, to integers. The
atoms of a block have probabilities that sum to 1, so if a state existed, the
sum of the integers would be the sum, over the atoms, of the integers of the
blocks each is in, times its probability. But no atom's integers sum to a
negative number, and all the integers together do.")
  (:method (lattice)
    (%no-method-applies 'find-state (list lattice)
                        '(hyperlattices/ortholattice:orthomodular-lattice))))

(defgeneric mix-states (first second weight)
  (:documentation "The mixture of the states of FIRST and SECOND, two quantum lattices with the
same elements and operations, with the rational WEIGHT, from 0 to 1, on the
first: a QUANTUM-LATTICE with the state WEIGHT s1 + (1 - WEIGHT) s2. When both
carry a decoherence functional, so does the mixture. Two quantum hyperlattices
with the same join make a QUANTUM-HYPERLATTICE in the same way.")
  (:method (first second weight)
    (declare (ignore weight))
    (%no-method-applies 'mix-states (list first second)
                        '(hyperlattices/quantum-hyperlattice:quantum-hyperlattice
                          hyperlattices/quantum-hyperlattice:quantum-hyperlattice))))

(defgeneric estimate-state (lattice contexts)
  (:documentation "Estimate a state on the orthomodular LATTICE from samples. CONTEXTS is a
list with one alist for each measurement, from its outcomes to their counts;
the outcomes are non-zero elements, pairwise orthogonal, that join to the
unit. Returns a QUANTUM-LATTICE and a rational: the least number T for which
some state is within T of every relative frequency, the state being one such.
T is 0 exactly when the frequencies agree with a state, and so with each
other wherever two contexts share an outcome. A block that no context
measures leaves its atoms free. Signals HYPERLATTICE-ERROR when LATTICE has
no state.")
  (:method (lattice contexts)
    (declare (ignore contexts))
    (%no-method-applies 'estimate-state (list lattice)
                        '(hyperlattices/ortholattice:orthomodular-lattice))))

(defgeneric make-decoherence-quantum-lattice (lattice functional &key check)
  (:documentation "Make a DECOHERENCE-QUANTUM-LATTICE from the orthomodular LATTICE and
FUNCTIONAL, a function of two elements or an alist from conses (x . y) to
values, every value a rational or a complex rational. Its state is
s(x) = D(x, x). With CHECK (the default) the axioms of the state, Hermitian
symmetry, D(x, y) = 0 and additivity in each argument when x <= y', and
strong positivity are verified, and an AXIOM-VIOLATION is signalled on
failure. MAKE-DECOHERENCE-HYPERLATTICE is a different postulate, additive on
every pair with meet 0, for Boolean lattices such as sets of histories.")
  (:method (lattice functional &key check)
    (declare (ignore functional check))
    (%no-method-applies 'make-decoherence-quantum-lattice (list lattice)
                        '(hyperlattices/ortholattice:orthomodular-lattice))))

(defgeneric conditional-quasiprobability (structure x given)
  (:documentation "D(X, GIVEN) / D(GIVEN, GIVEN), a complex rational: the conditional form of the
Kirkwood-Dirac quasiprobability (Arvidsson-Shukur et al., New J. Phys. 26
(2024) 121201, eq. (25)). It adds over orthogonal X, is 1 for X >= GIVEN and
0 for X orthogonal to GIVEN, and where X and GIVEN commute it is the ordinary
conditional probability. Elsewhere it need not lie between 0 and 1.
Exchanging X and GIVEN conjugates D, so Bayes' rule takes a conjugate too.
Signals HYPERLATTICE-ERROR when GIVEN has probability 0.")
  (:method (structure x given)
    (declare (ignore x given))
    (%no-method-applies 'conditional-quasiprobability (list structure)
                        '(hyperlattices/quantum-hyperlattice:decoherence-quantum-hyperlattice))))

(defgeneric born-lattice (lattice projectors density &key check)
  (:documentation "The DECOHERENCE-QUANTUM-LATTICE on the orthomodular LATTICE with
D(x, y) = tr(P_x DENSITY P_y), whose state is the Born rule tr(P_x DENSITY).
PROJECTORS is a function of an atom or an alist from atoms to matrices, and
DENSITY a density matrix; every matrix is a square array of rationals or
complex rationals. Orthogonal atoms must have orthogonal projectors, the
projectors of the atoms of a block must sum to the identity, and the
projectors must be ordered as the elements are; otherwise a
HYPERLATTICE-ERROR is signalled. That the projector of a meet is the meet of
the projectors is not checked.")
  (:method (lattice projectors density &key check)
    (declare (ignore projectors density check))
    (%no-method-applies 'born-lattice (list lattice)
                        '(hyperlattices/ortholattice:orthomodular-lattice))))

(defgeneric representing-density-matrix (lattice projectors)
  (:documentation "A density matrix R with tr(P_x R) = s(x) for every element x of the quantum
LATTICE, and with tr(P_x R P_y) = D(x, y) too when it carries a decoherence
functional, for PROJECTORS given as for BORN-LATTICE. The second value says
what is known: :UNIQUE when R is the only one, :FOUND when there may be
others, and, with NIL in place of R, :NONE when there is none and :UNKNOWN
when the method can't tell. It always can for matrices of size 2, and
whenever the values of the state or of D leave no freedom in R. When it
can't, BORN-LATTICE checks a density matrix of your own.")
  (:method (lattice projectors)
    (declare (ignore projectors))
    (%no-method-applies 'representing-density-matrix (list lattice)
                        '(hyperlattices/quantum-lattice:quantum-lattice))))

;;; Quantum hyperlattices

(defgeneric make-quantum-hyperlattice (hyperlattice state &key check)
  (:documentation "Make a QUANTUM-HYPERLATTICE from the orthomodular HYPERLATTICE and STATE, given
as for MAKE-QUANTUM-LATTICE. With CHECK (the default) the axioms of an
orthomodular hyperlattice and of a state of its MEET-LATTICE are verified, and
an AXIOM-VIOLATION is signalled on failure. The state is read at the join of
that lattice, so the other elements of a join put no condition on it. Given an
ORTHOMODULAR-LATTICE, it returns a QUANTUM-LATTICE.")
  (:method (hyperlattice state &key check)
    (declare (ignore state check))
    (%no-method-applies 'make-quantum-hyperlattice (list hyperlattice)
                        '(hyperlattices/orthomodular-hyperlattice:orthomodular-hyperlattice))))

(defgeneric make-decoherence-quantum-hyperlattice (hyperlattice functional &key check)
  (:documentation "Make a DECOHERENCE-QUANTUM-HYPERLATTICE from the orthomodular HYPERLATTICE and
FUNCTIONAL, given as for MAKE-DECOHERENCE-QUANTUM-LATTICE and with the same
axioms, asked of its MEET-LATTICE. With CHECK (the default) they are verified,
and an AXIOM-VIOLATION is signalled on failure. Given an ORTHOMODULAR-LATTICE,
it returns a DECOHERENCE-QUANTUM-LATTICE.")
  (:method (hyperlattice functional &key check)
    (declare (ignore functional check))
    (%no-method-applies 'make-decoherence-quantum-hyperlattice (list hyperlattice)
                        '(hyperlattices/orthomodular-hyperlattice:orthomodular-hyperlattice))))

;;; Every type: elements compared and joins tested without listing them

(defgeneric equal-elements-p (structure x y)
  (:documentation "True when X and Y are the same element of STRUCTURE. In a finite structure
that is what the test of its carrier says; two projections are the same when
they have the same range.")
  (:method (structure x y)
    (declare (ignore x y))
    (%no-method-applies 'equal-elements-p (list structure)
                        '((or hyperlattices/hyperstructure:hyperstructure
                              hyperlattices/preordered-set:preordered-set
                              hyperlattices/projection-hyperlattice:projection-index)))))

(defgeneric in-join-p (structure z x y)
  (:documentation "True when Z is one of the elements of X join Y. It answers for a join with
infinitely many elements too, which JOIN-SET cannot list.")
  (:method (structure z x y)
    (declare (ignore z x y))
    (%no-method-applies 'in-join-p (list structure)
                        '(hyperlattices/hyperstructure:hyperstructure))))

;;; Encodings of a basis
;;;
;;; An encoding is a class whose instances hold a list of vectors of one space,
;;; the tensor product of factors of given dimensions. It takes part in every
;;; operation on projections and states by specializing these functions.

(defparameter *a-basis*
  '(or hyperlattices/tensor-train:tensor-train hyperlattices/flat-basis:flat-basis)
  "The type of an encoded basis, in one of the encodings of this library.")

(defparameter *an-encoding*
  '(member hyperlattices/tensor-train:tensor-train hyperlattices/flat-basis:flat-basis)
  "The type of the name of one of them.")

(defgeneric encode-basis (encoding factors vectors)
  (:documentation "The list VECTORS in ENCODING, the name of its class. FACTORS is a list of
positive integers, the dimensions of the factors from left to right, and each
vector a sequence of as many rationals or complex rationals as their product,
the index of the last factor changing fastest. The vectors may be dependent.")
  (:method (encoding factors vectors)
    (declare (ignore factors vectors))
    (%no-method-applies 'encode-basis (list encoding)
                        (list *an-encoding*))))

(defgeneric encode-product (encoding factors vectors)
  (:documentation "The one vector in ENCODING that is the tensor product of VECTORS, a list with
one vector for each of FACTORS. It never lists the entries of the product.")
  (:method (encoding factors vectors)
    (declare (ignore factors vectors))
    (%no-method-applies 'encode-product (list encoding)
                        (list *an-encoding*))))

(defgeneric decode-basis (basis)
  (:documentation "A fresh list of the vectors of BASIS, each a list of all its entries.")
  (:method (basis)
    (%no-method-applies 'decode-basis (list basis) (list *a-basis*))))

(defgeneric factor-dimensions (object)
  (:documentation "The list of the dimensions of the factors of the space of OBJECT, from left to
right: an encoded basis, a linear map, a projection, or a PROJECTION-HYPERLATTICE.")
  (:method (object)
    (%no-method-applies 'factor-dimensions (list object)
                        '((or hyperlattices/tensor-train:tensor-train
                              hyperlattices/flat-basis:flat-basis
                              hyperlattices/linear-map:linear-map
                              hyperlattices/projection-hyperlattice:projection
                              hyperlattices/projection-hyperlattice:projection-structure)))))

(defgeneric basis-size (basis)
  (:documentation "The number of vectors in BASIS.")
  (:method (basis)
    (%no-method-applies 'basis-size (list basis) (list *a-basis*))))

(defgeneric cut-sizes (basis)
  (:documentation "The size of the cut of the tensor train BASIS after each factor but the last.
In canonical form that is the dimension of the space that the parts to the
right of the cut span. The entries of the train grow with the square of it.")
  (:method (basis)
    (%no-method-applies 'cut-sizes (list basis) (list *a-basis*))))

(defgeneric canonical-form (basis)
  (:documentation "The basis of the span of BASIS that depends on the span alone, so that two
lists of vectors with the same span have equal canonical forms. Vectors that
depend on others are dropped.")
  (:method (basis)
    (%no-method-applies 'canonical-form (list basis) (list *a-basis*))))

(defgeneric basis-equal-p (first second)
  (:documentation "True when FIRST and SECOND, two bases in canonical form, have the same span.")
  (:method (first second)
    (%no-method-applies 'basis-equal-p (list first second)
                        (list *a-basis*
                              *a-basis*))))

(defgeneric append-bases (first second)
  (:documentation "The vectors of FIRST followed by those of SECOND, of the same space.")
  (:method (first second)
    (%no-method-applies 'append-bases (list first second)
                        (list *a-basis*
                              *a-basis*))))

(defgeneric combine-basis (weights basis)
  (:documentation "One vector for each row of the matrix WEIGHTS: the sum of the vectors of BASIS
with that row as their weights.")
  (:method (weights basis)
    (%no-method-applies 'combine-basis (list weights basis)
                        (list '(array * (* *)) *a-basis*))))

(defgeneric inner-products (first second)
  (:documentation "The matrix of the inner products of the vectors of FIRST, one for each row,
with those of SECOND, conjugate linear in the first.")
  (:method (first second)
    (%no-method-applies 'inner-products (list first second)
                        (list *a-basis*
                              *a-basis*))))

(defgeneric tensor-basis (first second)
  (:documentation "The tensor product of each vector of FIRST with each of SECOND, those with the
first vector of FIRST coming first. The factors of FIRST come before those of
SECOND.")
  (:method (first second)
    (%no-method-applies 'tensor-basis (list first second)
                        (list *a-basis*
                              *a-basis*))))

(defgeneric write-basis (basis sink)
  (:documentation "Send BASIS to the function SINK, one octet at a call. Return BASIS.")
  (:method (basis sink)
    (declare (ignore sink))
    (%no-method-applies 'write-basis (list basis) (list *a-basis*))))

(defgeneric read-basis (encoding source)
  (:documentation "The basis in ENCODING that WRITE-BASIS sent, from the function SOURCE, which
returns the next octet at each call.")
  (:method (encoding source)
    (declare (ignore source))
    (%no-method-applies 'read-basis (list encoding)
                        (list *an-encoding*))))

;;; Projection hyperlattices

(defgeneric make-projection-hyperlattice (factors &key encoding)
  (:documentation "The PROJECTION-HYPERLATTICE of all projections on a complex space. FACTORS is
its dimension, or the list of the dimensions of its factors, such as (2 2 2)
for three qubits. ENCODING names the class that keeps their bases. Vectors have
rational and complex rational entries. No axiom is checked, since they hold for
every dimension.")
  (:method (factors &key encoding)
    (declare (ignore encoding))
    (%no-method-applies 'make-projection-hyperlattice (list factors) '((or integer list)))))

(defgeneric make-projection-lattice (factors &key encoding)
  (:documentation "The PROJECTION-LATTICE of the same projections, with the span for its join.
The arguments are those of MAKE-PROJECTION-HYPERLATTICE.")
  (:method (factors &key encoding)
    (declare (ignore encoding))
    (%no-method-applies 'make-projection-lattice (list factors) '((or integer list)))))

(defgeneric product-vector (structure vectors)
  (:documentation "The tensor product of VECTORS, one for each factor of STRUCTURE, encoded for
it. It can be given wherever a vector is asked for, and its size grows with the
number of factors, not with the dimension.")
  (:method (structure vectors)
    (declare (ignore vectors))
    (%no-method-applies 'product-vector (list structure)
                        '(hyperlattices/projection-hyperlattice:projection-structure))))

(defgeneric superpose (structure weights vectors)
  (:documentation "The sum of VECTORS with WEIGHTS, encoded for STRUCTURE. A vector is a sequence
of all its entries, or already encoded.")
  (:method (structure weights vectors)
    (declare (ignore weights vectors))
    (%no-method-applies 'superpose (list structure)
                        '(hyperlattices/projection-hyperlattice:projection-structure))))

(defgeneric projection-onto (structure vectors)
  (:documentation "The projection of STRUCTURE onto the span of VECTORS, a list of vectors as for
SUPERPOSE, or one encoded basis. They need not be normalized, orthogonal or
independent.")
  (:method (structure vectors)
    (declare (ignore vectors))
    (%no-method-applies 'projection-onto (list structure)
                        '(hyperlattices/projection-hyperlattice:projection-structure))))

(defgeneric projection-rank (projection)
  (:documentation "The dimension of the range of PROJECTION.")
  (:method (projection)
    (%no-method-applies 'projection-rank (list projection)
                        '(hyperlattices/projection-hyperlattice:projection))))

(defgeneric projection-basis (projection)
  (:documentation "A list of vectors that are a basis of the range of PROJECTION, each with all
its entries. It depends on the range alone. They are not normalized, since that
needs square roots, and need not be orthogonal.")
  (:method (projection)
    (%no-method-applies 'projection-basis (list projection)
                        '(hyperlattices/projection-hyperlattice:projection))))

(defgeneric projection-matrix (projection)
  (:documentation "The matrix of PROJECTION, with as many rows as the dimension of the space.")
  (:method (projection)
    (%no-method-applies 'projection-matrix (list projection)
                        '(hyperlattices/projection-hyperlattice:projection))))

(defgeneric associativity-witness (structure x y w z)
  (:documentation "For Z in U join W with some U in X join Y, a V in Y join W with Z in X join V:
the meet of the span of Y and W with the span of X and Z. It shows that the
superposition join is associative at these elements.")
  (:method (structure x y w z)
    (declare (ignore x y w z))
    (%no-method-applies 'associativity-witness (list structure)
                        '(hyperlattices/projection-hyperlattice:projection-structure))))

(defgeneric write-element (structure element sink)
  (:documentation "Send ELEMENT to the function SINK, one octet at a call. Return ELEMENT.")
  (:method (structure element sink)
    (declare (ignore element sink))
    (%no-method-applies 'write-element (list structure)
                        '(hyperlattices/projection-hyperlattice:projection-structure))))

(defgeneric read-element (structure source)
  (:documentation "The element of STRUCTURE that WRITE-ELEMENT sent, from the function SOURCE,
which returns the next octet at each call.")
  (:method (structure source)
    (declare (ignore source))
    (%no-method-applies 'read-element (list structure)
                        '(hyperlattices/projection-hyperlattice:projection-structure))))

(defgeneric element-key (structure element)
  (:documentation "A positive integer that belongs to ELEMENT alone among the elements of
STRUCTURE.")
  (:method (structure element)
    (declare (ignore element))
    (%no-method-applies 'element-key (list structure)
                        '(hyperlattices/projection-hyperlattice:projection-structure))))

(defgeneric make-projection-index (structure)
  (:documentation "An empty PROJECTION-INDEX for projections of STRUCTURE.")
  (:method (structure)
    (%no-method-applies 'make-projection-index (list structure)
                        '(hyperlattices/projection-hyperlattice:projection-structure))))

(defgeneric index-structure (index)
  (:documentation "The PROJECTION-HYPERLATTICE whose projections INDEX stores.")
  (:method (index)
    (%no-method-applies 'index-structure (list index)
                        '(hyperlattices/projection-hyperlattice:projection-index))))

(defgeneric store-element (index x)
  (:documentation "Store the projection X in INDEX unless it is there. Return its position, and
true when it is new. Positions count from 0 and never change.")
  (:method (index x)
    (declare (ignore x))
    (%no-method-applies 'store-element (list index)
                        '(hyperlattices/projection-hyperlattice:projection-index))))

(defgeneric stored-position (index x)
  (:documentation "The position of the projection X in INDEX, or NIL when it is not stored.")
  (:method (index x)
    (declare (ignore x))
    (%no-method-applies 'stored-position (list index)
                        '(hyperlattices/projection-hyperlattice:projection-index))))

(defgeneric stored-element (index position)
  (:documentation "The projection at POSITION in INDEX.")
  (:method (index position)
    (declare (ignore position))
    (%no-method-applies 'stored-element (list index)
                        '(hyperlattices/projection-hyperlattice:projection-index))))

;;; States on projection hyperlattices

(defgeneric make-projection-quantum-hyperlattice (structure state)
  (:documentation "The projections of STRUCTURE with STATE, a PROJECTION-QUANTUM-HYPERLATTICE, or a
PROJECTION-QUANTUM-LATTICE when STRUCTURE is a PROJECTION-LATTICE. STATE is one
of three things: a density matrix, as an array of rationals and complex
rationals; a mixture, as a list of conses of a weight and a vector, with
rational weights that add up to 1; or one vector that PRODUCT-VECTOR or
SUPERPOSE returned, for a pure state. Vectors need not be normalized. Signals
HYPERLATTICE-ERROR for anything else.")
  (:method (structure state)
    (declare (ignore state))
    (%no-method-applies 'make-projection-quantum-hyperlattice (list structure)
                        '(hyperlattices/projection-hyperlattice:projection-structure))))

(defgeneric density-matrix (structure)
  (:documentation "The density matrix of the state of STRUCTURE, with as many rows as the
dimension of the space.")
  (:method (structure)
    (%no-method-applies 'density-matrix (list structure)
                        '((or hyperlattices/projection-hyperlattice:projection-quantum-hyperlattice
                              hyperlattices/projection-hyperlattice:projection-quantum-lattice)))))

(defgeneric state-support (structure)
  (:documentation "The projection onto the range of the density matrix of STRUCTURE: the least
event that is certain. Its rank is 1 exactly for a pure state.")
  (:method (structure)
    (%no-method-applies 'state-support (list structure)
                        '((or hyperlattices/projection-hyperlattice:projection-quantum-hyperlattice
                              hyperlattices/projection-hyperlattice:projection-quantum-lattice)))))

(defgeneric purity (structure)
  (:documentation "tr(R R) for the density matrix R of STRUCTURE: 1 for a pure state, and less
for a mixed one.")
  (:method (structure)
    (%no-method-applies 'purity (list structure)
                        '((or hyperlattices/projection-hyperlattice:projection-quantum-hyperlattice
                              hyperlattices/projection-hyperlattice:projection-quantum-lattice)))))

(defgeneric equal-states-p (first second)
  (:documentation "True when FIRST and SECOND have the same density matrix.")
  (:method (first second)
    (%no-method-applies 'equal-states-p (list first second)
                        '((or hyperlattices/projection-hyperlattice:projection-quantum-hyperlattice
                              hyperlattices/projection-hyperlattice:projection-quantum-lattice)
                          (or hyperlattices/projection-hyperlattice:projection-quantum-hyperlattice
                              hyperlattices/projection-hyperlattice:projection-quantum-lattice)))))

(defgeneric conditional-state (structure given)
  (:documentation "STRUCTURE with the state after the event GIVEN was found: X R X / tr(X R), for
the density matrix R and the projection X = GIVEN. Below GIVEN its
probabilities are those of STRUCTURE divided by that of GIVEN. Signals
HYPERLATTICE-ERROR when GIVEN has probability 0.")
  (:method (structure given)
    (declare (ignore given))
    (%no-method-applies 'conditional-state (list structure)
                        '((or hyperlattices/projection-hyperlattice:projection-quantum-hyperlattice
                              hyperlattices/projection-hyperlattice:projection-quantum-lattice)))))

;;; Composites of quantum systems

(defgeneric split-basis (basis count)
  (:documentation "Two bases for the factors of BASIS before COUNT and for the others. With R
vectors in the second, vector i of BASIS is the sum over k below R of the
tensor product of vector i R + k of the first with vector k of the second.
COUNT is at least 1 and less than the number of factors.")
  (:method (basis count)
    (declare (ignore count))
    (%no-method-applies 'split-basis (list basis) (list *a-basis*))))

(defgeneric tensor-product (first second)
  (:documentation "The composite of FIRST and SECOND, with the factors of FIRST before those of
SECOND. For two projection hyperlattices it is that of the tensor product of
their spaces, and in the product of their states when both have one, which
describes independent systems. For two projections P and Q it is the event \"P
of the first system and Q of the second\"; with the TOP of one system in place
of P or Q, it is an event of the other alone.")
  (:method (first second)
    (%no-method-applies 'tensor-product (list first second)
                        '((or hyperlattices/projection-hyperlattice:projection
                              hyperlattices/projection-hyperlattice:projection-structure)
                          (or hyperlattices/projection-hyperlattice:projection
                              hyperlattices/projection-hyperlattice:projection-structure)))))

(defgeneric reduced-state (structure positions)
  (:documentation "The state that STRUCTURE gives to a part of its system: a structure on the
factors at POSITIONS alone, an increasing list of numbers counted from 0, with
the partial trace of the density matrix over the other factors. It gives an
event P of the part the probability that STRUCTURE gives P together with
anything of the rest.")
  (:method (structure positions)
    (declare (ignore positions))
    (%no-method-applies 'reduced-state (list structure)
                        '((or hyperlattices/projection-hyperlattice:projection-quantum-hyperlattice
                              hyperlattices/projection-hyperlattice:projection-quantum-lattice)))))

(defgeneric draw-values (structure positions number split)
  (:documentation "What NUMBER measurements find, each of them in the state of STRUCTURE, when each
looks at the value of every factor at POSITIONS, an increasing list of numbers counted from 0:
the values 0, 1 and so on stand for the basis vectors of a factor. Returns a fresh list of
conses (VALUES . COUNT), one for each list of values that is found, in increasing order, with
how many of the measurements find it. STRUCTURE keeps its state.
No chance is in the library. SPLIT is a function of a positive integer N and a list of
probabilities, which add up to 1. It decides how many of N independent draws find each of as
many values, and returns the list of these numbers. It is called only where more than one value
is possible, for the first factor first. Signals HYPERLATTICE-ERROR for wrong POSITIONS and for
an answer of SPLIT that can't be.")
  (:method (structure positions number split)
    (declare (ignore positions number split))
    (%no-method-applies 'draw-values (list structure)
                        '((or hyperlattices/projection-hyperlattice:projection-quantum-hyperlattice
                              hyperlattices/projection-hyperlattice:projection-quantum-lattice)))))

(defgeneric schmidt-ranks (object)
  (:documentation "For a pure state or a projection of rank 1, the Schmidt rank at the cut after
each factor but the last: the least number of product vectors, one part on each
side of the cut, whose sum the vector is. It is entangled across a cut exactly
when that is more than 1. Signals HYPERLATTICE-ERROR at any other rank.")
  (:method (object)
    (%no-method-applies 'schmidt-ranks (list object)
                        '((or hyperlattices/projection-hyperlattice:projection
                              hyperlattices/projection-hyperlattice:projection-quantum-hyperlattice
                              hyperlattices/projection-hyperlattice:projection-quantum-lattice)))))

;;; Exact numbers with the root of 2

(defparameter *an-exact-number* '(or number hyperlattices/root-two:root-two-number)
  "The type that the arguments of the functions on exact numbers have.")

(defgeneric exact-rational-part (number)
  (:documentation "The part p of NUMBER = p + q times the root of 2, for a rational, a complex
rational or a ROOT-TWO-NUMBER: a rational or a complex rational. A float is a TYPE-ERROR here and
in every function on exact numbers.")
  (:method (number)
    (%no-method-applies 'exact-rational-part (list number) (list *an-exact-number*))))

(defgeneric exact-root-part (number)
  (:documentation "The part q of NUMBER = p + q times the root of 2, which is 0 for a rational or a
complex rational.")
  (:method (number)
    (%no-method-applies 'exact-root-part (list number) (list *an-exact-number*))))

(defgeneric exact-sum (x y)
  (:documentation "X + Y, for rationals, complex rationals and ROOT-TWO-NUMBERs. Like the results of
the other functions on them it is a ROOT-TWO-NUMBER only when it needs the root of 2.")
  (:method (x y)
    (%no-method-applies 'exact-sum (list x y) (list *an-exact-number* *an-exact-number*))))

(defgeneric exact-difference (x y)
  (:documentation "X - Y, for numbers as in EXACT-SUM.")
  (:method (x y)
    (%no-method-applies 'exact-difference (list x y) (list *an-exact-number* *an-exact-number*))))

(defgeneric exact-product (x y)
  (:documentation "X times Y, for numbers as in EXACT-SUM.")
  (:method (x y)
    (%no-method-applies 'exact-product (list x y) (list *an-exact-number* *an-exact-number*))))

(defgeneric exact-quotient (x y)
  (:documentation "X / Y, for numbers as in EXACT-SUM. Signals DIVISION-BY-ZERO when Y is 0.")
  (:method (x y)
    (%no-method-applies 'exact-quotient (list x y) (list *an-exact-number* *an-exact-number*))))

(defgeneric exact-conjugate (x)
  (:documentation "The complex conjugate of X, a number as in EXACT-SUM.")
  (:method (x)
    (%no-method-applies 'exact-conjugate (list x) (list *an-exact-number*))))

(defgeneric exact-equal-p (x y)
  (:documentation "True when X and Y, numbers as in EXACT-SUM, are equal. = takes no
ROOT-TWO-NUMBER, and EQUALP tells two of them apart that are equal.")
  (:method (x y)
    (%no-method-applies 'exact-equal-p (list x y) (list *an-exact-number* *an-exact-number*))))

(defgeneric exact-sign (x)
  (:documentation "-1, 0 or 1, the sign of the real number X, a rational or a ROOT-TWO-NUMBER.
It is exact, however near to 0 X is.")
  (:method (x)
    (%no-method-applies 'exact-sign (list x) (list *an-exact-number*))))

(defgeneric exact-less-p (x y)
  (:documentation "True when X < Y, for two real numbers as in EXACT-SIGN.")
  (:method (x y)
    (%no-method-applies 'exact-less-p (list x y) (list *an-exact-number* *an-exact-number*))))

(defgeneric exact-floor (x)
  (:documentation "The greatest integer that is at most the real number X, as in EXACT-SIGN, and as
a second value what X has above it.")
  (:method (x)
    (%no-method-applies 'exact-floor (list x) (list *an-exact-number*))))

(defgeneric exact-float (x &optional prototype)
  (:documentation "A float near X, a number as in EXACT-SUM, or a complex number of two of them, in
the format of PROTOTYPE, which is a double float unless it is given. For showing a result: nothing
in the library computes with floats.")
  (:method (x &optional prototype)
    (declare (ignore prototype))
    (%no-method-applies 'exact-float (list x) (list *an-exact-number*))))

;;; Linear maps

(defgeneric make-linear-map (factors terms)
  (:documentation "The linear map of a tensor product of spaces to itself that is the sum of
TERMS. FACTORS is a list of the dimensions of the spaces, or one dimension. A
term is a list of conses of the position of a factor, counted from 0, and a
square matrix of rationals and complex rationals, and stands for the tensor
product of its matrices with 1 on every other factor. So the term () is the
identity, and no terms at all are the map to 0.")
  (:method (factors terms)
    (declare (ignore terms))
    (%no-method-applies 'make-linear-map (list factors) '((or integer list)))))

(defgeneric linear-map-terms (map)
  (:documentation "The terms of MAP, a list as MAKE-LINEAR-MAP takes it. Don't change it, nor its
matrices.")
  (:method (map)
    (%no-method-applies 'linear-map-terms (list map) '(hyperlattices/linear-map:linear-map))))

(defgeneric unitary-factor (map)
  (:documentation "The number c > 0 with U* U = c for the linear MAP U, or NIL when there is none.
U is then a unitary map times the root of c, which no projection shows. These are
the linear maps that keep the orthocomplement of the projections, besides their
order, meet, span and superposition join.")
  (:method (map)
    (%no-method-applies 'unitary-factor (list map) '(hyperlattices/linear-map:linear-map))))

(defgeneric place-linear-map (map positions factors)
  (:documentation "The linear MAP on some of FACTORS, a list of dimensions, with 1 on the others.
POSITIONS lists where the factors of MAP go, in their order, each position counted from
0. The new map has the UNITARY-FACTOR of MAP, which is computed only once however often
MAP is placed.")
  (:method (map positions factors)
    (declare (ignore positions factors))
    (%no-method-applies 'place-linear-map (list map) '(hyperlattices/linear-map:linear-map))))

(defgeneric transform-basis (map basis)
  (:documentation "The images of the vectors of BASIS under the linear MAP, exactly and in their
order, in the encoding of BASIS. They need not be in canonical form, nor
independent. An encoding has a method for its own bases.")
  (:method (map basis)
    (%no-method-applies 'transform-basis (list map basis)
                        (list 'hyperlattices/linear-map:linear-map *a-basis*))))

(defgeneric transform (map object)
  (:documentation "The image of OBJECT under the linear MAP K.
For a projection it is the projection onto the image of its range, and K must have
a UNITARY-FACTOR. For a structure with the density matrix R it is the same
structure with the state K R K* / tr(K R K*), and a second value, that trace. The
trace is the UNITARY-FACTOR when there is one. For a projection K it is the
probability of K, and the state is that of CONDITIONAL-STATE. Signals
HYPERLATTICE-ERROR for a projection when K has no UNITARY-FACTOR, and for a state
that K takes to 0.")
  (:method (map object)
    (%no-method-applies 'transform (list map object)
                        '(hyperlattices/linear-map:linear-map
                          (or hyperlattices/projection-hyperlattice:projection
                              hyperlattices/projection-hyperlattice:projection-quantum-hyperlattice
                              hyperlattices/projection-hyperlattice:projection-quantum-lattice)))))

(defgeneric transform-in-turn (maps object)
  (:documentation "The image of OBJECT under each of the list MAPS, one after another, the first
of them first. It is what TRANSFORM gives for one map after another, in less time when there
are many. An element of MAPS is a linear map on the whole space of OBJECT, or a list (MAP
POSITION ...) of a linear map on fewer factors and of the position of each of them, for the map
that PLACE-LINEAR-MAP makes. For a structure with a state the second value is the product of
the traces, which is the trace of K R K* for the product K of all MAPS. Signals
HYPERLATTICE-ERROR for a projection when one of MAPS has no UNITARY-FACTOR, and for a state that
MAPS take to 0.")
  (:method (maps object)
    (%no-method-applies 'transform-in-turn (list maps object)
                        '(list
                          (or hyperlattices/projection-hyperlattice:projection
                              hyperlattices/projection-hyperlattice:projection-quantum-hyperlattice
                              hyperlattices/projection-hyperlattice:projection-quantum-lattice)))))
