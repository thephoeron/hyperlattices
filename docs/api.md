# HYPERLATTICES API reference

Generated from the docstrings of version 1.0.1 by `t/tools/api-reference.lisp`.
Every exported symbol of the packages `HYPERLATTICES` and
`HYPERLATTICES/PROBABILITY` is listed once.

## Conditions

### `hyperlattice-error`

*Condition*

Superclass of every error signalled by this library.

### `axiom-violation`

*Condition*, a subclass of `hyperlattice-error`

Signalled when a structure fails one of its axioms.
The witnesses are the elements for which the axiom fails.

### `axiom-violation-axiom`

*Function:* `(axiom-violation-axiom condition)`

Returns the axiom recorded in a condition of type axiom-violation.

### `axiom-violation-witnesses`

*Function:* `(axiom-violation-witnesses condition)`

Returns the witnesses recorded in a condition of type axiom-violation.

### `axiom-violation-structure`

*Function:* `(axiom-violation-structure condition)`

Returns the structure recorded in a condition of type axiom-violation.

### `not-an-element`

*Condition*, a subclass of `hyperlattice-error`

Signalled when an object that is not in the structure's carrier is passed
where an element is needed. The object is the stranger.

### `not-an-element-object`

*Function:* `(not-an-element-object condition)`

Returns the object recorded in a condition of type not-an-element.

### `not-single-valued`

*Condition*, a subclass of `hyperlattice-error`

Signalled by JOIN or MEET when the result is not exactly one element.
Use JOIN-SET or MEET-SET for the whole result.

## Classes

### `finite-hyperstructure`

*Class*

A finite carrier with two binary hyperoperations, JOIN and MEET.
Abstract: make instances with MAKE-LATTICE, MAKE-HYPERLATTICE, MAKE-SUPERLATTICE,
MAKE-M-HYPERLATTICE or one of the other constructors.

### `superlattice`

*Class*, a subclass of `finite-hyperstructure`

Join and meet are both hyperoperations, each idempotent, commutative and
associative, with absorption stated as membership (Mittas and Konstantinidou, 1989).

### `hyperlattice`

*Class*, a subclass of `superlattice`

Join hyperlattice: join is a hyperoperation and meet an ordinary operation
(Konstantinidou and Mittas, 1977; restated by Rasouli and Davvaz, 2010).

### `lattice`

*Class*, a subclass of `hyperlattice`

An ordinary lattice: join and meet are both single-valued.

### `m-hyperlattice`

*Class*, a subclass of `finite-hyperstructure`

Morgado hyperlattice: a preordered set in which x join y is the set of least
upper bounds of {x, y} and x meet y the set of greatest lower bounds, both
required to be non-empty (Morgado, Introducao a Teoria dos Reticulados).

## Constructors

### `make-lattice`

*Function:* `(make-lattice elements join meet &key (test 'equal) (check t))`

Make a LATTICE on ELEMENTS. JOIN and MEET are functions of two elements that
return an element. With CHECK (the default) the lattice axioms are verified
and an AXIOM-VIOLATION is signalled on failure. TEST is the carrier's
equality: EQ, EQL, EQUAL (default) or EQUALP.

### `make-hyperlattice`

*Function:* `(make-hyperlattice elements join meet &key (test 'equal) (check t) extra-axioms)`

Make a join HYPERLATTICE on ELEMENTS. JOIN returns a list of elements, MEET
returns one element. EXTRA-AXIOMS may name :STRONG or :KONSTANTINIDOU-MITTAS to
require those conditions too. See MAKE-LATTICE for TEST and CHECK.

### `make-superlattice`

*Function:* `(make-superlattice elements join meet &key (test 'equal) (check t) extra-axioms)`

Make a SUPERLATTICE on ELEMENTS. JOIN and MEET both return lists of elements.
See MAKE-LATTICE for TEST and CHECK.

### `make-m-hyperlattice`

*Function:* `(make-m-hyperlattice elements preorder &key (test 'equal) (check t))`

Make Morgado's M-HYPERLATTICE from the preorder PREORDER on ELEMENTS:
x join y is the set of least upper bounds of {x, y} and x meet y the set of
greatest lower bounds, where in a preorder there may be several equivalent
ones. CHECK verifies that PREORDER is a preorder and no join or meet is empty.

### `lattice-from-order`

*Function:* `(lattice-from-order elements leq &key (test 'equal) (check t))`

Make the LATTICE whose order is the partial order LEQ on ELEMENTS. Signals
an error if LEQ is not a partial order or some pair lacks a join or meet.

### `upset-hyperlattice`

*Function:* `(upset-hyperlattice lattice &key (check t))`

The HYPERLATTICE on LATTICE's elements with a join b = the set of elements
above the lattice join of a and b, and the lattice's own meet. This standard
example is strong and satisfies the Konstantinidou-Mittas axiom, and both are
checked.

### `direct-product`

*Function:* `(direct-product first second &key (check t))`

The direct product of FIRST and SECOND, with elements (a . b) and both
operations computed componentwise. The result is a LATTICE, HYPERLATTICE or
SUPERLATTICE according to the most specific class both factors share.

### `operation-from-table`

*Function:* `(operation-from-table elements rows &key (test 'equal))`

A function of two elements that reads its result from ROWS: the result for
the Ith and Jth elements of ELEMENTS is the Jth entry of the Ith row. Entries
are elements, or lists of elements for a hyperoperation.

## Carrier

### `elements`

*Function:* `(elements structure)`

A fresh list of STRUCTURE's elements, in index order.

### `cardinality`

*Function:* `(cardinality structure)`

Number of elements in STRUCTURE's carrier.

### `element-p`

*Function:* `(element-p structure object)`

True when OBJECT is an element of STRUCTURE.

## Operations

### `join-set`

*Function:* `(join-set structure a b)`

The list of elements in A join B.

### `meet-set`

*Function:* `(meet-set structure a b)`

The list of elements in A meet B.

### `join`

*Function:* `(join structure a b)`

The element A join B. Signals NOT-SINGLE-VALUED when the join is a set of
more than one element; use JOIN-SET in that case.

### `meet`

*Function:* `(meet structure a b)`

The element A meet B. Signals NOT-SINGLE-VALUED when the meet is a set of
more than one element; use MEET-SET in that case.

### `join-sets`

*Function:* `(join-sets structure as bs)`

The join of the lists of elements AS and BS: the union of a join b over them.

### `meet-sets`

*Function:* `(meet-sets structure as bs)`

The meet of the lists of elements AS and BS: the union of a meet b over them.

## Axioms

### `structure-axioms`

*Function:* `(structure-axioms structure)`

Every axiom STRUCTURE is required to satisfy: its class's, then its extras.

### `axiom-description`

*Function:* `(axiom-description axiom)`

A one-line description of the named AXIOM.

### `axiom-violations`

*Function:* `(axiom-violations structure &key (axioms
                                               (structure-axioms structure)))`

Check AXIOMS against STRUCTURE. Return a list of (AXIOM . WITNESSES), one
for each failing axiom, where WITNESSES are elements for which it fails.

### `valid-p`

*Function:* `(valid-p structure &key (axioms (structure-axioms structure)))`

True when STRUCTURE satisfies every one of AXIOMS.

### `check-axioms`

*Function:* `(check-axioms structure &key (axioms (structure-axioms structure)))`

Signal AXIOM-VIOLATION for the first of AXIOMS that STRUCTURE fails.
Return STRUCTURE otherwise.

### `strong-p`

*Function:* `(strong-p structure)`

True when y in x join y implies x meet y = x: a strong join hyperlattice
in the sense of Rasouli and Davvaz (2010). On any structure with commutative
join and meet this is the same condition as KONSTANTINIDOU-MITTAS-P.

### `konstantinidou-mittas-p`

*Function:* `(konstantinidou-mittas-p structure)`

True when x in x join y implies x meet y = y, the fifth axiom of
Konstantinidou and Mittas (1977). Equivalent to STRONG-P whenever join and
meet are commutative; Kehayopulu (2019) recommends treating it as an extra
property rather than part of the definition, as this library does.

## Order

### `leq`

*Function:* `(leq structure a b)`

True when A <= B, i.e. A is in A meet B.

### `lt`

*Function:* `(lt structure a b)`

True when A <= B and not B <= A.

### `join-leq`

*Function:* `(join-leq structure a b)`

True when B is in A join B: the order read from the join side. It agrees
with LEQ on lattices; STRONG-P holds when it implies LEQ.

### `covers`

*Function:* `(covers structure)`

List of (A . B) such that B covers A: A < B with nothing strictly between.

### `bottom`

*Function:* `(bottom structure)`

The least element (zero) and T, or NIL and NIL when there is none.

### `top`

*Function:* `(top structure)`

The greatest element (unit) and T, or NIL and NIL when there is none.

### `bounded-p`

*Function:* `(bounded-p structure)`

True when STRUCTURE has both a zero and a unit.

### `principal-ideal`

*Function:* `(principal-ideal structure a)`

The elements below A (the down-set of A).

### `principal-filter`

*Function:* `(principal-filter structure a)`

The elements above A (the up-set of A).

### `longest-chain`

*Function:* `(longest-chain structure)`

A longest chain, listed from the bottom up.

### `height`

*Function:* `(height structure)`

The length of a longest chain, counted as its number of elements minus one
(Graetzer's convention).

### `maximum-antichain`

*Function:* `(maximum-antichain structure)`

An antichain of maximum size. Uses Konig's theorem on a maximum matching of
the comparability graph, so it runs in polynomial time.

### `width`

*Function:* `(width structure)`

The size of a largest antichain.

## Properties

### `complements`

*Function:* `(complements structure x)`

The complements of X: elements y with the unit in x join y and the zero in
x meet y. Signals an error when STRUCTURE is not bounded.

### `complemented-p`

*Function:* `(complemented-p structure)`

True when STRUCTURE is bounded and every element has a complement.

### `distributive-p`

*Function:* `(distributive-p structure)`

True when x meet (y join z) = (x meet y) join (x meet z) for all x, y, z.
The second value is a failing triple.

### `s-distributive-p`

*Function:* `(s-distributive-p structure)`

True when x join (y meet z) = (x join y) meet (x join z) for all x, y, z.
For lattices this coincides with DISTRIBUTIVE-P; for hyperlattices it need not.
The second value is a failing triple.

### `subhyperlattice-p`

*Function:* `(subhyperlattice-p structure subset)`

True when the non-empty SUBSET is closed under join and meet.

### `ideal-p`

*Function:* `(ideal-p structure subset)`

True when the non-empty SUBSET contains x join y for all its x and y, and
every element below one of its members.

### `filter-p`

*Function:* `(filter-p structure subset)`

True when the non-empty SUBSET contains x meet y for all its x and y, and
every element above one of its members.

### `prime-ideal-p`

*Function:* `(prime-ideal-p structure subset)`

True when SUBSET is a proper ideal and x meet y meeting SUBSET implies x or
y is in SUBSET.

### `congruence-p`

*Function:* `(congruence-p structure classes)`

True when the partition CLASSES (a list of lists of elements) is a
congruence: x ~ y implies (x join z) ~ (y join z) and (x meet z) ~ (y meet z),
where two sets are related when each element of either is related to some
element of the other. The second value is a failing (x y z).

## Morphisms

### `homomorphism-p`

*Function:* `(homomorphism-p source target function &key (mode strong))`

True when FUNCTION, mapping elements of SOURCE to elements of TARGET,
preserves both operations.

MODE :STRONG requires f(x join y) = f(x) join f(y) and likewise for meet, with
f applied elementwise to sets. MODE :WEAK requires only inclusion of the left
side in the right. Terminology for hyperlattice morphisms varies between
papers, so both are offered. The second value is a failing pair (x y).

### `isomorphism`

*Function:* `(isomorphism source target)`

An isomorphism from SOURCE to TARGET as an alist (x . f(x)), or NIL.
Backtracking search pruned by invariants; exponential in the worst case, but
quick for the small structures one usually tabulates by hand.

### `isomorphic-p`

*Function:* `(isomorphic-p source target)`

True when SOURCE and TARGET are isomorphic.

## Display

### `print-tables`

*Function:* `(print-tables structure &optional (stream *standard-output*))`

Print STRUCTURE's join and meet tables. Sets print as {a,b}.

## Examples

### `chain-lattice`

*Function:* `(chain-lattice n)`

The chain 0 < 1 < ... < N-1.

### `boolean-lattice`

*Function:* `(boolean-lattice n)`

The Boolean lattice of subsets of N atoms, with each subset encoded as an
integer whose bits are its atoms. Ordered by inclusion.

### `diamond-lattice`

*Function:* `(diamond-lattice)`

M3: a bottom, a top and three pairwise incomparable atoms :A :B :C.
Modular but not distributive.

### `pentagon-lattice`

*Function:* `(pentagon-lattice)`

N5: :BOTTOM < :A < :B < :TOP, and :C incomparable to :A and :B.
Neither modular nor distributive.

### `lashkenari-davvaz-hyperlattice`

*Function:* `(lashkenari-davvaz-hyperlattice)`

The three-element join hyperlattice of Example 3 in Soltani Lashkenari and
Davvaz (2017), with b join c = {a, b, c}. The extracted text of the paper
shows c meet b = b, contradicting b meet c = a and commutativity; this uses
c meet b = a. The result satisfies the four join-hyperlattice axioms but is
neither strong nor Konstantinidou-Mittas.

## HYPERLATTICES/PROBABILITY

The system `hyperlattices/probability`, loaded with
`(ql:quickload "hyperlattices/probability")`, adds these symbols in
its own package.

## Lattice properties

### `modular-p`

*Function:* `(modular-p lattice)`

True when x <= z implies x join (y meet z) = (x join y) meet z for all x, y,
z. The second value is a failing triple (x y z).

### `boolean-p`

*Function:* `(boolean-p lattice)`

True when LATTICE is a Boolean lattice: distributive and complemented.

### `uniquely-complemented-p`

*Function:* `(uniquely-complemented-p lattice)`

True when every element of LATTICE has exactly one complement. The second
value is an element with none or with more than one.

### `pseudocomplement`

*Function:* `(pseudocomplement lattice x)`

The pseudocomplement x* of X: the greatest element whose meet with X is the
zero. Signals a HYPERLATTICE-ERROR when there is none.

### `pseudocomplemented-p`

*Function:* `(pseudocomplemented-p lattice)`

True when every element of LATTICE has a pseudocomplement. The second value
is an element without one.

### `heyting-implication`

*Function:* `(heyting-implication lattice x y)`

The relative pseudocomplement x -> y: the greatest z with x meet z <= y.
Signals a HYPERLATTICE-ERROR when there is none.

### `heyting-p`

*Function:* `(heyting-p lattice)`

True when x -> y exists for all x and y, so that LATTICE is a Heyting
lattice. A finite lattice is Heyting exactly when it is distributive. The
second value is a pair (x y) without an implication.

### `regular-p`

*Function:* `(regular-p lattice x)`

True when X = x**. Signals a HYPERLATTICE-ERROR when a pseudocomplement it
needs does not exist.

### `regular-elements`

*Function:* `(regular-elements lattice)`

The regular elements of LATTICE (those with x** = x), in carrier order. In a
pseudocomplemented lattice they are exactly the pseudocomplements. Signals a
HYPERLATTICE-ERROR when LATTICE is not pseudocomplemented.

### `refutation-join`

*Function:* `(refutation-join lattice x y)`

The join of the refutation lattice, (x join y)**, for regular X and Y
(Narens, Def. 3.9). Signals a HYPERLATTICE-ERROR when X or Y is not regular.

### `refutation-lattice`

*Function:* `(refutation-lattice lattice &key (check t))`

The refutation lattice of LATTICE: its regular elements with the lattice's
meet and the refutation join (Narens, Def. 3.9). For a pseudocomplemented
distributive lattice it is Boolean, with the pseudocomplement as its
complement (Narens, Thm. 3.16). With CHECK the lattice axioms are verified.

### `stone-p`

*Function:* `(stone-p lattice)`

True when the regular elements of LATTICE are closed under its join, so
that the refutation join is the lattice's own join (Narens, Def. 3.10). On
every finite distributive lattice searched this agrees with the Stone identity
x* join x** = 1. The second value is a pair of regular elements whose join is
not regular. Signals a HYPERLATTICE-ERROR when LATTICE is not
pseudocomplemented.

## Probabilistic lattices

### `probabilistic-lattice`

*Class*, a subclass of `lattice`

A finite lattice with an L-probability function P (Narens, Def. 4.8):
P(0) = 0, P(1) = 1, x < y implies P(x) < P(y), and
P(x join y) + P(x meet y) = P(x) + P(y). Make instances with
MAKE-PROBABILISTIC-LATTICE or HEIGHT-PROBABILITY.

### `make-probabilistic-lattice`

*Function:* `(make-probabilistic-lattice lattice probability &key (check t))`

Make a PROBABILISTIC-LATTICE from LATTICE and PROBABILITY, a function of an
element or an alist from elements to values. Every value must be a rational.
With CHECK (the default) the lattice axioms and the three probability axioms
are verified, and an AXIOM-VIOLATION is signalled on failure.

### `probability`

*Function:* `(probability structure x)`

The probability of the element X.

### `probabilities`

*Function:* `(probabilities structure)`

A fresh alist of (element . probability), in carrier order.

### `probability-valuation-p`

*Function:* `(probability-valuation-p lattice probability)`

True when PROBABILITY, given as for MAKE-PROBABILISTIC-LATTICE, is a
probability valuation on LATTICE: P(0) = 0, P(1) = 1, monotone (not
necessarily strictly) and satisfying the valuation law. This is the form of
Narens (2017) for topological algebras, where a non-null event may have
probability 0. The second value is (AXIOM . WITNESSES) for the first axiom
that fails.

### `height-probability`

*Function:* `(height-probability lattice)`

The PROBABILISTIC-LATTICE whose probability is the height of each element
(the length of a longest chain from the zero up to it) divided by the height
of the lattice. On a finite modular lattice the height function is a strictly
monotone valuation, so this is an L-probability. Signals a HYPERLATTICE-ERROR
when LATTICE is not modular (Narens, Thm. 4.11) or has only one element.

### `l-probabilistic-p`

*Function:* `(l-probabilistic-p lattice)`

True when LATTICE carries an L-probability function with rational values.
For a finite lattice this holds exactly when it is modular and has at least
two elements. The second value is the HEIGHT-PROBABILITY of LATTICE when it
does, and otherwise a triple (x y z) on which modularity fails, or NIL for a
one-element lattice.
