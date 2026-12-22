# Finite hyperstructures

Package: `hyperlattices/finite-hyperstructure`, also exported from
`hyperlattices`.

A **finite hyperstructure** is a [hyperstructure](hyperstructure.md) whose elements
can be listed. That is a property of how it is kept and not of its axioms, so
`finite-hyperstructure` is a type and not a class. This page documents every function
of [the generic interface](generic-interface.md) that applies to all types, infinite
ones included, since most of them go through a whole carrier. The type pages add their
own constructors, their own axioms and, where a type needs it, a more specific method.

The package exports the type, `axiom-description` and `operation-from-table`.

The examples use the pentagon lattice N₅ and Example 3 of Soltani
Lashkenari and Davvaz (2017), a join hyperlattice on three elements:

```lisp
(defparameter *n5* (pentagon-lattice))

(defparameter *h* (lashkenari-davvaz-hyperlattice))
```

![Hasse diagram of the pentagon lattice N5](assets/images/hasse/n5.svg)

## The type

### `finite-hyperstructure`

The [`hyperstructure`](hyperstructure.md)s whose elements can be listed. Use it with
`typep`, `check-type` or `typecase`. A method specializes on a class, so there name
`hyperstructure`, or a type under it.

You don't make a finite hyperstructure directly: the constructors of the types
([`make-superlattice`](superlattice.md), [`make-hyperlattice`](hyperlattice.md),
[`make-lattice`](lattice.md), [`make-m-hyperlattice`](m-hyperlattice.md) and the
others) call your operations on every pair of elements, keep what they give, and
check the axioms of their class.

```lisp
(typep *n5* 'finite-hyperstructure)  ; => T
(typep (make-projection-lattice 2) 'finite-hyperstructure)  ; => NIL
```

The carrier is a simple vector, in the order you gave the elements, with
duplicates (under the carrier test) keeping their first occurrence. The
carrier test is `eq`, `eql`, `equal` (the default) or `equalp`, given as
a symbol or a function. The order and the operations are kept as
[bits](hyperstructure.md#how-a-structure-is-kept).

A [preordered set](preordered-set.md) or a [poset](poset.md) has no operations, so it
is no hyperstructure. The functions below on the carrier, on axioms and on the order
apply to it as well.

A structure prints with its class, its size and its identity, as
`#<HYPERLATTICE 3 elements {1202DB32D3}>`. One whose elements can't be listed prints
what it is made on instead.

A hyperoperation applied to sets of elements is the union of its results
on each pair: for sets *A* and *B*, *A* ∨ *B* is the union of *a* ∨ *b*
over *a* ∈ *A* and *b* ∈ *B*. The axioms below that compare sets mean that
extension.

## The carrier

### `elements` *structure*

A fresh list of the elements, in carrier order. On a structure whose elements can't be
listed, this and every function that goes through a whole carrier signals
[`not-enumerable`](conditions.md).

### `cardinality` *structure*

The number of elements.

### `element-p` *structure object*

True when *object* is an element of *structure*, by its carrier test.

```lisp
(elements *h*)                     ; => (:A :B :C)
(cardinality (boolean-lattice 3))  ; => 8
(element-p *n5* :a)                ; => T
(element-p *n5* :d)                ; => NIL
```

Every function that takes an element signals
[`not-an-element`](conditions.md) for an object that is not one:

```lisp
(handler-case (join *n5* :a :d)
  (not-an-element (c) (not-an-element-object c)))
;; => :D
```

## The operations

### `join-set` *structure a b*

### `meet-set` *structure a b*

The list of the elements in *a* ∨ *b*, or in *a* ∧ *b*, in carrier order.
They return a list on every type, a lattice included.

### `join` *structure a b*

### `meet` *structure a b*

The single element *a* ∨ *b*, or *a* ∧ *b*. When the result is a set of
more than one element, or empty, they signal
[`not-single-valued`](conditions.md).

### `in-join-p` *structure z x y*

True when *z* is in *x* ∨ *y*. It also answers where the join has infinitely
many elements, on a [projection hyperlattice](projection-hyperlattice.md).

### `equal-elements-p` *structure x y*

True when *x* and *y* are the same element, by the test of the carrier.

```lisp
(in-join-p *h* :a :b :c)           ; => T
(equal-elements-p *n5* :a :b)      ; => NIL
```

### `join-sets` *structure as bs*

### `meet-sets` *structure as bs*

The join, or the meet, of the lists of elements *as* and *bs*: the union
of *a* ∨ *b* over *a* in *as* and *b* in *bs*.

```lisp
(join-set *h* :b :c)               ; => (:A :B :C)
(meet *h* :b :c)                   ; => :A
(join-sets *h* '(:a :b) '(:c))     ; => (:A :B :C)
(join *n5* :a :c)                  ; => :TOP
(handler-case (join *h* :b :c)
  (not-single-valued () :not-single-valued))
;; => :NOT-SINGLE-VALUED
```

### `print-tables` *structure* `&optional` *stream*

Print the join and meet tables to *stream* (by default
`*standard-output*`). A set prints as `{a,b}`.

```lisp
(print-tables *h*)
```

```
join    | A       B       C
---------------------------------
A       | A       B       C
B       | B       B       {A,B,C}
C       | C       {A,B,C} C

meet    | A       B       C
---------------------------------
A       | A       A       A
B       | A       B       A
C       | A       A       C
```

## Axioms

Each axiom has a keyword name and is checked exhaustively over the
carrier. When one fails, the check names *witnesses*: elements for which
it fails.

| Axiom | Condition |
| --- | --- |
| `:join-nonempty`, `:meet-nonempty` | every join, every meet is a non-empty set |
| `:join-single-valued`, `:meet-single-valued` | every join, every meet is a single element |
| `:join-idempotent`, `:meet-idempotent` | *x* ∈ *x* ∨ *x*, *x* ∈ *x* ∧ *x* |
| `:join-commutative`, `:meet-commutative` | *x* ∨ *y* = *y* ∨ *x*, *x* ∧ *y* = *y* ∧ *x* |
| `:join-associative`, `:meet-associative` | (*x* ∨ *y*) ∨ *z* = *x* ∨ (*y* ∨ *z*), and the same for ∧ |
| `:absorption` | *x* ∈ *x* ∧ (*x* ∨ *y*) and *x* ∈ *x* ∨ (*x* ∧ *y*) |
| `:strong` | if *y* ∈ *x* ∨ *y*, then *x* ∧ *y* = *x* (Rasouli and Davvaz, 2010) |
| `:konstantinidou-mittas` | if *x* ∈ *x* ∨ *y*, then *x* ∧ *y* = *y* (Konstantinidou and Mittas, 1977) |
| `:preorder` | ≤ is reflexive and transitive |
| `:antisymmetric` | *x* ≤ *y* and *y* ≤ *x* give *x* = *y* |
| `:order` | *x* ≤ *y*, *y* ∈ *x* ∨ *y* and *x* ∈ *x* ∧ *y* say the same, and ≤ is a partial order |
| `:minimal-bounds` | *x* ∨ *y* is the set of the minimal upper bounds, and *x* ∧ *y* that of the maximal lower bounds |
| `:bounds` | *x* ∨ *y* is the set of the least upper bounds, and *x* ∧ *y* that of the greatest lower bounds |
| `:bounded` | there is a zero below every element and a unit above every element |
| `:probability-normalized` | P(0) = 0 and P(1) = 1 |
| `:probability-monotone` | *x* ≤ *y* implies P(*x*) ≤ P(*y*) |
| `:probability-strictly-monotone` | *x* < *y* implies P(*x*) < P(*y*) |
| `:probability-valuation` | P(*x* ∨ *y*) + P(*x* ∧ *y*) = P(*x*) + P(*y*) |
| `:measure-normalized` | μ(0) = 0 and μ(1) = 1 |
| `:measure-non-negative` | μ(*x*) ≥ 0 |
| `:third-sum-rule` | I₃(*a*, *b*, *c*) = 0 on non-zero *a*, *b*, *c* with pairwise meets 0, under the structure's reading (Sorkin, 1994) |
| `:decoherence-hermitian` | D(*y*, *x*) is the complex conjugate of D(*x*, *y*) |
| `:decoherence-additive` | D(0, *z*) = 0, and D(*w*, *z*) = D(*x*, *z*) + D(*y*, *z*) for *w* ∈ *x* ∨ *y* when *x* ∧ *y* = 0 |
| `:orthocomplement-involution` | *x*⊥⊥ = *x* |
| `:orthocomplement-order-reversing` | *x* ≤ *y* implies *y*⊥ ≤ *x*⊥ |
| `:orthocomplement-complement` | *x* ∧ *x*⊥ = 0 and *x* ∨ *x*⊥ = 1 |
| `:orthomodular` | *x* ≤ *y* implies *y* = *x* ∨ (*x*⊥ ∧ *y*) |
| `:orthogonal-join` | *x* ⊔ *y* ∈ *x* ∨ *y* when *x* ≤ *y*⊥, for the join ⊔ of the lattice that the meet gives |
| `:state-normalized` | *s*(0) = 0 and *s*(1) = 1 |
| `:state-non-negative` | *s*(*x*) ≥ 0 |
| `:state-additive` | *s*(*x* ∨ *y*) = *s*(*x*) + *s*(*y*) when *x* ≤ *y*⊥ |
| `:decoherence-orthogonal-zero` | D(*x*, *y*) = 0 when *x* ≤ *y*⊥ |
| `:decoherence-orthogonal-additive` | D(*x* ∨ *y*, *z*) = D(*x*, *z*) + D(*y*, *z*) when *x* ≤ *y*⊥ |
| `:decoherence-strongly-positive` | the matrix of all the values of D is positive semidefinite |

Each class requires the axioms of its superclasses and its own, and
[`structure-axioms`](#structure-axioms-structure) lists them:

| Type | Axioms of its own |
| --- | --- |
| [`preordered-set`](preordered-set.md) | `:preorder` |
| [`poset`](poset.md) | `:antisymmetric` |
| [`generalized-lattice`](generalized-lattice.md) | the non-empty and the commutative axioms of both operations, and `:order` |
| [`multilattice`](multilattice.md) | `:minimal-bounds` |
| [`superlattice`](superlattice.md) | the non-empty, idempotent, commutative and associative axioms of both operations, and `:absorption` |
| [`ordered-superlattice`](ordered-superlattice.md) | none: those of a generalized lattice and of a superlattice |
| [`m-hyperlattice`](m-hyperlattice.md) | `:preorder`, `:bounds` |
| [`hyperlattice`](hyperlattice.md) | `:meet-single-valued` |
| [`strong-hyperlattice`](strong-hyperlattice.md) | `:strong` |
| [`lattice`](lattice.md) | `:join-single-valued` |
| [`probabilistic-hyperlattice`](probabilistic-hyperlattice.md) | `:bounded`, `:probability-normalized`, `:probability-strictly-monotone`, `:hyper-valuation` |
| [`probabilistic-lattice`](probabilistic-lattice.md) | `:probability-valuation` |
| [`quantum-measure-hyperlattice`](quantum-measure.md) | `:bounded`, `:measure-normalized`, `:measure-non-negative`, `:third-sum-rule` |
| [`decoherence-hyperlattice`](quantum-measure.md) | `:decoherence-hermitian`, `:decoherence-additive` |
| [`ortholattice`](ortholattice.md) | `:bounded` and the three `:orthocomplement-` axioms |
| [`orthomodular-hyperlattice`](orthomodular-hyperlattice.md) | `:bounded`, the three `:orthocomplement-` axioms, `:orthomodular`, `:orthogonal-join` |
| [`quantum-hyperlattice`](quantum-hyperlattice.md) | the three `:state-` axioms |
| [`decoherence-quantum-hyperlattice`](quantum-hyperlattice.md) | `:decoherence-hermitian`, `:decoherence-orthogonal-zero`, `:decoherence-orthogonal-additive`, `:decoherence-strongly-positive` |

An axiom that follows from others is not listed twice: a hyperlattice is a poset, but
its meet's laws give the order, so neither `:preorder` nor `:antisymmetric` is in its
list. In the axioms of an orthomodular hyperlattice and of a state the join ∨ is ⊔,
the join of the lattice that the meet gives.

The class's list is computed by an internal generic function with the
`append` method combination, so a subclass adds its axioms without
restating its superclasses'. The axioms of a structure whose elements can't be listed
hold by theorem, and checking them signals [`not-enumerable`](conditions.md).

### `axiom-description` *axiom*

A one-line description of the named *axiom*, the text of the table above.

```lisp
(axiom-description :strong)
;; => "if y is in x join y, then x meet y = x"
```

### `structure-axioms` *structure*

Every axiom *structure* must satisfy: its class's, then the extra axioms
given to its constructor.

```lisp
(structure-axioms (make-m-hyperlattice '(0 1) #'<=))
;; => (:JOIN-NONEMPTY :MEET-NONEMPTY :JOIN-IDEMPOTENT :MEET-IDEMPOTENT :JOIN-COMMUTATIVE
;;     :MEET-COMMUTATIVE :JOIN-ASSOCIATIVE :MEET-ASSOCIATIVE :ABSORPTION :PREORDER :BOUNDS)
```

### `axiom-violations` *structure* `&key` *axioms*

A list of (*axiom* . *witnesses*), one for each of *axioms* (by default
the structure's own) that fails. An unknown axiom name signals
[`hyperlattice-error`](conditions.md).

### `valid-p` *structure* `&key` *axioms*

True when *structure* satisfies every one of *axioms*.

### `check-axioms` *structure* `&key` *axioms*

Signal [`axiom-violation`](conditions.md) for the first of *axioms* that
*structure* fails, and return *structure* otherwise.

```lisp
(valid-p *h*)                      ; => T
(axiom-violations *h* :axioms '(:strong :konstantinidou-mittas))
;; => ((:STRONG :B :C) (:KONSTANTINIDOU-MITTAS :B :C))
(check-axioms *h* :axioms '(:strong))
;; signals AXIOM-VIOLATION: Axiom :STRONG (if y is in x join y, then x meet y = x) fails for :B, :C.
```

### `strong-p` *structure*

### `konstantinidou-mittas-p` *structure*

The `:strong` and `:konstantinidou-mittas` axioms as predicates. Whenever
join and meet are commutative the two are the same condition with *x* and
*y* renamed, so on every valid structure they agree; both names are kept
because the literature uses both. Kehayopulu (2019) recommends treating
the Konstantinidou–Mittas condition as an extra property rather than part
of the definition of a hyperlattice, and the library does so: the class
`hyperlattice` doesn't require it, and [`strong-hyperlattice`](strong-hyperlattice.md)
does.

```lisp
(strong-p *h*)                     ; => NIL
(strong-p (upset-hyperlattice (chain-lattice 3)))  ; => T
```

## The order

The order of a structure is *x* ≤ *y* when *x* ∈ *x* ∧ *y*. On a
hyperlattice that means *x* ∧ *y* = *x*, a partial order. On a Morgado
hyperlattice it is the preorder it was built from. On a
[preordered set](preordered-set.md) or a [poset](poset.md) it is the relation you
gave. On a superlattice made with `:ordered nil` it need not be reflexive or
transitive. `covers`, `longest-chain`, `height`, `maximum-antichain` and `width` have
no meaning there, and signal [`hyperlattice-error`](conditions.md).

### `leq` *structure a b*

### `lt` *structure a b*

*a* ≤ *b*, and *a* < *b* (*a* ≤ *b* and not *b* ≤ *a*).

### `join-leq` *structure a b*

True when *b* ∈ *a* ∨ *b*: the order read from the join side. It agrees
with `leq` on lattices. On a hyperlattice, *x* ≤ *y* always gives
*y* ∈ *x* ∨ *y* by absorption, and the converse is exactly the strong
condition.

```lisp
(leq *n5* :a :b)                   ; => T
(lt *n5* :a :a)                    ; => NIL
(leq *h* :a :b)                    ; => T
(join-leq *h* :b :c)               ; => T
(leq *h* :b :c)                    ; => NIL
```

### `covers` *structure*

The covering relation: a list of (*a* . *b*) such that *a* < *b* with
nothing strictly between them. These are the edges of the Hasse diagram.

### `bottom` *structure*

### `top` *structure*

The least element (the zero) and `t`, or the greatest element (the unit)
and `t`; `nil` and `nil` when there is none.

### `bounded-p` *structure*

True when *structure* has a zero and a unit.

```lisp
(covers *n5*)
;; => ((:BOTTOM . :A) (:BOTTOM . :C) (:A . :B) (:B . :TOP) (:C . :TOP))
(bottom *h*)                       ; => :A, T
(top *h*)                          ; => NIL, NIL
(bounded-p *n5*)                   ; => T
```

### `principal-ideal` *structure a*

### `principal-filter` *structure a*

The elements below *a* (its down-set), and the elements above it (its
up-set), in carrier order.

### `longest-chain` *structure*

A longest chain, from the bottom up.

### `height` *structure*

The length of a longest chain, counted as its number of elements minus
one, as in Grätzer's *General Lattice Theory*.

### `maximum-antichain` *structure*

### `width` *structure*

An antichain of maximum size, and its size. By Dilworth's theorem the
width is the number of elements minus the size of a maximum matching of
the comparability graph; the antichain comes from Kőnig's theorem on that
matching, so both run in polynomial time.

```lisp
(principal-ideal *n5* :b)          ; => (:BOTTOM :A :B)
(principal-filter *n5* :a)         ; => (:A :B :TOP)
(longest-chain *n5*)               ; => (:BOTTOM :A :B :TOP)
(height *n5*)                      ; => 3
(maximum-antichain (boolean-lattice 3))  ; => (3 5 6)
(width (boolean-lattice 3))        ; => 3
```

## Properties

Predicates that can fail return a second value with witnesses.

### `complements` *structure x*

The complements of *x*: the elements *y* with the unit in *x* ∨ *y* and
the zero in *x* ∧ *y* (membership, not equality, so that the definition
reads the same on superlattices). Signals
[`hyperlattice-error`](conditions.md) when *structure* is not bounded.

### `complemented-p` *structure*

True when *structure* is bounded and every element has a complement.

```lisp
(complements *n5* :a)              ; => (:C)
(complements (diamond-lattice) :a) ; => (:B :C)
(complemented-p *n5*)              ; => T
```

### `distributive-p` *structure*

True when *x* ∧ (*y* ∨ *z*) = (*x* ∧ *y*) ∨ (*x* ∧ *z*) for all *x*, *y*,
*z*. The second value is a failing triple.

### `s-distributive-p` *structure*

True when *x* ∨ (*y* ∧ *z*) = (*x* ∨ *y*) ∧ (*x* ∨ *z*) for all *x*, *y*,
*z*. On a lattice it is the same condition as `distributive-p`; on a
hyperlattice it need not be.

```lisp
(distributive-p *n5*)              ; => NIL, (:B :A :C)
(let ((u (upset-hyperlattice (chain-lattice 2))))
  (list (distributive-p u) (s-distributive-p u)))
;; => (NIL T)
```

### `subhyperlattice-p` *structure subset*

True when the non-empty *subset* (a list of elements) is closed under
join and meet.

### `ideal-p` *structure subset*

### `filter-p` *structure subset*

An ideal contains *x* ∨ *y* for all its *x* and *y* and every element
below one of its members; a filter contains *x* ∧ *y* for all its *x* and
*y* and every element above one of its members.

### `prime-ideal-p` *structure subset*

True when *subset* is a proper ideal and *x* ∧ *y* meeting *subset* puts
*x* or *y* in it. On a hyperlattice the meet is single-valued, so this is
the usual condition.

```lisp
(subhyperlattice-p *n5* '(:bottom :c :top))  ; => T
(ideal-p *n5* '(:bottom :a))       ; => T
(filter-p *n5* '(:b :top))         ; => T
(prime-ideal-p *n5* '(:bottom :a :b))  ; => T
```

### `congruence-p` *structure classes*

True when the partition *classes*, a list of lists of elements, is a
congruence: *x* ~ *y* implies (*x* ∨ *z*) ~ (*y* ∨ *z*) and
(*x* ∧ *z*) ~ (*y* ∧ *z*), where two sets are related when each element
of either is related to some element of the other. For hyperstructures
this is a regular relation in Corsini's sense; strongly regular relations
are not offered. The second value is a failing (*x* *y* *z*).

```lisp
(congruence-p *n5* '((:bottom :c) (:a :b :top)))  ; => T, NIL
(congruence-p *n5* '((:bottom :a) (:b) (:c) (:top)))
;; => NIL, (:BOTTOM :A :C)
```

## Morphisms and products

### `homomorphism-p` *source target function* `&key` *mode*

True when *function*, from the elements of *source* to the elements of
*target*, preserves both operations. With *mode* `:strong` (the default)
it asks *f*(*x* ∨ *y*) = *f*(*x*) ∨ *f*(*y*) and the same for ∧, with *f*
applied to sets elementwise; with `:weak` it asks only that the left side
be contained in the right. Papers name these differently (good
homomorphism, inclusion homomorphism), so check which one your source
means. The second value is a failing pair.

### `isomorphism` *source target*

An isomorphism from *source* to *target* as an alist
(*x* . *f*(*x*)), or `nil`. The search backtracks, pruned by invariants:
exponential in the worst case, but quick on structures of the size one
tabulates by hand.

### `isomorphic-p` *source target*

True when *source* and *target* are isomorphic.

```lisp
(homomorphism-p (chain-lattice 2) *n5* (lambda (x) (if (= x 0) :bottom :a)))
;; => T, NIL
(isomorphism (diamond-lattice) (diamond-lattice))
;; => ((:BOTTOM . :BOTTOM) (:A . :A) (:B . :B) (:C . :C) (:TOP . :TOP))
(isomorphic-p (boolean-lattice 2) (direct-product (chain-lattice 2) (chain-lattice 2)))
;; => T
```

### `direct-product` *first second* `&key` *check*

The product by pairs, of the most specific type that both factors share; see
[superlattices](superlattice.md). When they share an order and no more, the product is
an order without a join or meet. When they share neither an order nor the laws of a
superlattice, it signals [`hyperlattice-error`](conditions.md).

```lisp
(type-of (direct-product (make-m-hyperlattice '(0 1) #'<=) *n5*))  ; => M-HYPERLATTICE
(type-of (direct-product (make-poset '(0 1) #'<=) *n5*))           ; => POSET
(handler-case (direct-product (make-poset '(0 1) #'<=)
                              (make-superlattice '(0 1) (constantly '(0 1)) (constantly '(0 1))
                                                 :ordered nil))
  (hyperlattice-error () :no-product))
;; => :NO-PRODUCT
```

## Operations from tables

### `operation-from-table` *elements rows* `&key` *test*

A function of two elements that reads its result from *rows*: the result
for the *i*th and *j*th of *elements* is the *j*th entry of the *i*th
row. Entries are elements, or lists of elements for a hyperoperation.
Rows may be lists or vectors. Pass the function to a constructor.

```lisp
(funcall (operation-from-table '(0 1) '((0 1) (1 1))) 0 1)        ; => 1
(funcall (operation-from-table '(0 1) '(((0) (0 1)) ((0 1) (1)))) 0 1)  ; => (0 1)
```

## Sources

As listed in the README's references, which give the full details:

- M. Konstantinidou and J. Mittas, "An introduction to the theory of
  hyperlattices", *Math. Balkanica* 7 (1977) 187–193: the join
  hyperlattice and its fifth axiom.
- S. Rasouli and B. Davvaz, "Lattices derived from hyperlattices", *Comm.
  Algebra* 38 (2010) 2720–2737: strong hyperlattices.
- A. Soltani Lashkenari and B. Davvaz, *An. Şt. Univ. Ovidius Constanţa*
  25(2) (2017): the four axioms of a join hyperlattice, ideals, filters,
  distributivity, and Example 3.
- N. Kehayopulu, "Correction to the article 'An introduction to the theory
  of hyperlattices'", *Eur. J. Pure Appl. Math.* 12(2) (2019) 252–269.
- G. Grätzer, *General Lattice Theory*, 2nd ed. (2003).
