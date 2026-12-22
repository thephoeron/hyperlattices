# Superlattices

Package: `hyperlattices/superlattice`, also exported from `hyperlattices`.

A **superlattice** (Mittas and Konstantinidou, 1989) is a set with two
hyperoperations, join (∨) and meet (∧), each into the non-empty subsets,
both idempotent, commutative and associative, and tied together by
absorption, with idempotence and absorption read as membership:

1. *x* ∈ *x* ∨ *x* and *x* ∈ *x* ∧ *x*
2. (*x* ∨ *y*) ∨ *z* = *x* ∨ (*y* ∨ *z*) and (*x* ∧ *y*) ∧ *z* = *x* ∧ (*y* ∧ *z*)
3. *x* ∨ *y* = *y* ∨ *x* and *x* ∧ *y* = *y* ∧ *x*
4. *x* ∈ *x* ∧ (*x* ∨ *y*) and *x* ∈ *x* ∨ (*x* ∧ *y*)

These laws give no order on their own. The superlattice of Jakubík (1994) has one
more, that both operations give one partial order, and in this library that is an
[`ordered-superlattice`](ordered-superlattice.md). The wider class `superlattice`
stands above it and above two types that the order leaves out: a
[`hyperlattice`](hyperlattice.md) that isn't strong, whose meets are singletons, and
an [`m-hyperlattice`](m-hyperlattice.md), which has a preorder. It is a subclass of
[`hyperstructure`](hyperstructure.md), whose methods it uses for every operation but
`direct-product`.

The package exports the class and its constructor.

## The class

### `superlattice`

A superlattice. Its required axioms are the non-empty,
idempotent, commutative and associative axioms of both operations and
`:absorption` (see [the axioms](finite-hyperstructure.md#axioms)).

### `make-superlattice` *elements join meet* `&key` *test check ordered extra-axioms*

Make an [`ordered-superlattice`](ordered-superlattice.md) on the list or vector
*elements*, or with *ordered* `nil` a `superlattice`, whose operations need not give
one partial order. *join* and *meet*
are functions of two elements that return a list of elements. *test* is
the carrier's equality: `eq`, `eql`, `equal` (the default) or `equalp`.
With *check* (the default) every axiom of the class, and every axiom
*extra-axioms* names, is checked, and the first that fails signals
[`axiom-violation`](conditions.md) with witnesses.

A superlattice on 0, 1 and 2, where the join of two different elements is
their maximum together with 2 and their meet is their minimum together
with 0:

```lisp
(defparameter *s*
  (make-superlattice '(0 1 2)
                     (lambda (a b) (if (= a b) (list a) (list (max a b) 2)))
                     (lambda (a b) (if (= a b) (list a) (list (min a b) 0)))))

(join-set *s* 0 1)                 ; => (1 2)
(meet-set *s* 1 2)                 ; => (0 1)
(type-of *s*)                      ; => ORDERED-SUPERLATTICE
(leq *s* 0 1)                      ; => T
```

Where both operations give {0, 1} for every pair, all the laws of a superlattice
hold, and 0 and 1 are each below the other:

```lisp
(defparameter *total*
  (make-superlattice '(0 1) (constantly '(0 1)) (constantly '(0 1)) :ordered nil))

(type-of *total*)                  ; => SUPERLATTICE
(list (leq *total* 0 1) (leq *total* 1 0))  ; => (T T)
```

## Methods

### `direct-product` *first second* `&key` *check*

The method on `superlattice` × `superlattice`: the superlattice on the
pairs (*a* . *b*), with both operations computed componentwise, so that
(*a* . *b*) ∨ (*c* . *d*) is the set of pairs of an element of *a* ∨ *c*
and an element of *b* ∨ *d*. The carrier test is `equal`, or `equalp` if
either factor's is, so two factors whose elements differ only under `eq`
can collapse; use elements that `equal` tells apart. With *check* (the
default) the axioms of the product's class are checked.

The class of the product is the most specific class both factors share,
because the method that runs is the most specific one that applies. The types from
[`preordered-set`](preordered-set.md) to [`lattice`](lattice.md) have a method each,
as have the two classes of [ortholattices](ortholattice.md) and the
[orthomodular](orthomodular-hyperlattice.md) and
[quantum](quantum-hyperlattice.md) hyperlattices. A
probability or a quantum measure is not carried over. When both factors have a state, the methods take the further keyword
[`:weight`](quantum-hyperlattice.md#direct-products-and-the-weight).

```lisp
(type-of (direct-product *s* (chain-lattice 2)))  ; => ORDERED-SUPERLATTICE
(type-of (direct-product *total* (chain-lattice 2)))  ; => SUPERLATTICE
(cardinality (direct-product *s* (chain-lattice 2)))  ; => 6
```

## Sources

- J. Mittas and M. Konstantinidou, "Sur une nouvelle génération de la
  notion de treillis. Les supertreillis et certaines de leurs propriétés
  générales", *Ann. Sci. Univ. Clermont-Ferrand 2, Math.* 94, fasc. 25
  (1989) 61–83, as listed in the README's references.
- J. Jakubík, "On strong superlattices", *Math. Slovaca* 44 (1994) 131–138: the
  type with an order.
