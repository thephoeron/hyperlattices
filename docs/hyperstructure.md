# Hyperstructures

Package: `hyperlattices/hyperstructure`, also exported from `hyperlattices`.

A **hyperoperation** on a set takes two elements to a set of elements (Marty,
1934). `hyperstructure` is the class of every type of the library with a join
(∨) and a meet (∧), each a hyperoperation. A type says which axioms hold, and
nothing about how the elements are kept, so a type can be infinite: all the
projections on ℂⁿ are a [lattice](projection-hyperlattice.md), and nothing lists
them.

One type is under another exactly when its axioms entail the other's and the
operations they share mean the same. [ROADMAP.md](https://github.com/thephoeron/hyperlattices/blob/main/ROADMAP.md)
has a written proof for each of the 246 entailments among the types, counting the
readings of a law as types of their own. The [tests](testing.md) have a counterexample
on at most 8 elements for each of the other 624 pairs. The proofs have not been
checked by a machine.

![Hasse diagram of every type of the library, the more general ones higher](assets/images/hasse/types.svg)

The diagram is drawn from the classes. Two types are only orders and have no join
or meet, [`preordered-set`](preordered-set.md) and [`poset`](poset.md), so the
functions on orders apply to them and those on operations don't.

## The class

### `hyperstructure`

A carrier with two hyperoperations. Abstract: make instances with the
constructors of the types under it. A method on `hyperstructure` runs for every
type with a join and a meet, finite or not.

Of the functions that apply to every hyperstructure, `element-p`,
`equal-elements-p`, `leq`, `lt`, `join-leq`, `join`, `meet`, `join-set`,
`meet-set` and `in-join-p` speak of a few elements, and answer for infinite
structures too. The others go through the whole carrier, and signal
[`not-enumerable`](conditions.md) when it can't be listed.
[Finite hyperstructures](finite-hyperstructure.md) documents them all.

```lisp
(typep (chain-lattice 3) 'hyperstructure)          ; => T
(typep (make-projection-lattice 2) 'hyperstructure) ; => T
(typep (make-poset '(1 2 3) #'<=) 'hyperstructure) ; => NIL
(handler-case (distributive-p (make-projection-hyperlattice 2))
  (not-enumerable () :not-enumerable))
;; => :NOT-ENUMERABLE
```

## How a structure is kept

Each structure holds its *encoding* in one slot. Neither the slot nor the classes
of the encodings are part of the API.

- **An order** is kept as bits. An element of a finite order is *join-irreducible*
  when it isn't the least upper bound of the elements below it. Each element *x*
  is kept as the set *J*(*x*) of the join-irreducible elements at or below it, one
  bit each, and as the set of the meet-irreducible elements at or above it. Then
  *x* ≤ *y* exactly when *J*(*x*) ⊆ *J*(*y*), and *z* is the greatest lower bound
  of *x* and *y* exactly when *J*(*z*) = *J*(*x*) ∩ *J*(*y*). So a meet is a
  logical AND and one lookup, and so is a join, on the other set of bits.
- **A hyperoperation** is a rule on those bits when it is one of these: the least
  or the nearest bounds, the upset join or the superposition join. Any other is
  kept as its sets, each different set once.
- **A decoherence functional** of rank *r* is kept as a vector of *r* numbers for
  each element and one *r* × *r* matrix.
- **Projections** keep their bases as [tensor trains](tensor-train.md) or as [flat bases](flat-basis.md).

The constructors find the rule themselves, so
`(make-lattice elements join meet)` and `(lattice-from-order elements leq)` keep
the same lattice in the same way.

On the Boolean lattice of 256 elements the bits take about 20 kB, where the tables
of 1.6.0 took 4 MB.

## Sources

- F. Marty, "Sur une généralisation de la notion de groupe", 8th Congress of
  Scandinavian Mathematicians, Stockholm (1934), as listed in the README's
  references.
- P15 in [ROADMAP.md](https://github.com/thephoeron/hyperlattices/blob/main/ROADMAP.md)
  proves that the bits give the order and its bounds.
