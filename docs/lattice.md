# Lattices

Package: `hyperlattices/lattice`, also exported from `hyperlattices`.

A **lattice** is a set with two operations, join (∨) and meet (∧), both
idempotent, commutative and associative, tied together by absorption:
*x* ∨ (*x* ∧ *y*) = *x* and *x* ∧ (*x* ∨ *y*) = *x*. Reading *x* ≤ *y* as
*x* ∧ *y* = *x* gives a partial order in which *x* ∨ *y* is the least
upper bound of *x* and *y*, and *x* ∧ *y* the greatest lower bound. Join
is `max` on integers, `union` on sets, the least common multiple on the
divisors of a number; meet is `min`, `intersection`, the greatest common
divisor.

Every lattice is a strong hyperlattice whose joins are singletons, a multilattice
in which any two elements have one nearest bound on each side, and an m-hyperlattice
on its own order. So the class `lattice` is a subclass of
[`strong-hyperlattice`](strong-hyperlattice.md), of [`multilattice`](multilattice.md)
and of [`m-hyperlattice`](m-hyperlattice.md), and it uses the methods of
[every hyperstructure](finite-hyperstructure.md) for the operations, the order and
the properties there.

![Hasse diagram of the types from preordered sets and hyperstructures down to lattices](assets/images/hasse/types-to-lattices.svg)
This page documents what is particular to lattices: the constructors, the example
lattices, the upset hyperlattice, and the properties defined only on
lattices, whose generic functions have their methods on `lattice`.

## The class

### `lattice`

A lattice: a hyperlattice whose join is single-valued too. Its required axioms are
those of its superclasses and `:join-single-valued`. In a finite lattice they are
checked through the order, with a step for each pair of elements. When that fails they
are checked one by one, so that the condition names the axiom that is broken.

### `make-lattice` *elements join meet* `&key` *test check*

Make a lattice on *elements*. *join* and *meet* are functions of two
elements that return an element. *test* and *check* are as for
[`make-superlattice`](superlattice.md).

### `lattice-from-order` *elements leq* `&key` *test check*

Make the lattice whose order is the partial order *leq* on *elements*:
the join of two elements is their least upper bound, and the meet their
greatest lower bound. Signals [`hyperlattice-error`](conditions.md) when
*leq* is not a partial order, or when some pair has no least upper bound
or no greatest lower bound.

The divisors of 12, ordered by divisibility, both ways:

```lisp
(defparameter *d12* (make-lattice '(1 2 3 4 6 12) #'lcm #'gcd))

(defparameter *by-order*
  (lattice-from-order '(1 2 3 4 6 12) (lambda (a b) (zerop (mod b a)))))

(join *by-order* 4 6)              ; => 12
(meet *by-order* 4 6)              ; => 2
(isomorphic-p *d12* *by-order*)    ; => T
(handler-case (lattice-from-order '(1 2 3) (lambda (a b) (zerop (mod b a))))
  (hyperlattice-error (c) (princ-to-string c)))
;; => "2 and 3 have no least upper bound."
```

## Example lattices

### `chain-lattice` *n*

The chain 0 < 1 < … < *n*−1, for *n* ≥ 1.

### `boolean-lattice` *n*

The Boolean lattice of the subsets of *n* atoms, each subset encoded as
the integer whose bits are its atoms, ordered by inclusion: join is
`logior` and meet `logand`.

### `diamond-lattice`

M₃: a bottom, a top and three pairwise incomparable atoms `:a`, `:b`,
`:c`. Modular but not distributive.

### `pentagon-lattice`

N₅: `:bottom` < `:a` < `:b` < `:top`, with `:c` incomparable to `:a` and
`:b`. Neither modular nor distributive.

| N₅ | M₃ | 2³ |
|:-:|:-:|:-:|
| ![Hasse diagram of the pentagon lattice N5](assets/images/hasse/n5.svg) | ![Hasse diagram of the diamond lattice M3](assets/images/hasse/m3.svg) | ![Hasse diagram of the Boolean lattice of subsets of {a, b, c}](assets/images/hasse/b3.svg) |

The diagrams are drawn by `tests/tools/hasse-diagrams.lisp` from the
library's own covering relation ([`covers`](finite-hyperstructure.md)).
In 2³ each subset is labelled by its atoms.

```lisp
(elements (chain-lattice 3))       ; => (0 1 2)
(elements (boolean-lattice 2))     ; => (0 1 2 3)
(join (boolean-lattice 3) 1 2)     ; => 3
(meet (boolean-lattice 3) 3 6)     ; => 2
(elements (diamond-lattice))       ; => (:BOTTOM :A :B :C :TOP)
(distributive-p (diamond-lattice)) ; => NIL, (:A :B :C)
```

## Methods

### `upset-hyperlattice` *lattice* `&key` *check*

The hyperlattice on the elements of *lattice* with *a* ∨ *b* the set of
elements above the lattice join of *a* and *b*, and the lattice's own
meet. This standard example is strong and satisfies the
Konstantinidou–Mittas axiom, and both are checked. With two or more
elements it is never distributive: 0 ∧ (0 ∨ 0) = {0}, but
(0 ∧ 0) ∨ (0 ∧ 0) is the whole carrier. That of an
[orthomodular lattice](ortholattice.md) is an
[orthomodular hyperlattice](orthomodular-hyperlattice.md), a subclass of
`strong-hyperlattice` that keeps the orthocomplement.

```lisp
(defparameter *u* (upset-hyperlattice (chain-lattice 3)))

(join-set *u* 0 1)                 ; => (1 2)
(type-of *u*)                      ; => STRONG-HYPERLATTICE
(distributive-p *u*)               ; => NIL, (0 0 0)
```

### `direct-product` *first second* `&key` *check*

The method on `lattice` × `lattice`: the direct product as for
[superlattices](superlattice.md), made a lattice.

![Hasse diagram of the direct product of the chains 0 < 1 and 0 < 1 < 2](assets/images/hasse/c2xc3.svg)

```lisp
(defparameter *grid* (direct-product (chain-lattice 2) (chain-lattice 3)))

(elements *grid*)
;; => ((0 . 0) (0 . 1) (0 . 2) (1 . 0) (1 . 1) (1 . 2))
(join *grid* '(0 . 2) '(1 . 0))    ; => (1 . 2)
(type-of *grid*)                   ; => LATTICE
(distributive-p *grid*)            ; => T, NIL
```

## Lattice properties

These generic functions have their methods on `lattice`; called with a
structure that is not a lattice, they signal `type-error`. Predicates
that can fail return a second value with a witness.

### `modular-p` *lattice*

True when *x* ≤ *z* implies *x* ∨ (*y* ∧ *z*) = (*x* ∨ *y*) ∧ *z* for all
*x*, *y*, *z*. The second value is a failing triple (*x* *y* *z*). A
lattice is modular exactly when it has no sublattice isomorphic to N₅
(Dedekind).

```lisp
(modular-p (diamond-lattice))      ; => T, NIL
(modular-p (pentagon-lattice))     ; => NIL, (:A :C :B)
```

### `boolean-p` *lattice*

True when *lattice* is distributive and complemented.

### `uniquely-complemented-p` *lattice*

True when every element has exactly one complement. The second value is
an element with none, or with more than one. A finite uniquely
complemented lattice is Boolean.

```lisp
(boolean-p (boolean-lattice 2))    ; => T
(boolean-p (diamond-lattice))      ; => NIL
(uniquely-complemented-p (diamond-lattice))   ; => NIL, :A
(uniquely-complemented-p (pentagon-lattice))  ; => NIL, :C
```

### `pseudocomplement` *lattice x*

The pseudocomplement *x*\* of *x*: the greatest element whose meet with
*x* is the zero. Signals [`hyperlattice-error`](conditions.md) when
there is none.

### `pseudocomplemented-p` *lattice*

True when every element has a pseudocomplement. The second value is an
element without one.

```lisp
(mapcar (lambda (x) (pseudocomplement (pentagon-lattice) x))
        (elements (pentagon-lattice)))
;; => (:TOP :C :C :B :BOTTOM)
(pseudocomplemented-p (diamond-lattice))  ; => NIL, :A
```

In M₃ the elements whose meet with `:a` is the zero are the zero, `:b`
and `:c`, and they have no greatest one.

### `heyting-implication` *lattice x y*

The relative pseudocomplement *x* → *y*: the greatest *z* with
*x* ∧ *z* ≤ *y*. Signals [`hyperlattice-error`](conditions.md) when there
is none.

### `heyting-p` *lattice*

True when *x* → *y* exists for all *x* and *y*, so that *lattice* is a
Heyting lattice. A finite lattice is Heyting exactly when it is
distributive. The second value is a pair without an implication.

```lisp
(heyting-implication (boolean-lattice 2) 1 2)  ; => 2
(heyting-implication (chain-lattice 3) 2 1)    ; => 1
(heyting-p (chain-lattice 3))      ; => T, NIL
(heyting-p (pentagon-lattice))     ; => NIL, (:B :A)
```

### `regular-p` *lattice x*

True when *x* = *x*\*\*. Signals [`hyperlattice-error`](conditions.md)
when a pseudocomplement it needs does not exist.

### `regular-elements` *lattice*

The regular elements (those with *x*\*\* = *x*), in carrier order. In a
pseudocomplemented lattice they are exactly the pseudocomplements.
Signals [`hyperlattice-error`](conditions.md) when *lattice* is not
pseudocomplemented.

### `refutation-join` *lattice x y*

The join of the refutation lattice, (*x* ∨ *y*)\*\*, for regular *x* and
*y* (Narens, Def. 3.9). Signals [`hyperlattice-error`](conditions.md)
when *x* or *y* is not regular.

### `refutation-lattice` *lattice* `&key` *check*

The refutation lattice: the regular elements, with the lattice's meet and
the refutation join (Narens, Def. 3.9). For a pseudocomplemented
distributive lattice it is Boolean, with the pseudocomplement as its
complement (Narens, Thm. 3.16). With *check* (the default) the lattice
axioms are checked.

### `stone-p` *lattice*

True when the regular elements are closed under the lattice's join, so
that the refutation join is the lattice's own join (Narens, Def. 3.10).
On every finite distributive lattice the tests search, this agrees with
the Stone identity *x*\* ∨ *x*\*\* = 1. The second value is a pair of
regular elements whose join is not regular. Signals
[`hyperlattice-error`](conditions.md) when *lattice* is not
pseudocomplemented.

N₅ is pseudocomplemented. Its regular elements are the zero, `:b`, `:c`
and the top; `:a` is not regular, since `:a`\*\* = `:c`\* = `:b`. They form
the four-element Boolean lattice:

![Hasse diagram of the refutation lattice of N5](assets/images/hasse/n5-refutation.svg)

```lisp
(regular-p (pentagon-lattice) :a)  ; => NIL
(regular-elements (pentagon-lattice))     ; => (:BOTTOM :B :C :TOP)
(refutation-join (pentagon-lattice) :b :c)  ; => :TOP
(boolean-p (refutation-lattice (pentagon-lattice)))  ; => T
(stone-p (pentagon-lattice))       ; => T, NIL
```

## Sources

- L. Narens, *Probabilistic Lattices: With Applications to Psychology*,
  World Scientific (2015), §§3.4–3.5: pseudocomplements, Def. 3.9 (the
  refutation lattice), Def. 3.10 (Stone lattices), Thm. 3.16. Checked
  against the pages of the book as the 1.0.1 roadmap paraphrases them.
- G. Grätzer, *General Lattice Theory*, 2nd ed. (2003): modular,
  distributive and Heyting lattices, as listed in the README's
  references. The statements here that a finite lattice is Heyting
  exactly when it is distributive, and that a finite uniquely
  complemented lattice is Boolean, are standard results that the
  library's tests check by brute force on every lattice of up to 8
  elements; this page did not check them against the book.
