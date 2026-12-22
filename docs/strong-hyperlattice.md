# Strong hyperlattices

Package: `hyperlattices/strong-hyperlattice`, also exported from `hyperlattices`.

A [hyperlattice](hyperlattice.md) is ordered by its meet: *x* ≤ *y* when
*x* ∧ *y* = *x*. Absorption then gives *y* ∈ *x* ∨ *y* whenever *x* ≤ *y*. A
**strong hyperlattice** (Rasouli and Davvaz, 2010) has the converse too:
*y* ∈ *x* ∨ *y* only when *x* ≤ *y*. So its join and its meet give the same order, and
it is an [ordered superlattice](ordered-superlattice.md), the superlattice of the
literature. No other hyperlattice is.

[`make-hyperlattice`](hyperlattice.md) asks for this unless told otherwise, and then
makes a `strong-hyperlattice`. Under the class are [`lattice`](lattice.md),
[`probabilistic-hyperlattice`](probabilistic-hyperlattice.md), whose laws make it
strong (P5 of
[ROADMAP.md](https://github.com/thephoeron/hyperlattices/blob/main/ROADMAP.md)), and
[`orthomodular-hyperlattice`](orthomodular-hyperlattice.md), which asks for it.

## The class

### `strong-hyperlattice`

A hyperlattice in which *y* ∈ *x* ∨ *y* only when *x* ≤ *y*. Its axioms are a
hyperlattice's, `:strong` and `:order`. The package exports the class alone.

```lisp
(defparameter *u* (upset-hyperlattice (chain-lattice 3)))

(type-of *u*)                      ; => STRONG-HYPERLATTICE
(join-set *u* 0 1)                 ; => (1 2)
(typep *u* 'ordered-superlattice)  ; => T
(typep (lashkenari-davvaz-hyperlattice) 'strong-hyperlattice)  ; => NIL
```

`:strong` comes first in the list, because it names what is wrong with the join of
a hyperlattice that isn't strong:

```lisp
(make-hyperlattice '(0 1) (constantly '(0 1)) #'min)
;; signals AXIOM-VIOLATION: Axiom :STRONG (if y is in x join y, then x meet y = x) fails for 1, 0.
(type-of (make-hyperlattice '(0 1) (constantly '(0 1)) #'min :strong nil))
;; => HYPERLATTICE
```

To ask a structure that was made without the condition, use
[`strong-p`](finite-hyperstructure.md#axioms).

## Methods

### `direct-product` *first second* `&key` *check*

The method on two strong hyperlattices, as for [superlattices](superlattice.md). The
product is strong.

## Source

- S. Rasouli and B. Davvaz, "Lattices derived from hyperlattices", *Comm. Algebra*
  38 (2010) 2720–2737, as listed in the README's references.
