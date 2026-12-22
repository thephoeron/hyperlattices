# Ortholattices and orthomodular lattices

Package: `hyperlattices/ortholattice`, also exported from `hyperlattices`.

An **ortholattice** is a lattice with an orthocomplement: a map
*x* ↦ *x*⊥ such that

- *x*⊥⊥ = *x*;
- *x* ≤ *y* implies *y*⊥ ≤ *x*⊥; and
- *x* ∧ *x*⊥ = 0 and *x* ∨ *x*⊥ = 1.

It is an **orthomodular lattice** when *x* ≤ *y* implies
*y* = *x* ∨ (*x*⊥ ∧ *y*). The orthomodular law is what is left of
distributivity for the propositions about a quantum system. Every Boolean
lattice is orthomodular, with the set complement; the subspaces of a Hilbert
space form an orthomodular lattice, with the orthogonal complement, that is
not distributive.

Two elements are **orthogonal**, *x* ⊥ *y*, when *x* ≤ *y*⊥. Orthogonal
elements meet in 0, but elements that meet in 0 need not be orthogonal, and
the difference is the point of the next page,
[quantum lattices](quantum-lattice.md). An element *x* **commutes** with *y*
when *x* = (*x* ∧ *y*) ∨ (*x* ∧ *y*⊥). A **block** is a maximal set of
elements that commute with one another. Each block is a Boolean lattice, and
models one **context**: the outcomes of a measurement, or of measurements
that can be made together.

The smallest orthomodular lattice that is not Boolean is MO₂, two blocks of
four elements that share only 0 and 1. It models a qubit measured along two
axes, with *k* and −*k* for "up" and "down" along axis *k*:

![Hasse diagram of MO2, two blocks of four elements that share 0 and 1](assets/images/hasse/mo2.svg)

The classes are under [`lattice`](lattice.md):

```
lattice
└── ortholattice
    └── orthomodular-lattice
        ├── quantum-lattice
        │   └── decoherence-quantum-lattice
        └── projection-lattice
```

`orthomodular-lattice` has a second superclass,
[`orthomodular-hyperlattice`](orthomodular-hyperlattice.md): an orthomodular
lattice is one with a single-valued join.

The generic functions on this page are in
[the generic interface](generic-interface.md): `make-ortholattice`,
`make-orthomodular-lattice` and `orthocomplementations` have their methods on
`lattice`, `blocks` on `orthomodular-lattice`, and the others on
`ortholattice`. An orthocomplement is something a structure *has*, not
something its lattice determines: MO₂ has three. So an ordinary
[`lattice`](lattice.md), even a Boolean one, is not an ortholattice until you
give it one.

## The classes

### `ortholattice`

A lattice with an orthocomplement. Its required axioms are a lattice's, `:bounded`,
`:orthocomplement-involution`, `:orthocomplement-order-reversing` and
`:orthocomplement-complement` (see
[the axioms](finite-hyperstructure.md#axioms)).

### `orthomodular-lattice`

An ortholattice that also satisfies `:orthomodular`.

## Making them

### `make-ortholattice` *lattice orthocomplement* `&key` *check*

Make an ortholattice from *lattice* and *orthocomplement*, a function of an
element or an alist from elements to elements. With *check* (the default) the
axioms are checked, and the first that fails signals
[`axiom-violation`](conditions.md) with witnesses.

O₆, the hexagon 0 < *a* < *b* < 1 beside 0 < *b*⊥ < *a*⊥ < 1, is the smallest
ortholattice that is not orthomodular: *a* ≤ *b*, but
*a* ∨ (*a*⊥ ∧ *b*) = *a* ∨ 0 = *a*. Every ortholattice that is not
orthomodular has a copy of it inside (Narens, Thm. 2.25):

![Hasse diagram of O6, the hexagon](assets/images/hasse/o6.svg)

```lisp
(defparameter *hexagon*
  (lattice-from-order '(0 a b not-b not-a 1)
                      (lambda (x y)
                        (or (eql x y) (eql x 0) (eql y 1)
                            (and (eq x 'a) (eq y 'b))
                            (and (eq x 'not-b) (eq y 'not-a))))))
(defparameter *o6*
  (make-ortholattice *hexagon* '((0 . 1) (a . not-a) (b . not-b)
                                 (not-b . b) (not-a . a) (1 . 0))))

(orthocomplement *o6* 'a)          ; => NOT-A
(orthomodular-p *o6*)              ; => NIL, (A B)
```

### `make-orthomodular-lattice` *lattice orthocomplement* `&key` *check*

The same for an orthomodular lattice. The subsets of a set, with the set
complement:

```lisp
(defparameter *b3* (make-orthomodular-lattice (boolean-lattice 3) (lambda (x) (logxor x 7))))
(orthocomplement *b3* 1)           ; => 6
(blocks *b3*)                      ; => ((0 1 2 3 4 5 6 7))
```

### `horizontal-lattice` *n*

MO*ₙ*, *n* blocks of four elements that share only 0 and 1. Its elements are
`:bottom`, *k* and −*k* for *k* from 1 to *n*, and `:top`.

```lisp
(defparameter *mo2* (horizontal-lattice 2))
(elements *mo2*)                   ; => (:BOTTOM 1 -1 2 -2 :TOP)
(blocks *mo2*)                     ; => ((:BOTTOM 1 -1 :TOP) (:BOTTOM 2 -2 :TOP))
(join *mo2* 1 2)                   ; => :TOP
(distributive-p *mo2*)             ; => NIL, (1 -1 2)
```

### `pasted-lattice` *blocks* `&key` *check*

The orthomodular lattice pasted from *blocks*, a list of lists of atoms, as
in a Greechie diagram: a line of points for each block, meeting where two
blocks share an atom. Each block gives the Boolean lattice of its subsets,
and two blocks share their 0, their 1, and any common atom with its
orthocomplement. The elements are `:bottom`, `:top`, the atoms,
`(:not a)` for the orthocomplement of the atom *a*, and `(:join a b …)` for the
other subsets of a block. An atom may be anything but `:bottom`, `:top` or a
list, compared with `equal`.

Two blocks may share at most one atom, and blocks that share one need at
least three each. The result is a lattice exactly when no three or four
blocks form a loop (McKay, Megill and Pavičić, Thm. 2.3). Anything else
signals [`hyperlattice-error`](conditions.md).

Two experiments with three outcomes each, which share the outcome *c*:

![Hasse diagram of the pasting of the blocks {a, b, c} and {c, d, e}](assets/images/hasse/two-blocks.svg)

```lisp
(defparameter *two* (pasted-lattice '((a b c) (c d e))))
(elements *two*)
;; => (:BOTTOM A B (:NOT C) C (:NOT B) (:NOT A) :TOP D (:NOT E) E (:NOT D))
(join *two* 'a 'b)                 ; => (:NOT C)
(join *two* 'd 'e)                 ; => (:NOT C)
(length (blocks *two*))            ; => 2
```

## Asking them

### `orthocomplement` *lattice x*

The orthocomplement *x*⊥ of the element *x*.

### `orthogonal-p` *lattice x y*

True when *x* ≤ *y*⊥. On MO₂, 1 and 2 meet in 0 and are not orthogonal: no
measurement has both as outcomes.

```lisp
(orthogonal-p *mo2* 1 -1)          ; => T
(orthogonal-p *mo2* 1 2)           ; => NIL
(meet *mo2* 1 2)                   ; => :BOTTOM
```

### `commutes-p` *lattice x y*

True when *x* = (*x* ∧ *y*) ∨ (*x* ∧ *y*⊥). On an orthomodular lattice this is
symmetric, and that is one of the conditions equivalent to the orthomodular
law. On O₆ it is not:

```lisp
(commutes-p *mo2* 1 -1)            ; => T
(commutes-p *mo2* 1 2)             ; => NIL
(list (commutes-p *o6* 'a 'b) (commutes-p *o6* 'b 'a))  ; => (T NIL)
```

### `orthomodular-p` *lattice*

True when the ortholattice *lattice* satisfies the orthomodular law. The
second value is a pair (*x* *y*) that breaks it.

### `blocks` *lattice*

The blocks of the orthomodular *lattice*, each a list of elements in carrier
order.

### `orthocomplementations` *lattice*

Every orthocomplement of *lattice*, which may be any [`lattice`](lattice.md),
as a list of alists that `make-ortholattice` accepts. The number of
candidates can grow exponentially with the size of the lattice.

```lisp
(length (orthocomplementations (horizontal-lattice 2)))  ; => 3
(orthocomplementations (pentagon-lattice))               ; => NIL
```

### Direct products

The [`direct-product`](superlattice.md) of two ortholattices is an
ortholattice, with the orthocomplement taken in each factor, and that of two
orthomodular lattices is an orthomodular lattice. Up to 1.3.0 every product of
lattices was a plain `lattice`; it still is when a factor has no
orthocomplement. A product is two systems side by side of which only one is
there; it is not the composite of two quantum systems, which
[`tensor-product`](projection-hyperlattice.md#composites) makes from projections.

```lisp
(defparameter *product* (direct-product *mo2* *mo2*))
(class-name (class-of *product*))  ; => ORTHOMODULAR-LATTICE
(orthocomplement *product* '(1 . :bottom))  ; => (-1 . :TOP)
```

## What the tests found

The tests list every ortholattice of 2 to 12 elements with models of their
own, and compare the library with them. In short:

- There are 1, 1, 2, 5, 15 and 60 ortholattices of 2, 4, 6, 8, 10 and 12
  elements, up to an isomorphism that keeps the orthocomplement, and 1, 1, 1,
  2, 2 and 3 of them are orthomodular. These counts have not been compared
  with a published table.
- On all 84, the five conditions of Narens' Thm. 2.25 and his Eq. 2.56 agree.
- Over the lattices of up to 8 elements, 856 maps to complements satisfy
  both De Morgan laws without being involutions. The library refuses each of
  them, so its involution axiom does exclude something.

The counts are in
[ROADMAP.md](https://github.com/thephoeron/hyperlattices/blob/main/ROADMAP.md),
and [Testing](testing.md) says how to run the checks.

## Sources

- L. Narens, *Probabilistic Lattices: With Applications to Psychology*, World
  Scientific (2015), §2.9: Defs. 2.24 to 2.28, Eqs. 2.55 and 2.56, and
  Thm. 2.25, which follows G. Kalmbach, *Orthomodular Lattices* (1983),
  Thm. 2.
- R. J. Greechie, "Orthomodular lattices admitting no states", *J. Combin.
  Theory Ser. A* (1971), DOI
  [10.1016/0097-3165(71)90015-X](https://doi.org/10.1016/0097-3165(71)90015-X):
  the origin of the pasting. It was not read for this library; the rule for
  loops is taken from the next paper.
- B. D. McKay, N. D. Megill and M. Pavičić, "Algorithms for Greechie
  Diagrams", *Int. J. Theor. Phys.* 39 (2000) 2381–2406,
  [arXiv quant-ph/0009039v3](https://arxiv.org/abs/quant-ph/0009039v3):
  Def. 2.2 and Thm. 2.3, p. 4 (loops). Whether the arXiv version matches the published one has not been
  determined.
