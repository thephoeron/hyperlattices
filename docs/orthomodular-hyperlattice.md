# Orthomodular hyperlattices

Package: `hyperlattices/orthomodular-hyperlattice`, also exported from
`hyperlattices`.

An **orthomodular hyperlattice** is the postulate of milestone 1.5.0 of
[ROADMAP.md](https://github.com/thephoeron/hyperlattices/blob/main/ROADMAP.md),
on which [quantum hyperlattices](quantum-hyperlattice.md) are built. It is not
a published definition.

The meet of a finite [hyperlattice](hyperlattice.md) with a unit gives an
order, and with it a lattice L on the same elements. On this page *x* ⊔ *y* is
the join of L, one element, and *x* ∨ *y* the hyperjoin, a set. An orthomodular
hyperlattice is one in which

- the hyperjoin is [strong](finite-hyperstructure.md#axioms): *y* ∈ *x* ∨ *y*
  only when *x* ≤ *y*;
- L is an [orthomodular lattice](ortholattice.md), with an orthocomplement
  *x* ↦ *x*⊥; and
- *x* ⊔ *y* ∈ *x* ∨ *y* whenever *x* ⊥ *y*, that is, *x* ≤ *y*⊥.

Two hyperjoins come with the library. On MO₂, a qubit measured along two axes
with the outcomes *a* and *a*⊥ along one and *b* and *b*⊥ along the other:

| The superposition join: *a* ∨ *a*⊥ = {1, *b*, *b*⊥} | The upset join: *a* ∨ 0 = {*a*, 1} |
|:-:|:-:|
| ![Hasse diagram of MO2 with the superposition join of a and a' marked: the unit, b and b'](assets/images/hasse/mo2-superposition-join.svg) | ![Hasse diagram of MO2 with the upset join of a and 0 marked: a and the unit](assets/images/hasse/mo2-upset-join.svg) |

In the upset hyperlattice a join holds everything above *x* ⊔ *y*. In the
superposition join, the join of two outcomes of one measurement holds the
certain event and the outcomes that are superpositions of the two.

An orthomodular lattice is an orthomodular hyperlattice with a single-valued
join, so `orthomodular-lattice` has two superclasses, and so do the classes
below it:

```
strong-hyperlattice
├── lattice
│   └── ortholattice
│       └── orthomodular-lattice
└── orthomodular-hyperlattice
    ├── orthomodular-lattice
    ├── quantum-hyperlattice
    └── projection-hyperlattice
```

## The class

### `orthomodular-hyperlattice`

A strong hyperlattice whose meet gives an orthomodular lattice. Its required axioms are
a [strong hyperlattice](strong-hyperlattice.md)'s, `:bounded`, the four of an
orthomodular lattice, `:orthocomplement-involution`,
`:orthocomplement-order-reversing`, `:orthocomplement-complement` and
`:orthomodular`, and `:orthogonal-join`, the last condition above (see
[the axioms](finite-hyperstructure.md#axioms)). In the four that come from
lattices, the joins are joins of L.

## Making them

### `superposition-hyperlattice` *lattice* `&key` *check*

The hyperlattice on *lattice* with Nakano's hyperjoin

  *x* ∨ *y* = {*z* : *x* ⊔ *z* = *y* ⊔ *z* = *x* ⊔ *y*}

and *lattice*'s own meet. *lattice* must be [modular](lattice.md), since the
hyperjoin is associative exactly then; another signals
[`hyperlattice-error`](conditions.md) with a triple that breaks the law. The
subspaces of a finite-dimensional space form a modular lattice, so any finite
set of them that is closed under span and intersection will do.

Given an `orthomodular-lattice` it returns an `orthomodular-hyperlattice`, and
given a [quantum lattice](quantum-lattice.md) a
[quantum hyperlattice](quantum-hyperlattice.md) with the same state. Any other
modular lattice gives a [`strong-hyperlattice`](strong-hyperlattice.md) and no more.

```lisp
(defparameter *mo2* (horizontal-lattice 2))
(defparameter *super* (superposition-hyperlattice *mo2*))

(join-set *super* 1 -1)            ; => (2 -2 :TOP)
(join-set *super* 1 2)             ; => (-1 -2 :TOP)
(join-set *super* 1 1)             ; => (:BOTTOM 1)
(typep *super* 'orthomodular-hyperlattice)  ; => T
```

For *x* ⊥ *y*, an element of *x* ∨ *y* other than *x* ⊔ *y* commutes with
neither *x* nor *y*. So a join of orthogonal elements that holds more than one
element marks measurements that can't be made together, and among modular
lattices only the Boolean ones have none:

```lisp
(mapcar (lambda (z) (commutes-p *super* z 1)) (join-set *super* 1 -1))
;; => (NIL NIL T)
(handler-case (superposition-hyperlattice (pasted-lattice '((a b c) (d e f))))
  (hyperlattice-error () :refused))
;; => :REFUSED
(modular-p (pasted-lattice '((a b c) (d e f))))  ; => NIL, (A D (:NOT C))
```

The last lattice lists two unrelated bases of a three-dimensional space, and
nothing else. Its join of *a* and *d* is 1, though the two vectors span only a
plane, which the lattice leaves out.

### `upset-hyperlattice` *lattice* `&key` *check*

[For any lattice](lattice.md) this makes a hyperlattice in which *x* ∨ *y* is
the set of the elements above *x* ⊔ *y*. For an `orthomodular-lattice` the
result is an `orthomodular-hyperlattice` with the same orthocomplement, and for
a quantum lattice a quantum hyperlattice with the same state. Up to 1.4.0 it
was a plain `hyperlattice`.

```lisp
(defparameter *up* (upset-hyperlattice *mo2*))
(join-set *up* 1 :bottom)          ; => (1 :TOP)
(typep *up* 'orthomodular-hyperlattice)  ; => T
```

### `make-orthomodular-hyperlattice` *hyperlattice orthocomplement* `&key` *check*

Make one from a hyperlattice of your own and *orthocomplement*, a function of
an element or an alist from elements to elements. *hyperlattice* must have a
zero and a unit. With *check* (the default) every axiom is checked, and the
first that fails signals [`axiom-violation`](conditions.md) with witnesses.
Given a `lattice`, it returns an `orthomodular-lattice`.

The hexagon O₆ is refused, although *y* ∈ *x* ∨ (*x*⊥ ∧ *y*) whenever
*x* ≤ *y* in its upset hyperlattice. That weaker condition holds in the upset
hyperlattice of every ortholattice, so it can't be the orthomodular law:

```lisp
(defparameter *hexagon*
  (lattice-from-order '(0 a b not-b not-a 1)
                      (lambda (x y)
                        (or (eql x y) (eql x 0) (eql y 1)
                            (and (eq x 'a) (eq y 'b))
                            (and (eq x 'not-b) (eq y 'not-a))))))

(make-orthomodular-hyperlattice (upset-hyperlattice *hexagon*)
                                '((0 . 1) (a . not-a) (b . not-b)
                                  (not-b . b) (not-a . a) (1 . 0)))
;; signals AXIOM-VIOLATION: Axiom :ORTHOMODULAR (x <= y implies y = x join (x' meet y)) fails for A, B.
```

## Asking them

### `meet-lattice` *structure*

The orthomodular lattice L of the meet: the same elements, order and
orthocomplement, with *x* ⊔ *y* for the join. Whatever this page does not
offer on the hyperlattice itself, such as its [blocks](ortholattice.md), you
can ask of L. An orthomodular lattice is its own.

```lisp
(join (meet-lattice *super*) 1 -1)       ; => :TOP
(blocks (meet-lattice *super*))          ; => ((:BOTTOM 1 -1 :TOP) (:BOTTOM 2 -2 :TOP))
(eq *mo2* (meet-lattice *mo2*))          ; => T
```

`orthocomplement`, `orthogonal-p` and `commutes-p` are the same as on
[ortholattices](ortholattice.md): they depend on L only.

```lisp
(orthocomplement *super* 1)        ; => -1
(orthogonal-p *super* 1 2)         ; => NIL
```

The [`direct-product`](superlattice.md) of two orthomodular hyperlattices is
one, with both operations and the orthocomplement taken in each factor.

## What the tests found

- On all 84 ortholattices of 2 to 12 elements, the upset hyperlattice satisfies
  the weaker condition above. The library accepts it on the 10 orthomodular
  ones and refuses it on the other 74.
- The superposition join satisfies the postulate on the 8 of those 10 that are
  modular, and fails only associativity on the other 2.
- There are 46 ways to join the orthogonal pairs of 2² in a strong
  hyperlattice, and 1633 on MO₂, 19 of them preserved by every automorphism.
  Each holds *x* ⊔ *y* in *x* ∨ *y*. On 2³ that is no longer so: of the 903
  ways preserved by every automorphism, 350 leave it out, and the last
  condition of the postulate refuses those.
- The operation *x* ∘ *y* = {*z* ≤ *x* ⊔ *y* : *z* commutes with *x* and
  *y*} of a published *quantum hyperstructure* makes a hyperlattice on the 3
  Boolean lattices among the 10 and on no other, and is strong on none.

The counts are in ROADMAP.md, and [Testing](testing.md) says how to run the
checks.

## Sources

- N. Cangiotti, A. Linzi and E. Talotti, "L-mosaics and orthomodular lattices",
  *Ital. J. Pure Appl. Math.* 54 (2025) 39–55,
  [arXiv 2501.14793v1](https://arxiv.org/abs/2501.14793v1): the superposition
  join on ortholattices, Def. 3.1 (p. 45), and Fact 4.4 (p. 51), that it is
  associative exactly when the lattice is modular. Page numbers are the
  journal's; what is used here is the same in both versions.
- T. Nakano, "Rings and partly ordered systems", *Math. Z.* 99 (1967) 355–376:
  the origin of the hyperjoin. It was not read for this library.
- N. Cangiotti and A. Linzi, "Towards a Theory of Quantum Hyperstructures",
  *Quantum Rep.* 8 (2026) 128, DOI
  [10.3390/quantum8040128](https://doi.org/10.3390/quantum8040128): Prop. 1,
  the operation *x* ∘ *y*.
