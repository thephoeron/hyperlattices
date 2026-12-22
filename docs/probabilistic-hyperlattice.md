# Probabilistic hyperlattices

Package: `hyperlattices/probabilistic-hyperlattice`, also exported from
`hyperlattices`.

A **probabilistic hyperlattice** is the postulate of milestone 1.2.0 of
[ROADMAP.md](https://github.com/thephoeron/hyperlattices/blob/main/ROADMAP.md):
a generalization of Narens's probabilistic lattices from lattices to join
hyperlattices. It is a finite bounded join hyperlattice, ordered by its
meet (*x* ≤ *y* when *x* ∧ *y* = *x*), with a map P into the rationals
such that

- P(0) = 0 and P(1) = 1,
- *x* < *y* implies P(*x*) < P(*y*), and
- a hyper-valuation law, which replaces the valuation law
  P(*x* ∨ *y*) + P(*x* ∧ *y*) = P(*x*) + P(*y*) of a
  [probabilistic lattice](probabilistic-lattice.md).

The join of a hyperlattice is a set, so the law has to say which elements
of *x* ∨ *y* it speaks of. The library offers three readings, and a
structure records the one it satisfies:

| Reading | Law, for all *x* and *y* |
| --- | --- |
| `:least` (A), the default | P(*x*) + P(*y*) = P(*x* ∧ *y*) + min { P(*z*) : *z* ∈ *x* ∨ *y* } |
| `:every` (B) | P(*x*) + P(*y*) = P(*x* ∧ *y*) + P(*z*) for every *z* ∈ *x* ∨ *y* |
| `:bound` (C) | P(*x*) + P(*y*) ≤ P(*x* ∧ *y*) + P(*z*) for every *z* ∈ *x* ∨ *y* |

(B) implies (A), and (A) implies (C). On a lattice every join is one element, so (A)
and (B) are the valuation law, and (C) is only its inequality. A probabilistic
hyperlattice with reading (B), of any size, is a probabilistic lattice (P9 of the
roadmap): the law leaves room for one element in each join. Every axiom is
checked exactly, in rational arithmetic, and a failure names its
witnesses, as for the other types.

The class `probabilistic-hyperlattice` is a subclass of
[`strong-hyperlattice`](strong-hyperlattice.md): under each reading the laws make the
join strong (P5 of the roadmap). It is a superclass of
[`probabilistic-lattice`](probabilistic-lattice.md), which also has
[`lattice`](lattice.md) as a superclass. The package exports the class.
The generic functions on this page are in
[the generic interface](generic-interface.md): two have their methods on
`hyperlattice`, with a second method of `make-probabilistic-hyperlattice`
on `lattice`, and three on `probabilistic-hyperlattice`.

## The class

### `probabilistic-hyperlattice`

A finite bounded join hyperlattice with a probability. Its required
axioms are a strong hyperlattice's and `:bounded`, `:probability-normalized`,
`:probability-strictly-monotone` and `:hyper-valuation` (see
[the axioms](finite-hyperstructure.md#axioms)). A probabilistic lattice
requires all of these and the valuation law as well.

### `make-probabilistic-hyperlattice` *hyperlattice probability* `&key` *reading check*

Make a probabilistic hyperlattice from the bounded *hyperlattice* and
*probability*, a function of an element or an alist from elements to
values. Every value must be a rational. *reading* is `:least` (the
default), `:every` or `:bound`. A hyperlattice with no zero or no unit,
an unknown reading or a value that is not a rational signals
[`hyperlattice-error`](conditions.md). With *check* (the default) the
hyperlattice axioms and the three probability axioms are checked, and the
first that fails signals [`axiom-violation`](conditions.md) with
witnesses. *hyperlattice* need not have been checked for being strong. With *check* and
reading `:every` it returns a `probabilistic-lattice`.

The upset hyperlattice of the chain 0 < 1 < 2 joins *x* and *y* to every
element at or above both. With P = 0, 1/2, 1, reading (A) holds, and
reading (B) fails at once: 0 ∨ 0 = {0, 1, 2} would need P(0) + P(0) to
equal P(0) + P(1).

```lisp
(defparameter *h* (upset-hyperlattice (chain-lattice 3)))
(defparameter *p* (make-probabilistic-hyperlattice *h* '((0 . 0) (1 . 1/2) (2 . 1))))

(join-set *h* 0 1)                 ; => (1 2)
(probability-reading *p*)          ; => :LEAST
(typep *p* 'lattice)               ; => NIL
(make-probabilistic-hyperlattice *h* '((0 . 0) (1 . 1/2) (2 . 1)) :reading :every)
;; signals AXIOM-VIOLATION: Axiom :HYPER-VALUATION (P(x) + P(y) = P(x meet y) + P on x join y, as the structure's reading takes it) fails for 0, 0.
```

Example 3 of Soltani Lashkenari and Davvaz has no unit, so it carries no
probability:

```lisp
(bounded-p (lashkenari-davvaz-hyperlattice))  ; => NIL
```

Given a [`lattice`](lattice.md), `make-probabilistic-hyperlattice`
returns a `probabilistic-lattice` with the reading it was given, which asks the
valuation law of Narens whatever its reading. With reading `:bound` and a probability
for which that law fails, it returns a `probabilistic-hyperlattice` on the lattice.

```lisp
(class-name (class-of (make-probabilistic-hyperlattice (chain-lattice 3)
                                                       '((0 . 0) (1 . 1/2) (2 . 1))
                                                       :reading :bound)))
;; => PROBABILISTIC-LATTICE
(type-of (make-probabilistic-hyperlattice
          (pentagon-lattice)
          '((:bottom . 0) (:a . 1/3) (:b . 2/3) (:c . 1/3) (:top . 1))
          :reading :bound))
;; => PROBABILISTIC-HYPERLATTICE
```

### `hyper-valuation-p` *hyperlattice probability* `&key` *reading*

True when *probability*, given as for `make-probabilistic-hyperlattice`,
is a probability valuation on the bounded *hyperlattice* under *reading*:
P(0) = 0, P(1) = 1, monotone but not necessarily strictly, and satisfying
the hyper-valuation law. It is to `make-probabilistic-hyperlattice` what
[`probability-valuation-p`](probabilistic-lattice.md) is to
`make-probabilistic-lattice`. The second value is (*axiom* .
*witnesses*) for the first axiom that fails.

```lisp
(hyper-valuation-p *h* '((0 . 0) (1 . 1/2) (2 . 1)) :reading :every)
;; => NIL, (:HYPER-VALUATION 0 0)
(hyper-valuation-p *h* '((0 . 0) (1 . 1/2) (2 . 1)) :reading :bound)
;; => T, NIL
(hyper-valuation-p *h* '((0 . 0) (1 . 1) (2 . 1)))
;; => T, NIL
```

On the pentagon lattice N₅ with its normalized height, reading (C) holds
and the valuation law fails, at the two elements of height 1:

```lisp
(hyper-valuation-p (pentagon-lattice)
                   '((:bottom . 0) (:a . 1/3) (:b . 2/3) (:c . 1/3) (:top . 1))
                   :reading :bound)
;; => T, NIL
(hyper-valuation-p (pentagon-lattice)
                   '((:bottom . 0) (:a . 1/3) (:b . 2/3) (:c . 1/3) (:top . 1)))
;; => NIL, (:HYPER-VALUATION :A :C)
```

### `probability` *structure x*

The probability of the element *x*.

### `probabilities` *structure*

A fresh alist of (*element* . *probability*), in carrier order.

### `probability-reading` *structure*

The reading of the hyper-valuation law that *structure* satisfies. A
probabilistic lattice made by `make-probabilistic-lattice` or
`height-probability` reads `:least`; it satisfies the valuation law, and
so all three.

```lisp
(probabilities *p*)                ; => ((0 . 0) (1 . 1/2) (2 . 1))
(probability *p* 1)                ; => 1/2
(probability-reading (height-probability (diamond-lattice)))  ; => :LEAST
```

On the upset hyperlattice of the subsets of {*a*, *b*}, reading (A) is
the valuation law of the Boolean lattice, so P(*a*) + P(*b*) = 1:

![Hasse diagram of the upset hyperlattice of the subsets of {a, b}, ordered by its meet, with the probability of each element](assets/images/hasse/b2-upset-probability.svg)

```lisp
(defparameter *b* (upset-hyperlattice (boolean-lattice 2)))

(join-set *b* 1 1)                 ; => (1 3)
(probabilities (make-probabilistic-hyperlattice *b* '((0 . 0) (1 . 1/3) (2 . 2/3) (3 . 1))))
;; => ((0 . 0) (1 . 1/3) (2 . 2/3) (3 . 1))
(hyper-valuation-p *b* '((0 . 0) (1 . 1/3) (2 . 1/3) (3 . 1)))
;; => NIL, (:HYPER-VALUATION 1 2)
(hyper-valuation-p *b* '((0 . 0) (1 . 1/3) (2 . 1/3) (3 . 1)) :reading :bound)
;; => T, NIL
```

## What the tests found

The tests check the three readings by brute force against a model of
their own, as ROADMAP.md asks. In short:

- On every lattice of 2 to 8 elements with its normalized height, (A)
  and (B) hold exactly when the lattice is modular. (C) holds on every
  modular one and on 1, 6, 30 and 142 non-modular lattices of 5, 6, 7
  and 8 elements.
- On the upset hyperlattice of every lattice of 2 to 6 elements, with
  every strictly monotone probability in sixths, (A) holds exactly when
  the lattice satisfies the valuation law, and (B) never holds.
- Over every join hyperlattice on the meet of a lattice of 2 to 4
  elements, with every strictly monotone probability in twelfths, (A)
  implies (C), and (B) holds only where the join is the lattice's own.

The counts are in ROADMAP.md, and [Testing](testing.md) says how to run
the checks.

## Sources

- L. Narens, *Probabilistic Lattices: With Applications to Psychology*,
  Advanced Series on Mathematical Psychology, World Scientific (2015):
  Def. 4.8 (the L-probability function), as the 1.0.1 roadmap paraphrases
  it from the book's pages.
- A. Soltani Lashkenari and B. Davvaz, *An. Şt. Univ. Ovidius Constanţa*
  25(2) (2017), as listed in the README's references: the axioms of a
  join hyperlattice and Example 3.
