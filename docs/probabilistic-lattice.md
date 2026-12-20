# Probabilistic lattices

Package: `hyperlattices/probabilistic-lattice`, also exported from
`hyperlattices`.

A **probabilistic lattice** is a finite lattice with an L-probability
function (Narens 2015, Def. 4.8): a map P into the rationals with

- P(0) = 0 and P(1) = 1,
- *x* < *y* implies P(*x*) < P(*y*), and
- the valuation law P(*x* ∨ *y*) + P(*x* ∧ *y*) = P(*x*) + P(*y*).

Every axiom is checked exactly, in rational arithmetic, and a failure
names its witnesses, as for the other types. A finite lattice with at
least two elements carries an L-probability exactly when it is modular:
Narens's Thm. 4.11 gives one direction, and the normalized height
function of a finite modular lattice the other.

Two points differ from Narens. Probabilities are rationals, not values in
a nonstandard extension of [0, 1]; for finite lattices nothing is lost,
since the normalized height function is a rational L-probability. And a
one-element lattice, though modular, has no L-probability, because there
0 = 1. [ROADMAP.md](https://github.com/thephoeron/hyperlattices/blob/main/ROADMAP.md)
has the definitions and results from the book, and the brute-force
checks that the tests run.

The class `probabilistic-lattice` is a subclass of
[`lattice`](lattice.md), so every lattice operation and property applies
to it, and of
[`probabilistic-hyperlattice`](probabilistic-hyperlattice.md), so it is a
probabilistic hyperlattice whose joins are single elements. The package
exports the class. The generic functions on this page are in
[the generic interface](generic-interface.md): four have their methods on
`lattice`, since they take any lattice and a probability, and
`probability` and `probabilities` have theirs on
`probabilistic-hyperlattice`, the superclass. The package uses
`common-lisp`, `hyperlattices/generic-interface` and
`hyperlattices/conditions`.

## The class

### `probabilistic-lattice`

A finite lattice with an L-probability. Its required axioms are a
lattice's, a probabilistic hyperlattice's (`:probability-normalized`,
`:probability-strictly-monotone` and `:hyper-valuation`) and
`:probability-valuation` (see
[the axioms](finite-hyperstructure.md#axioms)). On a lattice
`:hyper-valuation` asks nothing that `:probability-valuation` does not.

### `make-probabilistic-lattice` *lattice probability* `&key` *check*

Make a probabilistic lattice from *lattice* and *probability*, a function
of an element or an alist from elements to values. Every value must be a
rational; anything else signals [`hyperlattice-error`](conditions.md).
With *check* (the default) the lattice axioms and the three probability
axioms are checked, and the first that fails signals
[`axiom-violation`](conditions.md) with witnesses.

### `probability` *structure x*

The probability of the element *x*.

### `probabilities` *structure*

A fresh alist of (*element* . *probability*), in carrier order.

```lisp
(defparameter *p*
  (make-probabilistic-lattice (boolean-lattice 2)
                              (lambda (x) (case x (0 0) (1 1/3) (2 2/3) (3 1)))))

(probability *p* 1)                ; => 1/3
(probabilities *p*)                ; => ((0 . 0) (1 . 1/3) (2 . 2/3) (3 . 1))
(handler-case (make-probabilistic-lattice (boolean-lattice 2)
                                          '((0 . 0) (1 . 0.5) (2 . 0.5) (3 . 1)))
  (hyperlattice-error (c) (princ-to-string c)))
;; => "The probability of 1 must be a rational, not 0.5."
```

A weight of 0 on an atom breaks strict monotonicity:

```lisp
(make-probabilistic-lattice (boolean-lattice 2) '((0 . 0) (1 . 0) (2 . 1) (3 . 1)))
;; signals AXIOM-VIOLATION: Axiom :PROBABILITY-STRICTLY-MONOTONE (x < y implies P(x) < P(y)) fails for 0, 1.
```

## Height probabilities and L-probabilistic lattices

### `height-probability` *lattice*

The probabilistic lattice whose probability is the height of each element
(the length of a longest chain from the zero up to it) divided by the
height of the lattice. On a finite modular lattice the height function is
a strictly monotone valuation, so this is an L-probability. Signals
[`hyperlattice-error`](conditions.md) when *lattice* is not modular
(Narens, Thm. 4.11) or has only one element.

![Hasse diagram of M3 with the probability of each element](assets/images/hasse/m3-probability.svg)

```lisp
(probabilities (height-probability (diamond-lattice)))
;; => ((:BOTTOM . 0) (:A . 1/2) (:B . 1/2) (:C . 1/2) (:TOP . 1))
(probabilities (height-probability (chain-lattice 4)))
;; => ((0 . 0) (1 . 1/3) (2 . 2/3) (3 . 1))
(modular-p (height-probability (diamond-lattice)))  ; => T, NIL
```

### `l-probabilistic-p` *lattice*

True when *lattice* carries an L-probability function with rational
values; for a finite lattice, exactly when it is modular and has at least
two elements. The second value is the `height-probability` of *lattice*
when it does, and otherwise a triple (*x* *y* *z*) on which modularity
fails, or `nil` for a one-element lattice.

```lisp
(l-probabilistic-p (pentagon-lattice))    ; => NIL, (:A :C :B)
(l-probabilistic-p (chain-lattice 1))     ; => NIL, NIL
(typep (nth-value 1 (l-probabilistic-p (diamond-lattice))) 'probabilistic-lattice)
;; => T
```

### `probability-valuation-p` *lattice probability*

True when *probability*, given as for `make-probabilistic-lattice`, is a
probability valuation on *lattice*: P(0) = 0, P(1) = 1, monotone but not
necessarily strictly, and satisfying the valuation law. This is the form
of Narens (2017) for topological algebras, where a non-null event may
have probability 0. The second value is (*axiom* . *witnesses*) for the
first axiom that fails.

```lisp
(probability-valuation-p (boolean-lattice 2) '((0 . 0) (1 . 0) (2 . 1) (3 . 1)))
;; => T, NIL
(probability-valuation-p (diamond-lattice)
                         '((:bottom . 0) (:a . 1/2) (:b . 1/2) (:c . 1/3) (:top . 1)))
;; => NIL, (:PROBABILITY-VALUATION :A :C)
```

## Sources

- L. Narens, *Probabilistic Lattices: With Applications to Psychology*,
  Advanced Series on Mathematical Psychology, World Scientific (2015):
  Def. 4.8 (the L-probability function) and Thm. 4.11 (an L-probabilistic
  lattice is modular), as the 1.0.1 roadmap paraphrases them from the
  book's pages.
- L. Narens, "Topological and Orthomodular Modeling of Context in
  Behavioral Science", *Frontiers in Physics* 5:4 (2017): probability
  valuations.
- OEIS A006966 and A006981, and J. Kohonen, "Generating modular lattices
  of up to 30 elements", arXiv:1708.03750: the counts of lattices and
  modular lattices that the tests' enumeration is checked against.
