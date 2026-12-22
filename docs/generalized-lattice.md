# Generalized lattices

Package: `hyperlattices/generalized-lattice`, also exported from `hyperlattices`.

A **generalized lattice** in this library is a poset with a join and a meet, both
hyperoperations, that agree with its order. For all *x* and *y* these three say
the same:

1. *x* ≤ *y*
2. *y* ∈ *x* ∨ *y*
3. *x* ∈ *x* ∧ *y*

Both operations are commutative and never empty. They need not be associative.

This is what [multilattices](multilattice.md),
[ordered superlattices](ordered-superlattice.md),
[strong hyperlattices](strong-hyperlattice.md) and [lattices](lattice.md) have in
common. A [hyperlattice](hyperlattice.md) is one exactly when it is strong: its
meet orders it, and "strong" says that its join gives the same order.

The name is wider here than in the literature. The generalised lattices of Murty
and Swamy (1978) and of Kishore, Murty, Ramani and Patnaik (2009) are
multilattices in the terms of this library, in which the join is the set of minimal
upper bounds. The version 0.1.5 of this library had a class of this name, above
`lattice` and `hyperlattice`. The class here is new code under that name.

## The class

### `generalized-lattice`

A partial order that a join and a meet both give. Its axioms are the non-empty and
the commutative axioms of both operations and `:order`, which holds the three
statements above and the laws of a partial order.

### `make-generalized-lattice` *elements join meet* `&key` *test check extra-axioms*

Make a generalized lattice on *elements*. *join* and *meet* are functions of two
elements that return a list of elements. The keywords are as for
[`make-superlattice`](superlattice.md).

On the poset with `a` and `b` below `c` and `d`, let the join be the minimal upper
bounds and the meet all lower bounds:

![Hasse diagram of the poset with a and b both below c and d, between a zero and a unit, with the minimal upper bounds of a and b marked](assets/images/hasse/crown-join.svg)

```lisp
(defparameter *crown*
  (make-poset '(0 a b c d 1)
              (lambda (x y)
                (or (eql x y) (eql x 0) (eql y 1)
                    (and (member x '(a b)) (member y '(c d)) t)))))
(defparameter *m*
  (make-multilattice (elements *crown*) (lambda (x y) (leq *crown* x y))))

(defparameter *g*
  (make-generalized-lattice (elements *crown*)
                            (lambda (x y) (join-set *m* x y))
                            (lambda (x y)
                              (intersection (principal-ideal *crown* x)
                                            (principal-ideal *crown* y)))))

(join-set *g* 'a 'b)               ; => (C D)
(meet-set *g* 'c 'd)               ; => (0 A B)
(join-leq *g* 'a 'c)               ; => T
```

It is no superlattice, because its join isn't associative, and no multilattice,
because its meet holds more than the maximal lower bounds:

```lisp
(axiom-violations *g* :axioms '(:join-associative :minimal-bounds))
;; => ((:JOIN-ASSOCIATIVE A B C) (:MINIMAL-BOUNDS A A))
```

Operations that disagree with each other are refused:

```lisp
(make-generalized-lattice '(0 1) (constantly '(0 1)) (lambda (x y) (list (min x y))))
;; signals AXIOM-VIOLATION: Axiom :ORDER (y is in x join y, and x in x meet y, exactly when x <= y, a partial order) fails for 1, 0.
```

## Methods

### `direct-product` *first second* `&key` *check*

The method on two generalized lattices, as for [superlattices](superlattice.md).
The more specific types have methods of their own.

## Sources

- M. K. Murty and U. M. Swamy, "Distributive partially ordered sets", *Aligarh Bull.
  Math.* 8 (1978) 1–16, and P. R. Kishore, M. K. Murty, V. S. Ramani and M. D. P.
  Patnaik, "On generalised lattices", *Southeast Asian Bull. Math.* 33 (2009)
  1091–1104: the narrower use of the name. Neither was read. The definition is as
  P. R. Kishore reports it in *IJSIMR* 2(2) (2014) 165–170, read in summary.
