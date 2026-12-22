# Multilattices

Package: `hyperlattices/multilattice`, also exported from `hyperlattices`.

A **multilattice** (Benado, 1955) is a poset in which any two elements have
minimal upper bounds, every upper bound of the two is above one of those, and the
same holds turned upside down. Here *x* ∨ *y* is the set of the minimal upper bounds
of *x* and *y*, and *x* ∧ *y* that of their maximal lower bounds. In a finite poset
every bound lies beyond a nearest one, so a finite poset is a multilattice as soon
as any two elements have some upper and some lower bound.

A lattice is a multilattice in which every one of these sets has one element. No
other multilattice is associative (P14 of
[ROADMAP.md](https://github.com/thephoeron/hyperlattices/blob/main/ROADMAP.md)), so
none is a [superlattice](superlattice.md). The class `multilattice` is a subclass of
[`generalized-lattice`](generalized-lattice.md) and a superclass of
[`lattice`](lattice.md).

## The class

### `multilattice`

A poset with its nearest bounds for operations. Its axioms are those of a
generalized lattice and `:minimal-bounds`.

### `make-multilattice` *elements leq* `&key` *test check*

Make the multilattice of the partial order *leq* on *elements*, a function of two
elements that is true when the first is below or equal to the second. With *check*
(the default) the constructor checks that *leq* is a partial order and that no join
or meet is empty, and signals [`axiom-violation`](conditions.md) with witnesses
otherwise.

![Hasse diagram of the poset with a and b both below c and d, between a zero and a unit, with the minimal upper bounds of a and b marked](assets/images/hasse/crown-join.svg)

```lisp
(defparameter *m*
  (make-multilattice '(0 a b c d 1)
                     (lambda (x y)
                       (or (eql x y) (eql x 0) (eql y 1)
                           (and (member x '(a b)) (member y '(c d)) t)))))

(join-set *m* 'a 'b)               ; => (C D)
(meet-set *m* 'c 'd)               ; => (A B)
(join *m* 'a 'c)                   ; => C
```

Its join isn't associative. `a` ∨ (`b` ∨ `c`) is {`c`}, and (`a` ∨ `b`) ∨ `c` holds
the unit as well:

```lisp
(join-sets *m* '(a) (join-set *m* 'b 'c))  ; => (C)
(join-sets *m* (join-set *m* 'a 'b) '(c))  ; => (C 1)
(axiom-violations *m* :axioms '(:join-associative :meet-associative))
;; => ((:JOIN-ASSOCIATIVE A B C) (:MEET-ASSOCIATIVE A C D))
```

`make-multilattice` returns a `multilattice` even when the order is a lattice.
[`lattice-from-order`](lattice.md) makes a lattice.

```lisp
(defparameter *divisors*
  (make-multilattice '(1 2 3 6) (lambda (x y) (zerop (mod y x)))))
(type-of *divisors*)               ; => MULTILATTICE
(isomorphic-p *divisors* (boolean-lattice 2))  ; => T
```

A pair with no upper bound is refused:

```lisp
(make-multilattice '(a b) #'eql)
;; signals AXIOM-VIOLATION: Axiom :JOIN-NONEMPTY (every join is a non-empty set) fails for A, B.
```

## Methods

### `direct-product` *first second* `&key` *check*

The method on two multilattices. The nearest bounds of two pairs are the pairs of
nearest bounds, so the product is a multilattice.

## Sources

- M. Benado introduced multilattices in 1955. That paper was not read. The
  definition is the one B. B. Koguep Njionou, L. Kwuida and C. Lele give in "Formal
  Concepts and Residuation on Multilattices", *Fundamenta Informaticae* 188(4)
  (2023), read as [arXiv 2006.07415v3](https://arxiv.org/abs/2006.07415v3),
  Definition 2. Whether that version matches the published paper has not been
  determined.
