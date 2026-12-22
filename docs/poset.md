# Posets

Package: `hyperlattices/poset`, also exported from `hyperlattices`.

A **partially ordered set**, or poset, is a set with a relation ≤ that is
reflexive, transitive and antisymmetric: *x* ≤ *y* and *y* ≤ *x* only when
*x* = *y*. Two elements need not have a least upper bound, or any upper bound.

The class `poset` is a subclass of [`preordered-set`](preordered-set.md). Under it
are [`generalized-lattice`](generalized-lattice.md), whose operations agree with
the order, every [`hyperlattice`](hyperlattice.md), which its meet orders, and the
[projections](projection-hyperlattice.md). A poset of its own has no join or meet.

## The class

### `poset`

A carrier with a partial order. Its axioms are `:preorder` and `:antisymmetric`.

### `make-poset` *elements leq* `&key` *test check*

Make a poset on *elements* from *leq*, a function of two elements that is true
when the first is below or equal to the second. *test* and *check* are as for
[`make-preordered-set`](preordered-set.md).

The smallest poset with a zero and a unit that is no lattice: `a` and `b` are both
below `c` and `d`.

![Hasse diagram of the poset with a and b both below c and d, between a zero and a unit](assets/images/hasse/crown.svg)

```lisp
(defparameter *crown*
  (make-poset '(0 a b c d 1)
              (lambda (x y)
                (or (eql x y) (eql x 0) (eql y 1)
                    (and (member x '(a b)) (member y '(c d)) t)))))

(covers *crown*)
;; => ((0 . A) (0 . B) (A . C) (A . D) (B . C) (B . D) (C . 1) (D . 1))
(leq *crown* 'a 'c)                ; => T
(leq *crown* 'a 'b)                ; => NIL
(principal-filter *crown* 'a)      ; => (A C D 1)
(list (height *crown*) (width *crown*))  ; => (3 2)
(bounded-p *crown*)                ; => T
(structure-axioms *crown*)         ; => (:PREORDER :ANTISYMMETRIC)
```

`a` and `b` have two minimal upper bounds and no least one, so
[`lattice-from-order`](lattice.md) refuses the same order, and
[`make-multilattice`](multilattice.md) takes both for the join:

```lisp
(handler-case (lattice-from-order (elements *crown*) (lambda (x y) (leq *crown* x y)))
  (hyperlattice-error (c) (princ-to-string c)))
;; => "A and B have no least upper bound."
(join-set (make-multilattice (elements *crown*) (lambda (x y) (leq *crown* x y))) 'a 'b)
;; => (C D)
```

A preorder that isn't antisymmetric is refused:

```lisp
(make-poset '(1 2 -2) (lambda (a b) (zerop (mod b a))))
;; signals AXIOM-VIOLATION: Axiom :ANTISYMMETRIC (x <= y and y <= x give x = y) fails for 2, -2.
```

## Methods

### `direct-product` *first second* `&key` *check*

The method on two posets: the pairs (*a* . *b*), compared in both places.

```lisp
(type-of (direct-product *crown* (chain-lattice 2)))  ; => POSET
(width (direct-product *crown* (chain-lattice 2)))    ; => 4
```

## Source

- G. Grätzer, *General Lattice Theory*, 2nd ed. (2003), as listed in the
  README's references.
