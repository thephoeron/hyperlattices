# Morgado hyperlattices

Package: `hyperlattices/m-hyperlattice`, also exported from
`hyperlattices`.

A **Morgado hyperlattice** (m-hyperlattice) starts from a preorder, a
relation that is reflexive and transitive but need not be antisymmetric.
In a preorder two different elements can each be below the other, so a
pair can have several least upper bounds, each equivalent to the others.
The m-hyperlattice takes *x* ∨ *y* to be the set of least upper bounds of
{*x*, *y*}, and *x* ∧ *y* the set of greatest lower bounds, and requires
both to be non-empty.

It satisfies every law of a [superlattice](superlattice.md) (P3 of
[ROADMAP.md](https://github.com/thephoeron/hyperlattices/blob/main/ROADMAP.md)): call
two elements equivalent when each is below the other. The classes of equivalent
elements form a lattice, and *x* ∨ *y* and *x* ∧ *y* are whole classes. So an
m-hyperlattice is a lattice in which each element is replaced by a non-empty set.

The class `m-hyperlattice` is a subclass of [`superlattice`](superlattice.md) and of
[`preordered-set`](preordered-set.md), and a superclass of [`lattice`](lattice.md),
the case in which no two elements are equivalent. The package exports the class and
its constructor.

## The class

### `m-hyperlattice`

A Morgado hyperlattice. Its required axioms are a superlattice's, `:preorder` and
`:bounds`, which says that joins and meets are the sets of least upper and greatest
lower bounds.

### `make-m-hyperlattice` *elements preorder* `&key` *test check*

Make the m-hyperlattice of the preorder *preorder*, a function of two
elements that is true when the first is below the second, on *elements*.
With *check* (the default) the constructor checks that *preorder* is a
preorder and that no join or meet is empty, and signals
[`axiom-violation`](conditions.md) with witnesses otherwise.

On *a*, *b*, *c*, *d*, with *a* below everything, everything below *d*,
and *b* and *c* each below the other:

```lisp
(defparameter *m*
  (make-m-hyperlattice '(a b c d)
                       (lambda (x y)
                         (or (eq x y) (eq x 'a) (eq y 'd)
                             (and (member x '(b c)) (member y '(b c)))))))

(join-set *m* 'b 'c)               ; => (B C)
(meet-set *m* 'b 'c)               ; => (B C)
(join-set *m* 'a 'b)               ; => (B C)
(valid-p *m* :axioms '(:join-associative :absorption))  ; => T
```

With *b* and *c* incomparable instead, their join is *d* alone:

```lisp
(join-set (make-m-hyperlattice '(a b c d)
                               (lambda (x y) (or (eq x y) (eq x 'a) (eq y 'd))))
          'b 'c)
;; => (D)
```

A relation that is not a preorder, or one that leaves a pair without an
upper bound, is refused:

```lisp
(handler-case (make-m-hyperlattice '(0 1 2) #'eql)
  (axiom-violation (c) (axiom-violation-axiom c)))
;; => :JOIN-NONEMPTY
```

## Methods

### `direct-product` *first second* `&key` *check*

The method on two m-hyperlattices, or on one and a [lattice](lattice.md). The least
bounds of two pairs are the pairs of least bounds, so the product is an
m-hyperlattice.

```lisp
(type-of (direct-product *m* (chain-lattice 2)))  ; => M-HYPERLATTICE
```

The order is the preorder it was built from, which [`leq`](finite-hyperstructure.md)
answers, as for every type:

```lisp
(leq *m* 'c 'b)                    ; => T
(leq *m* 'b 'c)                    ; => T
(leq *m* 'd 'b)                    ; => NIL
```

## Sources

- J. Morgado, *Introdução à Teoria dos Reticulados*, as listed in the
  README's references. This page did not check the book.
