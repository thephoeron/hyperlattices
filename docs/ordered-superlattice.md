# Ordered superlattices

Package: `hyperlattices/ordered-superlattice`, also exported from `hyperlattices`.

An **ordered superlattice** is a [superlattice](superlattice.md) whose two
operations give one partial order: *x* ≤ *y*, *y* ∈ *x* ∨ *y* and *x* ∈ *x* ∧ *y* say
the same. This is the superlattice of the literature. Jakubík (1994), Definition
1.1, has six axioms, which are those of this library's `superlattice` together with
`:order`.

The class `superlattice` is wider, because the library also needs structures
without that order: a [hyperlattice](hyperlattice.md) that isn't strong, and an
[m-hyperlattice](m-hyperlattice.md), which has a preorder.
[`make-superlattice`](superlattice.md) asks for the order unless told otherwise, and
then makes an `ordered-superlattice`.

## The class

### `ordered-superlattice`

A superlattice that is a [generalized lattice](generalized-lattice.md). Its axioms
are those of both. The package exports the class alone.

```lisp
(defparameter *s*
  (make-superlattice '(0 1 2)
                     (lambda (a b) (if (= a b) (list a) (list (max a b) 2)))
                     (lambda (a b) (if (= a b) (list a) (list (min a b) 0)))))

(type-of *s*)                      ; => ORDERED-SUPERLATTICE
(typep *s* 'poset)                 ; => T
```

With both operations giving {0, 1} everywhere, each of 0 and 1 is below the other.
That is a superlattice without the order:

```lisp
(make-superlattice '(0 1) (constantly '(0 1)) (constantly '(0 1)))
;; signals AXIOM-VIOLATION: Axiom :ORDER (y is in x join y, and x in x meet y, exactly when x <= y, a partial order) fails for 0, 1.
(type-of (make-superlattice '(0 1) (constantly '(0 1)) (constantly '(0 1)) :ordered nil))
;; => SUPERLATTICE
```

## Methods

### `direct-product` *first second* `&key` *check*

The method on two ordered superlattices, as for [superlattices](superlattice.md).
The product has an order that both operations give.

## Source

- J. Jakubík, "On strong superlattices", *Math. Slovaca* 44 (1994) 131–138,
  Definition 1.1, read in summary from [the scan](http://dml.cz/dmlcz/136605).
