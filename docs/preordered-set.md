# Preordered sets

Package: `hyperlattices/preordered-set`, also exported from `hyperlattices`.

A **preorder** on a set is a relation ≤ that is reflexive, *x* ≤ *x*, and
transitive: *x* ≤ *y* and *y* ≤ *z* give *x* ≤ *z*. Two different elements can each
be below the other. When none are, it is a partial order and the set is a
[poset](poset.md).

A `preordered-set` has no join or meet of its own. The functions on elements, on
[the order](finite-hyperstructure.md#the-order) and on
[axioms](finite-hyperstructure.md#axioms) apply to it, and `join`, `meet` and the
others that need an operation signal `type-error`.

It is the class above `poset` and above [`m-hyperlattice`](m-hyperlattice.md),
whose operations are the least upper and greatest lower bounds in a preorder.

## The class

### `preordered-set`

A carrier with a preorder. Its axiom is `:preorder`.

### `make-preordered-set` *elements leq* `&key` *test check*

Make a preordered set on the list or vector *elements*. *leq* is a function of
two elements that is true when the first is below or equal to the second. *test*
is the carrier's equality, as for [`make-superlattice`](superlattice.md). With
*check* (the default) the constructor checks that *leq* is a preorder, and signals
[`axiom-violation`](conditions.md) with witnesses otherwise.

Divisibility on some integers. 2 and −2 divide each other:

```lisp
(defparameter *d*
  (make-preordered-set '(1 2 -2 3 4 6) (lambda (a b) (zerop (mod b a)))))

(leq *d* 2 -2)                     ; => T
(leq *d* -2 2)                     ; => T
(lt *d* 2 -2)                      ; => NIL
(leq *d* 2 3)                      ; => NIL
(longest-chain *d*)                ; => (1 2 4)
(bottom *d*)                       ; => 1, T
(structure-axioms *d*)             ; => (:PREORDER)
(handler-case (join *d* 1 2)
  (type-error () :no-join))
;; => :NO-JOIN
```

*x* < *y* means *x* ≤ *y* and not *y* ≤ *x*, so `covers` gives an edge for each of
2 and −2, and none between them:

```lisp
(covers *d*)
;; => ((1 . 2) (1 . -2) (1 . 3) (2 . 4) (2 . 6) (-2 . 4) (-2 . 6) (3 . 6))
```

A relation that isn't transitive is refused:

```lisp
(make-preordered-set '(0 1 2) (lambda (a b) (<= (abs (- a b)) 1)))
;; signals AXIOM-VIOLATION: Axiom :PREORDER (the underlying relation is reflexive and transitive) fails for 0, 1.
```

The witnesses are *x* and *y* with *x* ≤ *y*, where something above *y* isn't above
*x*: here 2.

## Methods

### `direct-product` *first second* `&key` *check*

The method on two preordered sets: the pairs (*a* . *b*), compared in both
places. It runs for two factors that share no type with a join, such as a poset
and a lattice.
