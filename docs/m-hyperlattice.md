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

The class `m-hyperlattice` is a subclass of
[`finite-hyperstructure`](finite-hyperstructure.md), beside the
superlattices rather than below them. The package exports the class and
its constructor. It uses `common-lisp`,
`hyperlattices/generic-interface` and `hyperlattices/conditions`.

## The class

### `m-hyperlattice`

A finite Morgado hyperlattice. It keeps the preorder it was built from,
and its required axioms are `:preorder`, `:join-nonempty` and
`:meet-nonempty`.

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

### `leq` *structure a b*

The method on `m-hyperlattice` reads the preorder the structure was
built from. For an m-hyperlattice it gives the same answer as the
method on [`finite-hyperstructure`](finite-hyperstructure.md), which
asks whether *a* ∈ *a* ∧ *b*, but without the meet.

```lisp
(leq *m* 'c 'b)                    ; => T
(leq *m* 'b 'c)                    ; => T
(leq *m* 'd 'b)                    ; => NIL
```

`direct-product` has no method for m-hyperlattices, so it signals
[`hyperlattice-error`](conditions.md) for one.

## Sources

- J. Morgado, *Introdução à Teoria dos Reticulados*, as listed in the
  README's references. This page did not check the book.
