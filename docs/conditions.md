# Conditions

Package: `hyperlattices/conditions`, also exported from `hyperlattices`.

Every error the library signals is a `hyperlattice-error`, apart from the
`type-error` of a generic function called with an argument of no type it
applies to (see [the generic interface](generic-interface.md)). The
package uses only `common-lisp`.

```
error
└── hyperlattice-error
    ├── axiom-violation
    ├── not-an-element
    ├── not-single-valued
    │   └── infinite-join
    └── not-enumerable
```

`not-enumerable` is a `type-error` too.

The examples use N₅ and Example 3 of Soltani Lashkenari and Davvaz:

```lisp
(defparameter *n5* (pentagon-lattice))

(defparameter *h* (lashkenari-davvaz-hyperlattice))
```

### `hyperlattice-error`

The superclass of every error the library signals. Errors with no
condition class of their own, such as an unknown axiom name or a lattice
property that does not exist for an element, are of an internal subclass
of `hyperlattice-error` and `simple-error`, with a message that says what
went wrong.

```lisp
(handler-case (valid-p *n5* :axioms '(:no-such-axiom))
  (hyperlattice-error (c) (princ-to-string c)))
;; => "Unknown axiom :NO-SUCH-AXIOM."
```

### `axiom-violation`

Signalled when a structure fails one of its axioms, by a constructor or by
[`check-axioms`](finite-hyperstructure.md#axioms). Its readers are
`axiom-violation-axiom`, the axiom's name; `axiom-violation-witnesses`,
the elements for which it fails; and `axiom-violation-structure`, the
structure. The report gives all three but the structure.

```lisp
(make-lattice '(0 1 2) #'max #'max)
;; signals AXIOM-VIOLATION: Axiom :ABSORPTION (x is in x meet (x join y) and in x join (x meet y)) fails for 0, 1.
(handler-case (check-axioms *h* :axioms '(:strong))
  (axiom-violation (c)
    (list (axiom-violation-axiom c) (axiom-violation-witnesses c))))
;; => (:STRONG (:B :C))
```

### `not-an-element`

Signalled when an object that is not an element of a structure, by its
carrier test, is passed where an element is needed. Its reader
`not-an-element-object` returns the object.

```lisp
(handler-case (join *n5* :a :d)
  (not-an-element (c) (not-an-element-object c)))
;; => :D
```

### `not-single-valued`

Signalled by [`join`](finite-hyperstructure.md) or `meet` when the result
is not exactly one element. `join-set` and `meet-set` return the whole
result.

```lisp
(join *h* :b :c)
;; signals NOT-SINGLE-VALUED: The join of :B and :C is (:A :B :C), not a single element; use JOIN-SET for the full result.
```

### `infinite-join`

Signalled by `join` and `join-set` on a
[projection hyperlattice](projection-hyperlattice.md) when the join has
infinitely many elements. [`in-join-p`](finite-hyperstructure.md) tests one of
them.

```lisp
(let ((h (make-projection-hyperlattice 2)))
  (handler-case (join-set h (top h) (top h))
    (infinite-join () :infinite)))
;; => :INFINITE
```

### `not-enumerable`

Signalled by a function that goes through a whole carrier, such as `elements`,
`check-axioms` or `distributive-p`, on a structure whose elements can't be listed.
It is also a `type-error`: its datum is the structure, and its expected type is
[`finite-hyperstructure`](finite-hyperstructure.md).

```lisp
(elements (make-projection-hyperlattice 2))
;; signals NOT-ENUMERABLE: The elements of #<PROJECTION-HYPERLATTICE on 2> cannot be listed, so an operation that goes through them all has no result. The operations on given elements do.
```
