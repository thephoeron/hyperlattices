# The generic interface

Package: `hyperlattices/generic-interface`, also exported from
`hyperlattices`.

Every operation on the structures of the library is a generic function
in this package, one for each name, with its lambda list as general as
the operation allows. The type packages specialize them on their
classes, and a call runs the method of the most specific class its
arguments share. The package uses only `common-lisp`, so it can be read
on its own as the interface the types implement; a new type of structure
can implement it with `defmethod`.

Each generic function has three kinds of method:

- **The methods of the types.** Every operation that makes sense for
  every type has its method on
  [`finite-hyperstructure`](finite-hyperstructure.md), the class every
  type specializes. The properties that are defined only for lattices
  have their methods on [`lattice`](lattice.md), the probabilities
  theirs on [`hyperlattice`](hyperlattice.md), [`lattice`](lattice.md)
  and [`probabilistic-hyperlattice`](probabilistic-hyperlattice.md), and
  the quantum measures theirs on [`hyperlattice`](hyperlattice.md),
  [`quantum-measure-hyperlattice`](quantum-measure.md) and
  [`decoherence-hyperlattice`](quantum-measure.md). Orthocomplements and
  states have theirs on [`ortholattice`](ortholattice.md),
  [`orthomodular-lattice`](ortholattice.md),
  [`quantum-lattice`](quantum-lattice.md) and
  [`decoherence-quantum-lattice`](quantum-lattice.md). A
  subclass adds a method where it has something more specific to do:
  [`m-hyperlattice`](m-hyperlattice.md) reads its preorder for `leq`,
  and [`superlattice`](superlattice.md), [`hyperlattice`](hyperlattice.md)
  and [`lattice`](lattice.md) each make the `direct-product` of their
  own class.
- **A method on `t`** for the structure arguments, which signals
  `type-error` when one of them is of no type the function applies to,
  naming the argument and the type it should have. For the four functions
  that apply to two unrelated classes, such as `probability`, that type is
  `(or probabilistic-hyperlattice quantum-lattice)`. A lattice property
  called on a hyperlattice that is not a lattice signals `type-error`,
  as does any operation called on something that is not a structure.
- **Method combination where it helps.** The axioms each class requires
  are gathered by a generic function with the `append` method
  combination, so a subclass adds its own axioms to its superclasses'
  without restating them, and every constructor checks them in
  `initialize-instance :after`.

`direct-product` is the exception to the second kind: its method on two
`finite-hyperstructure`s signals [`hyperlattice-error`](conditions.md),
as it did in 1.0, when the two factors share no class that has a product.

```lisp
(handler-case (cardinality 42)
  (type-error (c) (list (type-error-datum c) (type-error-expected-type c))))
;; => (42 FINITE-HYPERSTRUCTURE)
(handler-case (modular-p (lashkenari-davvaz-hyperlattice))
  (type-error (c) (type-error-expected-type c)))
;; => LATTICE
(class-name (class-of (direct-product (chain-lattice 2) (chain-lattice 2))))
;; => LATTICE
(class-name (class-of (direct-product (chain-lattice 2) (lashkenari-davvaz-hyperlattice))))
;; => HYPERLATTICE
```

The tables below list every generic function with its lambda list and
the classes it has methods for. Each class links to the page that
documents its methods.

## Every structure

Documented on [finite hyperstructures](finite-hyperstructure.md).

| Generic function | Methods on |
| --- | --- |
| `elements` *structure* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `cardinality` *structure* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `element-p` *structure* *object* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `join-set` *structure* *a* *b* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `meet-set` *structure* *a* *b* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `join` *structure* *a* *b* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `meet` *structure* *a* *b* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `join-sets` *structure* *as* *bs* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `meet-sets` *structure* *as* *bs* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `structure-axioms` *structure* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `axiom-violations` *structure* `&key` *axioms* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `valid-p` *structure* `&key` *axioms* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `check-axioms` *structure* `&key` *axioms* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `strong-p` *structure* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `konstantinidou-mittas-p` *structure* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `leq` *structure* *a* *b* | [`finite-hyperstructure`](finite-hyperstructure.md), [`m-hyperlattice`](m-hyperlattice.md) |
| `lt` *structure* *a* *b* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `join-leq` *structure* *a* *b* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `covers` *structure* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `bottom` *structure* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `top` *structure* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `bounded-p` *structure* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `principal-ideal` *structure* *a* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `principal-filter` *structure* *a* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `longest-chain` *structure* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `height` *structure* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `maximum-antichain` *structure* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `width` *structure* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `complements` *structure* *x* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `complemented-p` *structure* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `distributive-p` *structure* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `s-distributive-p` *structure* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `subhyperlattice-p` *structure* *subset* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `ideal-p` *structure* *subset* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `filter-p` *structure* *subset* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `prime-ideal-p` *structure* *subset* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `congruence-p` *structure* *classes* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `print-tables` *structure* `&optional` *stream* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `homomorphism-p` *source* *target* *function* `&key` *mode* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `isomorphism` *source* *target* | [`finite-hyperstructure`](finite-hyperstructure.md) |
| `isomorphic-p` *source* *target* | [`finite-hyperstructure`](finite-hyperstructure.md) |

## Lattices

Documented on [lattices](lattice.md).

| Generic function | Methods on |
| --- | --- |
| `upset-hyperlattice` *lattice* `&key` *check* | [`lattice`](lattice.md), [`orthomodular-lattice`](orthomodular-hyperlattice.md) |
| `modular-p` *lattice* | [`lattice`](lattice.md) |
| `boolean-p` *lattice* | [`lattice`](lattice.md) |
| `uniquely-complemented-p` *lattice* | [`lattice`](lattice.md) |
| `pseudocomplement` *lattice* *x* | [`lattice`](lattice.md) |
| `pseudocomplemented-p` *lattice* | [`lattice`](lattice.md) |
| `heyting-implication` *lattice* *x* *y* | [`lattice`](lattice.md) |
| `heyting-p` *lattice* | [`lattice`](lattice.md) |
| `regular-p` *lattice* *x* | [`lattice`](lattice.md) |
| `regular-elements` *lattice* | [`lattice`](lattice.md) |
| `refutation-join` *lattice* *x* *y* | [`lattice`](lattice.md) |
| `refutation-lattice` *lattice* `&key` *check* | [`lattice`](lattice.md) |
| `stone-p` *lattice* | [`lattice`](lattice.md) |

## Probabilistic lattices

Documented on [probabilistic lattices](probabilistic-lattice.md).

| Generic function | Methods on |
| --- | --- |
| `make-probabilistic-lattice` *lattice* *probability* `&key` *check* | [`lattice`](probabilistic-lattice.md) |
| `probability-valuation-p` *lattice* *probability* | [`lattice`](probabilistic-lattice.md) |
| `height-probability` *lattice* | [`lattice`](probabilistic-lattice.md) |
| `l-probabilistic-p` *lattice* | [`lattice`](probabilistic-lattice.md) |

## Probabilistic hyperlattices

Documented on [probabilistic hyperlattices](probabilistic-hyperlattice.md).
A probabilistic lattice is a probabilistic hyperlattice, so these apply to
both.

| Generic function | Methods on |
| --- | --- |
| `make-probabilistic-hyperlattice` *hyperlattice* *probability* `&key` *reading* *check* | [`hyperlattice`](probabilistic-hyperlattice.md), [`lattice`](probabilistic-hyperlattice.md) |
| `hyper-valuation-p` *hyperlattice* *probability* `&key` *reading* | [`hyperlattice`](probabilistic-hyperlattice.md) |
| `probability` *structure* *x* | [`probabilistic-hyperlattice`](probabilistic-hyperlattice.md), [`quantum-lattice`](quantum-lattice.md), [`quantum-hyperlattice`](quantum-hyperlattice.md) |
| `probabilities` *structure* | [`probabilistic-hyperlattice`](probabilistic-hyperlattice.md), [`quantum-lattice`](quantum-lattice.md), [`quantum-hyperlattice`](quantum-hyperlattice.md) |
| `probability-reading` *structure* | [`probabilistic-hyperlattice`](probabilistic-hyperlattice.md) |

## Quantum measures

Documented on [quantum measures](quantum-measure.md). A decoherence
structure is a quantum measure structure, so the first six apply to both.

| Generic function | Methods on |
| --- | --- |
| `make-quantum-measure-hyperlattice` *hyperlattice* *measure* `&key` *reading* *check* | [`hyperlattice`](quantum-measure.md) |
| `quantum-measure-p` *hyperlattice* *measure* `&key` *reading* | [`hyperlattice`](quantum-measure.md) |
| `quantum-measure` *structure* *x* | [`quantum-measure-hyperlattice`](quantum-measure.md) |
| `quantum-measures` *structure* | [`quantum-measure-hyperlattice`](quantum-measure.md) |
| `measure-reading` *structure* | [`quantum-measure-hyperlattice`](quantum-measure.md) |
| `interference` *structure* `&rest` *elements* | [`quantum-measure-hyperlattice`](quantum-measure.md) |
| `make-decoherence-hyperlattice` *hyperlattice* *functional* `&key` *check* | [`hyperlattice`](quantum-measure.md) |
| `decoherence-functional-p` *hyperlattice* *functional* | [`hyperlattice`](quantum-measure.md) |
| `decoherence` *structure* *x* *y* | [`decoherence-hyperlattice`](quantum-measure.md), [`decoherence-quantum-lattice`](quantum-lattice.md), [`decoherence-quantum-hyperlattice`](quantum-hyperlattice.md) |
| `strongly-positive-p` *structure* | [`decoherence-hyperlattice`](quantum-measure.md), [`decoherence-quantum-lattice`](quantum-lattice.md), [`decoherence-quantum-hyperlattice`](quantum-hyperlattice.md) |

## Ortholattices

Documented on [ortholattices and orthomodular lattices](ortholattice.md).

| Generic function | Methods on |
| --- | --- |
| `make-ortholattice` *lattice* *orthocomplement* `&key` *check* | [`lattice`](ortholattice.md) |
| `make-orthomodular-lattice` *lattice* *orthocomplement* `&key` *check* | [`lattice`](ortholattice.md) |
| `orthocomplementations` *lattice* | [`lattice`](ortholattice.md) |
| `orthocomplement` *structure* *x* | [`ortholattice`](ortholattice.md), [`orthomodular-hyperlattice`](orthomodular-hyperlattice.md) |
| `orthogonal-p` *structure* *x* *y* | [`ortholattice`](ortholattice.md), [`orthomodular-hyperlattice`](orthomodular-hyperlattice.md) |
| `commutes-p` *structure* *x* *y* | [`ortholattice`](ortholattice.md), [`orthomodular-hyperlattice`](orthomodular-hyperlattice.md) |
| `orthomodular-p` *structure* | [`ortholattice`](ortholattice.md) |
| `blocks` *structure* | [`orthomodular-lattice`](ortholattice.md) |

## Orthomodular hyperlattices

Documented on [orthomodular hyperlattices](orthomodular-hyperlattice.md).

| Generic function | Methods on |
| --- | --- |
| `make-orthomodular-hyperlattice` *hyperlattice* *orthocomplement* `&key` *check* | [`hyperlattice`](orthomodular-hyperlattice.md), [`lattice`](orthomodular-hyperlattice.md) |
| `superposition-hyperlattice` *lattice* `&key` *check* | [`lattice`](orthomodular-hyperlattice.md), [`orthomodular-lattice`](orthomodular-hyperlattice.md) |
| `meet-lattice` *structure* | [`orthomodular-hyperlattice`](orthomodular-hyperlattice.md), [`orthomodular-lattice`](orthomodular-hyperlattice.md), [`quantum-hyperlattice`](quantum-hyperlattice.md), [`decoherence-quantum-hyperlattice`](quantum-hyperlattice.md) |

## Quantum lattices

Documented on [quantum lattices](quantum-lattice.md). `probability` and
`probabilities` apply to them too, and `decoherence` and
`strongly-positive-p` to those with a decoherence functional.

| Generic function | Methods on |
| --- | --- |
| `make-quantum-lattice` *lattice* *state* `&key` *check* | [`orthomodular-lattice`](quantum-lattice.md) |
| `state-p` *lattice* *state* | [`orthomodular-lattice`](quantum-lattice.md), [`orthomodular-hyperlattice`](quantum-hyperlattice.md) |
| `find-state` *lattice* | [`orthomodular-lattice`](quantum-lattice.md) |
| `estimate-state` *lattice* *contexts* | [`orthomodular-lattice`](quantum-lattice.md) |
| `mix-states` *first* *second* *weight* | [`quantum-lattice`](quantum-lattice.md), [`decoherence-quantum-lattice`](quantum-lattice.md), [`quantum-hyperlattice`](quantum-hyperlattice.md) |
| `make-decoherence-quantum-lattice` *lattice* *functional* `&key` *check* | [`orthomodular-lattice`](quantum-lattice.md) |
| `born-lattice` *lattice* *projectors* *density* `&key` *check* | [`orthomodular-lattice`](quantum-lattice.md) |
| `conditional-quasiprobability` *structure* *x* *given* | [`decoherence-quantum-lattice`](quantum-lattice.md), [`decoherence-quantum-hyperlattice`](quantum-hyperlattice.md) |
| `representing-density-matrix` *lattice* *projectors* | [`quantum-lattice`](quantum-lattice.md), [`decoherence-quantum-lattice`](quantum-lattice.md) |

## Quantum hyperlattices

Documented on [quantum hyperlattices](quantum-hyperlattice.md), with the
functions of quantum lattices that apply to them.

| Generic function | Methods on |
| --- | --- |
| `make-quantum-hyperlattice` *hyperlattice* *state* `&key` *check* | [`orthomodular-hyperlattice`](quantum-hyperlattice.md), [`orthomodular-lattice`](quantum-hyperlattice.md) |
| `make-decoherence-quantum-hyperlattice` *hyperlattice* *functional* `&key` *check* | [`orthomodular-hyperlattice`](quantum-hyperlattice.md), [`orthomodular-lattice`](quantum-hyperlattice.md) |

## Direct products

Documented on [superlattices](superlattice.md), with the methods of
[hyperlattices](hyperlattice.md), [lattices](lattice.md),
[ortholattices](ortholattice.md),
[orthomodular hyperlattices](orthomodular-hyperlattice.md) and
[quantum hyperlattices](quantum-hyperlattice.md) on their pages. The methods
on the quantum classes take the further keyword `:weight`.

| Generic function | Methods on |
| --- | --- |
| `direct-product` *first* *second* `&key` *check* | [`superlattice`](superlattice.md), [`hyperlattice`](hyperlattice.md), [`lattice`](lattice.md), [`ortholattice`](ortholattice.md), [`orthomodular-lattice`](ortholattice.md), [`orthomodular-hyperlattice`](orthomodular-hyperlattice.md), [`quantum-lattice`](quantum-hyperlattice.md), [`decoherence-quantum-lattice`](quantum-hyperlattice.md), [`quantum-hyperlattice`](quantum-hyperlattice.md) |

## Using the interface

A method of your own on one of these generic functions runs for the
structures of its class. For example, a lattice whose elements carry a
name can print its elements' names, while every other lattice keeps the
library's method:

```lisp
(defclass named-lattice (lattice)
  ((names :initarg :names :reader names)))

(defmethod elements ((structure named-lattice))
  (mapcar (lambda (x) (cdr (assoc x (names structure)))) (call-next-method)))

(defparameter *named*
  (change-class (chain-lattice 2) 'named-lattice :names '((0 . "false") (1 . "true"))))

(elements *named*)                 ; => ("false" "true")
(elements (chain-lattice 2))       ; => (0 1)
(height *named*)                   ; => 1
```
