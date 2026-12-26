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

- **The methods of the types.** An operation that needs a join or a meet has its
  method on [`hyperstructure`](hyperstructure.md), the class of every type that has
  them, and one that needs only the elements or their order has it on
  [`preordered-set`](preordered-set.md) as well. They are documented on
  [finite hyperstructures](finite-hyperstructure.md). The properties that are defined
  only for lattices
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
  [`projection-lattice`](projection-hyperlattice.md) knows without a search that it is
  modular, and [`superlattice`](superlattice.md), [`hyperlattice`](hyperlattice.md)
  and [`lattice`](lattice.md) each make the `direct-product` of their
  own class.
- **A method on `t`** for the structure arguments, which signals
  `type-error` when one of them is of no type the function applies to,
  naming the argument and the type it should have. For a function that applies to
  unrelated classes, such as `probability`, that type is
  `(or probabilistic-hyperlattice quantum-hyperlattice)`. A lattice property
  called on a hyperlattice that is not a lattice signals `type-error`,
  as does any operation called on something that is not a structure.
- **Method combination where it helps.** The axioms each class requires
  are gathered by a generic function with the `append` method
  combination, so a subclass adds its own axioms to its superclasses'
  without restating them, and every constructor checks them in
  `initialize-instance :after`.

A function that goes through a whole carrier signals
[`not-enumerable`](conditions.md) for a structure whose elements can't be listed. That
is a `type-error` too, whose datum is the structure.

`direct-product` is the exception to the second kind: it signals
[`hyperlattice-error`](conditions.md) for two factors that share no class with a
product.

```lisp
(handler-case (cardinality 42)
  (type-error (c) (list (type-error-datum c) (type-error-expected-type c))))
;; => (42 (OR FINITE-HYPERSTRUCTURE PREORDERED-SET PROJECTION-INDEX))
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
| `elements` *structure* | [`preordered-set`](preordered-set.md), [`hyperstructure`](hyperstructure.md), [`projection-index`](projection-hyperlattice.md) |
| `cardinality` *structure* | [`preordered-set`](preordered-set.md), [`hyperstructure`](hyperstructure.md), [`projection-index`](projection-hyperlattice.md) |
| `element-p` *structure* *object* | [`preordered-set`](preordered-set.md), [`hyperstructure`](hyperstructure.md), [`projection-index`](projection-hyperlattice.md) |
| `join-set` *structure* *a* *b* | [`hyperstructure`](hyperstructure.md), [`projection-hyperlattice`](projection-hyperlattice.md), [`projection-lattice`](projection-hyperlattice.md) |
| `meet-set` *structure* *a* *b* | [`hyperstructure`](hyperstructure.md) |
| `join` *structure* *a* *b* | [`hyperstructure`](hyperstructure.md), [`projection-hyperlattice`](projection-hyperlattice.md), [`projection-lattice`](projection-hyperlattice.md) |
| `meet` *structure* *a* *b* | [`hyperstructure`](hyperstructure.md) |
| `join-sets` *structure* *as* *bs* | [`hyperstructure`](hyperstructure.md) |
| `meet-sets` *structure* *as* *bs* | [`hyperstructure`](hyperstructure.md) |
| `in-join-p` *structure* *z* *x* *y* | [`hyperstructure`](hyperstructure.md), [`projection-hyperlattice`](projection-hyperlattice.md), [`projection-lattice`](projection-hyperlattice.md) |
| `equal-elements-p` *structure* *x* *y* | [`preordered-set`](preordered-set.md), [`hyperstructure`](hyperstructure.md), [`projection-index`](projection-hyperlattice.md) |
| `structure-axioms` *structure* | [`preordered-set`](preordered-set.md), [`hyperstructure`](hyperstructure.md) |
| `axiom-violations` *structure* `&key` *axioms* | [`preordered-set`](preordered-set.md), [`hyperstructure`](hyperstructure.md) |
| `valid-p` *structure* `&key` *axioms* | [`preordered-set`](preordered-set.md), [`hyperstructure`](hyperstructure.md) |
| `check-axioms` *structure* `&key` *axioms* | [`preordered-set`](preordered-set.md), [`hyperstructure`](hyperstructure.md) |
| `strong-p` *structure* | [`hyperstructure`](hyperstructure.md), [`projection-structure`](projection-hyperlattice.md) |
| `konstantinidou-mittas-p` *structure* | [`hyperstructure`](hyperstructure.md), [`projection-structure`](projection-hyperlattice.md) |
| `leq` *structure* *a* *b* | [`preordered-set`](preordered-set.md), [`hyperstructure`](hyperstructure.md), [`projection-index`](projection-hyperlattice.md) |
| `lt` *structure* *a* *b* | [`preordered-set`](preordered-set.md), [`hyperstructure`](hyperstructure.md), [`projection-index`](projection-hyperlattice.md), [`projection-structure`](projection-hyperlattice.md) |
| `join-leq` *structure* *a* *b* | [`hyperstructure`](hyperstructure.md) |
| `covers` *structure* | [`preordered-set`](preordered-set.md), [`hyperstructure`](hyperstructure.md), [`projection-index`](projection-hyperlattice.md) |
| `bottom` *structure* | [`preordered-set`](preordered-set.md), [`hyperstructure`](hyperstructure.md), [`projection-structure`](projection-hyperlattice.md) |
| `top` *structure* | [`preordered-set`](preordered-set.md), [`hyperstructure`](hyperstructure.md), [`projection-structure`](projection-hyperlattice.md) |
| `bounded-p` *structure* | [`preordered-set`](preordered-set.md), [`hyperstructure`](hyperstructure.md), [`projection-structure`](projection-hyperlattice.md) |
| `principal-ideal` *structure* *a* | [`preordered-set`](preordered-set.md), [`hyperstructure`](hyperstructure.md) |
| `principal-filter` *structure* *a* | [`preordered-set`](preordered-set.md), [`hyperstructure`](hyperstructure.md) |
| `longest-chain` *structure* | [`preordered-set`](preordered-set.md), [`hyperstructure`](hyperstructure.md) |
| `height` *structure* | [`preordered-set`](preordered-set.md), [`hyperstructure`](hyperstructure.md), [`projection-structure`](projection-hyperlattice.md) |
| `maximum-antichain` *structure* | [`preordered-set`](preordered-set.md), [`hyperstructure`](hyperstructure.md) |
| `width` *structure* | [`preordered-set`](preordered-set.md), [`hyperstructure`](hyperstructure.md) |
| `complements` *structure* *x* | [`hyperstructure`](hyperstructure.md) |
| `complemented-p` *structure* | [`hyperstructure`](hyperstructure.md) |
| `distributive-p` *structure* | [`hyperstructure`](hyperstructure.md), [`projection-lattice`](projection-hyperlattice.md) |
| `s-distributive-p` *structure* | [`hyperstructure`](hyperstructure.md) |
| `subhyperlattice-p` *structure* *subset* | [`hyperstructure`](hyperstructure.md) |
| `ideal-p` *structure* *subset* | [`hyperstructure`](hyperstructure.md) |
| `filter-p` *structure* *subset* | [`hyperstructure`](hyperstructure.md) |
| `prime-ideal-p` *structure* *subset* | [`hyperstructure`](hyperstructure.md) |
| `congruence-p` *structure* *classes* | [`hyperstructure`](hyperstructure.md) |
| `print-tables` *structure* `&optional` *stream* | [`hyperstructure`](hyperstructure.md) |
| `homomorphism-p` *source* *target* *function* `&key` *mode* | [`hyperstructure`](hyperstructure.md) |
| `isomorphism` *source* *target* | [`hyperstructure`](hyperstructure.md) |
| `isomorphic-p` *source* *target* | [`hyperstructure`](hyperstructure.md) |

## Lattices

Documented on [lattices](lattice.md).

| Generic function | Methods on |
| --- | --- |
| `upset-hyperlattice` *lattice* `&key` *check* | [`lattice`](lattice.md), [`orthomodular-lattice`](orthomodular-hyperlattice.md) |
| `modular-p` *lattice* | [`lattice`](lattice.md), [`projection-lattice`](projection-hyperlattice.md) |
| `boolean-p` *lattice* | [`lattice`](lattice.md), [`projection-lattice`](projection-hyperlattice.md) |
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
| `probability` *structure* *x* | [`probabilistic-hyperlattice`](probabilistic-hyperlattice.md), [`projection-quantum-lattice`](projection-hyperlattice.md), [`quantum-hyperlattice`](quantum-hyperlattice.md), [`quantum-lattice`](quantum-lattice.md), [`projection-quantum-hyperlattice`](projection-hyperlattice.md), [`root-two-quantum-lattice`](projection-hyperlattice.md), [`root-two-quantum-hyperlattice`](projection-hyperlattice.md) |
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
| `decoherence` *structure* *x* *y* | [`decoherence-hyperlattice`](quantum-measure.md), [`projection-quantum-lattice`](projection-hyperlattice.md), [`decoherence-quantum-hyperlattice`](quantum-hyperlattice.md), [`decoherence-quantum-lattice`](quantum-lattice.md), [`projection-quantum-hyperlattice`](projection-hyperlattice.md), [`root-two-quantum-lattice`](projection-hyperlattice.md), [`root-two-quantum-hyperlattice`](projection-hyperlattice.md) |
| `strongly-positive-p` *structure* | [`decoherence-hyperlattice`](quantum-measure.md), [`projection-quantum-lattice`](projection-hyperlattice.md), [`decoherence-quantum-hyperlattice`](quantum-hyperlattice.md), [`decoherence-quantum-lattice`](quantum-lattice.md), [`projection-quantum-hyperlattice`](projection-hyperlattice.md), [`root-two-quantum-lattice`](projection-hyperlattice.md), [`root-two-quantum-hyperlattice`](projection-hyperlattice.md) |

## Ortholattices

Documented on [ortholattices and orthomodular lattices](ortholattice.md).

| Generic function | Methods on |
| --- | --- |
| `make-ortholattice` *lattice* *orthocomplement* `&key` *check* | [`lattice`](ortholattice.md) |
| `make-orthomodular-lattice` *lattice* *orthocomplement* `&key` *check* | [`lattice`](ortholattice.md) |
| `orthocomplementations` *lattice* | [`lattice`](ortholattice.md) |
| `orthocomplement` *structure* *x* | [`ortholattice`](ortholattice.md), [`orthomodular-hyperlattice`](orthomodular-hyperlattice.md), [`projection-structure`](projection-hyperlattice.md) |
| `orthogonal-p` *structure* *x* *y* | [`ortholattice`](ortholattice.md), [`orthomodular-hyperlattice`](orthomodular-hyperlattice.md), [`projection-structure`](projection-hyperlattice.md) |
| `commutes-p` *structure* *x* *y* | [`ortholattice`](ortholattice.md), [`orthomodular-hyperlattice`](orthomodular-hyperlattice.md), [`projection-structure`](projection-hyperlattice.md) |
| `orthomodular-p` *structure* | [`ortholattice`](ortholattice.md), [`projection-lattice`](projection-hyperlattice.md) |
| `blocks` *structure* | [`orthomodular-lattice`](ortholattice.md) |

## Orthomodular hyperlattices

Documented on [orthomodular hyperlattices](orthomodular-hyperlattice.md).

| Generic function | Methods on |
| --- | --- |
| `make-orthomodular-hyperlattice` *hyperlattice* *orthocomplement* `&key` *check* | [`hyperlattice`](orthomodular-hyperlattice.md), [`lattice`](orthomodular-hyperlattice.md) |
| `superposition-hyperlattice` *lattice* `&key` *check* | [`lattice`](orthomodular-hyperlattice.md), [`projection-quantum-lattice`](projection-hyperlattice.md), [`orthomodular-lattice`](orthomodular-hyperlattice.md), [`projection-lattice`](projection-hyperlattice.md), [`root-two-quantum-lattice`](projection-hyperlattice.md) |
| `meet-lattice` *structure* | [`orthomodular-hyperlattice`](orthomodular-hyperlattice.md), [`projection-quantum-hyperlattice`](projection-hyperlattice.md), [`projection-lattice`](projection-hyperlattice.md), [`projection-quantum-lattice`](projection-hyperlattice.md), [`orthomodular-lattice`](orthomodular-hyperlattice.md), [`quantum-hyperlattice`](quantum-hyperlattice.md), [`decoherence-quantum-hyperlattice`](quantum-hyperlattice.md), [`projection-hyperlattice`](projection-hyperlattice.md), [`root-two-quantum-lattice`](projection-hyperlattice.md), [`root-two-quantum-hyperlattice`](projection-hyperlattice.md) |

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
| `mix-states` *first* *second* *weight* | [`quantum-hyperlattice`](quantum-hyperlattice.md), [`quantum-lattice`](quantum-lattice.md), [`projection-quantum-lattice`](projection-hyperlattice.md), [`decoherence-quantum-lattice`](quantum-lattice.md), [`projection-quantum-hyperlattice`](projection-hyperlattice.md), [`root-two-quantum-lattice`](projection-hyperlattice.md), [`root-two-quantum-hyperlattice`](projection-hyperlattice.md) |
| `make-decoherence-quantum-lattice` *lattice* *functional* `&key` *check* | [`orthomodular-lattice`](quantum-lattice.md) |
| `born-lattice` *lattice* *projectors* *density* `&key` *check* | [`orthomodular-lattice`](quantum-lattice.md) |
| `conditional-quasiprobability` *structure* *x* *given* | [`decoherence-quantum-hyperlattice`](quantum-hyperlattice.md), [`decoherence-quantum-lattice`](quantum-lattice.md), [`projection-quantum-lattice`](projection-hyperlattice.md), [`projection-quantum-hyperlattice`](projection-hyperlattice.md), [`root-two-quantum-lattice`](projection-hyperlattice.md), [`root-two-quantum-hyperlattice`](projection-hyperlattice.md) |
| `representing-density-matrix` *lattice* *projectors* | [`quantum-lattice`](quantum-lattice.md), [`decoherence-quantum-lattice`](quantum-lattice.md) |

## Quantum hyperlattices

Documented on [quantum hyperlattices](quantum-hyperlattice.md), with the
functions of quantum lattices that apply to them.

| Generic function | Methods on |
| --- | --- |
| `make-quantum-hyperlattice` *hyperlattice* *state* `&key` *check* | [`orthomodular-hyperlattice`](quantum-hyperlattice.md), [`orthomodular-lattice`](quantum-hyperlattice.md) |
| `make-decoherence-quantum-hyperlattice` *hyperlattice* *functional* `&key` *check* | [`orthomodular-hyperlattice`](quantum-hyperlattice.md), [`orthomodular-lattice`](quantum-hyperlattice.md) |

## Encodings

Documented on [tensor trains](tensor-train.md), and the same for [flat bases](flat-basis.md). An encoding keeps the bases of
projections, and a class of your own can take part by specializing these.
`encode-basis`, `encode-product` and `read-basis` dispatch on the name of the
class.

| Generic function | Methods on |
| --- | --- |
| `encode-basis` *encoding* *factors* *vectors* | the name [`tensor-train`](tensor-train.md) |
| `encode-product` *encoding* *factors* *vectors* | the name [`tensor-train`](tensor-train.md) |
| `decode-basis` *basis* | [`tensor-train`](tensor-train.md) |
| `factor-dimensions` *object* | [`tensor-train`](tensor-train.md), [`linear-map`](linear-map.md), [`projection`](projection-hyperlattice.md), [`projection-structure`](projection-hyperlattice.md) |
| `basis-size` *basis* | [`tensor-train`](tensor-train.md) |
| `cut-sizes` *basis* | [`tensor-train`](tensor-train.md) |
| `canonical-form` *basis* | [`tensor-train`](tensor-train.md) |
| `basis-equal-p` *first* *second* | [`tensor-train`](tensor-train.md) |
| `append-bases` *first* *second* | [`tensor-train`](tensor-train.md) |
| `combine-basis` *weights* *basis* | [`tensor-train`](tensor-train.md) |
| `inner-products` *first* *second* | [`tensor-train`](tensor-train.md) |
| `tensor-basis` *first* *second* | [`tensor-train`](tensor-train.md) |
| `split-basis` *basis* *count* | [`tensor-train`](tensor-train.md) |
| `write-basis` *basis* *sink* | [`tensor-train`](tensor-train.md) |
| `read-basis` *encoding* *source* | the name [`tensor-train`](tensor-train.md) |

## Projection hyperlattices

Documented on [projection hyperlattices](projection-hyperlattice.md), with the
functions above that apply to them.

| Generic function | Methods on |
| --- | --- |
| `make-projection-hyperlattice` *factors* `&key` *encoding* | `integer`, `list` |
| `make-projection-lattice` *factors* `&key` *encoding* | `integer`, `list` |
| `projection-onto` *structure* *vectors* | [`projection-structure`](projection-hyperlattice.md) |
| `product-vector` *structure* *vectors* | [`projection-structure`](projection-hyperlattice.md) |
| `superpose` *structure* *weights* *vectors* | [`projection-structure`](projection-hyperlattice.md) |
| `projection-rank` *projection* | [`projection`](projection-hyperlattice.md) |
| `projection-basis` *projection* | [`projection`](projection-hyperlattice.md) |
| `projection-matrix` *projection* | [`projection`](projection-hyperlattice.md) |
| `associativity-witness` *structure* *x* *y* *w* *z* | [`projection-structure`](projection-hyperlattice.md) |
| `element-key` *structure* *element* | [`projection-structure`](projection-hyperlattice.md) |
| `write-element` *structure* *element* *sink* | [`projection-structure`](projection-hyperlattice.md) |
| `read-element` *structure* *source* | [`projection-structure`](projection-hyperlattice.md) |
| `make-projection-quantum-hyperlattice` *structure* *state* | [`projection-structure`](projection-hyperlattice.md) |
| `density-matrix` *structure* | [`projection-quantum-hyperlattice`](projection-hyperlattice.md), [`projection-quantum-lattice`](projection-hyperlattice.md), [`root-two-quantum-hyperlattice`](projection-hyperlattice.md), [`root-two-quantum-lattice`](projection-hyperlattice.md) |
| `state-support` *structure* | [`projection-quantum-hyperlattice`](projection-hyperlattice.md), [`projection-quantum-lattice`](projection-hyperlattice.md), [`root-two-quantum-hyperlattice`](projection-hyperlattice.md), [`root-two-quantum-lattice`](projection-hyperlattice.md) |
| `purity` *structure* | [`projection-quantum-hyperlattice`](projection-hyperlattice.md), [`projection-quantum-lattice`](projection-hyperlattice.md), [`root-two-quantum-hyperlattice`](projection-hyperlattice.md), [`root-two-quantum-lattice`](projection-hyperlattice.md) |
| `equal-states-p` *first* *second* | [`projection-quantum-hyperlattice`](projection-hyperlattice.md), [`projection-quantum-lattice`](projection-hyperlattice.md), [`root-two-quantum-hyperlattice`](projection-hyperlattice.md), [`root-two-quantum-lattice`](projection-hyperlattice.md) |
| `conditional-state` *structure* *given* | [`projection-quantum-hyperlattice`](projection-hyperlattice.md), [`projection-quantum-lattice`](projection-hyperlattice.md), [`root-two-quantum-hyperlattice`](projection-hyperlattice.md), [`root-two-quantum-lattice`](projection-hyperlattice.md) |
| `tensor-product` *first* *second* | two of [`projection-hyperlattice`](projection-hyperlattice.md), [`projection-quantum-hyperlattice`](projection-hyperlattice.md) or [`projection`](projection-hyperlattice.md) |
| `reduced-state` *structure* *positions* | [`projection-quantum-hyperlattice`](projection-hyperlattice.md), [`projection-quantum-lattice`](projection-hyperlattice.md), [`root-two-quantum-hyperlattice`](projection-hyperlattice.md), [`root-two-quantum-lattice`](projection-hyperlattice.md) |
| `draw-values` *structure* *positions* *number* *split* | [`projection-quantum-hyperlattice`](projection-hyperlattice.md), [`projection-quantum-lattice`](projection-hyperlattice.md), [`root-two-quantum-hyperlattice`](projection-hyperlattice.md), [`root-two-quantum-lattice`](projection-hyperlattice.md) |
| `schmidt-ranks` *object* | [`projection`](projection-hyperlattice.md), [`projection-quantum-hyperlattice`](projection-hyperlattice.md), [`projection-quantum-lattice`](projection-hyperlattice.md), [`root-two-quantum-hyperlattice`](projection-hyperlattice.md), [`root-two-quantum-lattice`](projection-hyperlattice.md) |
| `make-projection-index` *structure* | [`projection-structure`](projection-hyperlattice.md) |
| `store-element` *index* *x* | [`projection-index`](projection-hyperlattice.md) |
| `stored-position` *index* *x* | [`projection-index`](projection-hyperlattice.md) |
| `stored-element` *index* *position* | [`projection-index`](projection-hyperlattice.md) |
| `index-structure` *index* | [`projection-index`](projection-hyperlattice.md) |

## Linear maps

Documented on [linear maps](linear-map.md).

| Generic function | Methods on |
| --- | --- |
| `make-linear-map` *factors* *terms* | `integer`, `list` |
| `linear-map-terms` *map* | [`linear-map`](linear-map.md), [`root-two-map`](linear-map.md) |
| `unitary-factor` *map* | [`linear-map`](linear-map.md), [`root-two-map`](linear-map.md) |
| `place-linear-map` *map* *positions* *factors* | [`linear-map`](linear-map.md), [`root-two-map`](linear-map.md) |
| `transform-basis` *map* *basis* | [`linear-map`](linear-map.md) and [`tensor-train`](tensor-train.md) |
| `transform` *map* *object* | [`linear-map`](linear-map.md) or [`root-two-map`](linear-map.md), and [`projection`](projection-hyperlattice.md), [`projection-quantum-hyperlattice`](projection-hyperlattice.md), [`projection-quantum-lattice`](projection-hyperlattice.md), [`root-two-quantum-hyperlattice`](projection-hyperlattice.md) or [`root-two-quantum-lattice`](projection-hyperlattice.md) |
| `transform-in-turn` *maps* *object* | `list`, and [`projection`](projection-hyperlattice.md), [`projection-quantum-hyperlattice`](projection-hyperlattice.md), [`projection-quantum-lattice`](projection-hyperlattice.md), [`root-two-quantum-hyperlattice`](projection-hyperlattice.md) or [`root-two-quantum-lattice`](projection-hyperlattice.md) |

## Exact numbers

Documented on [exact numbers with √2](root-two.md). Each has methods on `number` and on
[`root-two-number`](root-two.md), and a function of two numbers takes any two of them.

| Generic function | Methods on |
| --- | --- |
| `exact-rational-part` *number* | `number`, [`root-two-number`](root-two.md) |
| `exact-root-part` *number* | `number`, [`root-two-number`](root-two.md) |
| `exact-sum` *x* *y* | `number`, [`root-two-number`](root-two.md) |
| `exact-difference` *x* *y* | `number`, [`root-two-number`](root-two.md) |
| `exact-product` *x* *y* | `number`, [`root-two-number`](root-two.md) |
| `exact-quotient` *x* *y* | `number`, [`root-two-number`](root-two.md) |
| `exact-conjugate` *x* | `number`, [`root-two-number`](root-two.md) |
| `exact-equal-p` *x* *y* | `number`, [`root-two-number`](root-two.md) |
| `exact-sign` *x* | `number`, [`root-two-number`](root-two.md) |
| `exact-less-p` *x* *y* | `number`, [`root-two-number`](root-two.md) |
| `exact-floor` *x* | `number`, [`root-two-number`](root-two.md) |
| `exact-float` *x* `&optional` *prototype* | `number`, [`root-two-number`](root-two.md) |

## Direct products

Documented on [superlattices](superlattice.md), with the methods of
[hyperlattices](hyperlattice.md), [lattices](lattice.md),
[ortholattices](ortholattice.md),
[orthomodular hyperlattices](orthomodular-hyperlattice.md) and
[quantum hyperlattices](quantum-hyperlattice.md) on their pages. The methods
on the quantum classes take the further keyword `:weight`.

| Generic function | Methods on |
| --- | --- |
| `direct-product` *first* *second* `&key` *check* | [`preordered-set`](preordered-set.md), [`poset`](poset.md), [`generalized-lattice`](generalized-lattice.md), [`multilattice`](multilattice.md), [`superlattice`](superlattice.md), [`ordered-superlattice`](ordered-superlattice.md), [`m-hyperlattice`](m-hyperlattice.md), [`hyperlattice`](hyperlattice.md), [`strong-hyperlattice`](strong-hyperlattice.md), [`lattice`](lattice.md), [`orthomodular-hyperlattice`](orthomodular-hyperlattice.md), [`ortholattice`](ortholattice.md), [`orthomodular-lattice`](ortholattice.md), [`quantum-hyperlattice`](quantum-hyperlattice.md), [`quantum-lattice`](quantum-hyperlattice.md), [`decoherence-quantum-lattice`](quantum-hyperlattice.md) |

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
