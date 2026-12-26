# Changelog

All notable changes to HYPERLATTICES are listed here. The format follows
[Keep a Changelog](https://keepachangelog.com/en/1.1.0/), and the project uses
[Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [2.4.0] - 2026-12-24

Roadmap milestone "States with the root of 2". No exported name, package or class relation of 2.3.0
has changed, and code written for it needs no change.

### Added

- Exact numbers *p* + *q*√2, for complex rationals *p* and *q*, in the new package
  `hyperlattices/root-two`: the class `root-two-number`, `make-root-two-number`, and the generic functions
  `exact-sum`, `exact-difference`, `exact-product`, `exact-quotient`, `exact-conjugate`, `exact-equal-p`,
  `exact-sign`, `exact-less-p`, `exact-floor`, `exact-float`, `exact-rational-part` and `exact-root-part`. They take
  ordinary rationals and complex rationals too, and return one wherever the result needs no √2.
- `root-two-map`, the class of a linear map with such numbers, as the gate T needs. `make-linear-map` makes one
  when a matrix has one in it, where it signalled an error before.
- `root-two-quantum-hyperlattice` and `root-two-quantum-lattice`, the projections of a space with a
  density matrix that may have √2 in it. `make-projection-quantum-hyperlattice` makes one of such a
  state, and `transform` and `transform-in-turn` with such a map. Each generic function on states has a
  method for them that returns the true value.

### Changed

- `reduced-state` of a tensor train takes far less time and memory for a few factors of many, when
  the cuts are large: 0.08 s in place of 2 s for 2 of 16 qubits with cuts of 16, on one machine with SBCL
  2.6.11. The state is the same.

### Fixed

- `transform` and `transform-in-turn` could signal an error on a tensor train whose neighbouring factors
  have different dimensions, such as 1 and 3, when a map crosses them. That came with 2.3.0. It
  affected no factors of equal dimensions, such as qubits, and no wrong result was found.

### Documentation and tests

- [docs/root-two.md](docs/root-two.md), and the states and maps on their pages.
- The reasons, in [ROADMAP.md](ROADMAP.md#240-states-with-the-root-of-2).
- Drawn numbers, maps, states and events against whole matrices of polynomials in an eighth root of
  unity, and a test that goes through every exported generic function for both new classes.

## [2.3.0] - 2026-12-24

Roadmap milestone "Linear maps in less time". No exported name, package or class relation of
2.2.0 has changed, and its results are the same, number for number.

### Added

- `transform-in-turn`, the image of an event or a structure with a state under a list of
  linear maps, one after another. A map may be given with the positions of its factors, as
  for `place-linear-map`, and then no map is made for the whole space. Maps of one matrix
  each are joined into one, and so are controlled gates that share their control or their
  target.
- `draw-values`, what a number of measurements of chosen factors find, each in the same state,
  as the lists of values that are found and how many times each is. The caller gives the
  function that draws, so the library still has no chance in it.

- `flat-basis`, a second encoding of the projections and states of a `projection-hyperlattice`,
  with every entry of each vector, in machine words where they fit. Name it with the argument
  `:encoding` that `make-projection-hyperlattice` has had since 1.6.0. Its size never depends on the
  vectors, so it is for deep circuits on up to about 25 qubits. `tensor-train` stays the default, and
  the results are the same.

### Changed

- The products and eliminations of exact matrices, the inner products of two lists of vectors,
  and the moves inside the cores of a tensor train, are loops over arrays of a declared type, in safe code. They called a function
  for each entry before.
- `transform` does a step between two factors that a map touches once, when the next step
  has the same core and the same matrix to work with. Equal cores next to each other are kept as
  one object. For a product of invertible matrices it changes each core by itself, since no cut
  changes then.
- A product or an elimination works with integers and Gaussian integers, and makes each entry
  a fraction once, at the end.
- What that does to the time, on one machine with SBCL 2.6.11, for the nine sequences of
  maps in `tests/tools/map-times.lisp`: with each kind of map made once and placed, from the same
  to a thirtieth, and in one call of `transform-in-turn`, a half to a three-hundredth.
  [docs/linear-map.md](docs/linear-map.md) has the table. The larger the cuts are and the farther
  apart the qubits, the more there is to gain.
- `combine-basis` signals `type-error` when a weight is a floating-point number. The entries
  of a tensor train are rationals and complex rationals, as its documentation says, and
  `encode-basis` always asked for them, but `combine-basis` let others through.

### Documentation and tests

- The reasons that nothing changes, in [ROADMAP.md](ROADMAP.md).
- Drawn products and eliminations against sums and eliminations on lists, and up to 24 drawn
  maps on far qubits among 12 to 40, one by one and in turn, against tables of the entries that
  are not 0. The maps that others are joined to, against the products of whole matrices.
- The exact share of each list of drawn values against the density matrix, for drawn states, pure
  and mixed, in three encodings, and draws from 3,000 qubits.
- The drawn tests of projections, states and linear maps take one of both encodings, with twice as
  many trials. Entries near the limits of machine words, against sums and products of lists.
- Two more sequences and a column for maps in turn in `tests/tools/map-times.lisp`, and 40 more
  deliberate breaks.

## [2.2.0] - 2026-12-23

Roadmap milestone "Linear maps where they act". No exported name, package, class relation or
result of 2.1.0 has changed, and code written for it needs no change.

### Added

- `place-linear-map`, a linear map on chosen factors of a larger space, with 1 on the
  others. It keeps the `unitary-factor` of the map, so a map that is used in many places is
  checked once.

### Changed

- `transform` looks only at the factors where a linear map acts, and as far to each side as
  something changed. It went through every factor before. A product of invertible diagonal
  matrices only scales. The trace of a moved state is the `unitary-factor` when there is
  one, and needs no inner products then.
- What that does to the time, on one machine with SBCL 2.6.11, for the seven sequences of
  2 to 192 maps in `tests/tools/map-times.lisp`:
  - *With a new map for each step*, its `unitary-factor` included, six of them take a half to
    an eighth of the time of 2.1.0. The seventh, two maps on two qubits, takes 0.07 ms in
    place of 0.01 ms, since `transform` now asks each new map for its `unitary-factor`.
  - *With each kind of map made once and then placed*, the six take a fifth to a
    fiftieth of the time, and the seventh about half.

### Documentation and tests

- The proofs that nothing is missed, for maps that lose rank as well, in
  [ROADMAP.md](ROADMAP.md).
- Drawn maps of seven kinds on entangled pure and mixed states, compared with states made
  from the images of the vectors, and an encoding with plain lists that has only the
  methods the documentation asks for.
- `tests/tools/map-times.lisp`, which prints the times above and also runs with 2.1.0.

## [2.1.0] - 2026-12-22

Roadmap milestone "Linear maps". No exported name, package or class relation of 2.0.0
has changed, and code written for it needs no change.

### Added

- `linear-map`, a linear map of a tensor product of spaces to itself, in the package
  `hyperlattices/linear-map`. It is a sum of products of one matrix for each factor it
  touches, in exact arithmetic. `make-linear-map` makes one, and `linear-map-terms` reads
  it.
- `transform`, the image of a projection under a linear map, or a structure with the
  state K R K\*/tr(K R K\*) for the map K and the density matrix R, with that trace as a
  second value.
- `transform-basis`, the images of the vectors of an encoded basis, with a method for
  tensor trains. An encoding of your own needs one for `transform` to work with it.
- `unitary-factor`, the number *c* > 0 with U\*U = *c* for a linear map U, or NIL. A map
  that has one keeps the order, the meet, the span, the orthocomplement and the
  superposition join. It is found without the matrix of the whole map.
- `factor-dimensions` applies to a linear map.

### Fixed

- `bottom` and `top` of a projection type return T as their second value, as their
  documentation says. So `complements` and `complemented-p` find the bounds, and signal
  `not-enumerable`. They reported that the structure is not bounded.

### Changed

- CI: only SBCL on Linux decides whether a run passes. SBCL on macOS and on Windows
  is optional, in the new workflow `other-systems.yml`, so a run no longer waits for
  them. That workflow stops when a machine is still missing after 6 minutes. The time
  limits of all jobs are shorter: 5 to 20 minutes, where they were 45. A download of
  a Lisp that fails is tried again for about a minute.

### Documentation and tests

- A page for linear maps, an experiment, and a diagram of the projections of a qubit with
  their images under Hadamard.
- The milestone for examples of quantum states has moved to the roadmap of
  [OPEN-BLACKFIRE](https://github.com/thephoeron/open-blackfire), with the quantum gates
  that make them.

## [2.0.0] - 2026-12-22

Roadmap milestone "The class hierarchy, from type theory". One type is now under
another exactly when its axioms entail the other's, for operations that mean the same.
Of the 870 pairs of types, counting the readings of a law as types, 246 have a proof in
[ROADMAP.md](ROADMAP.md) and the other 624 a counterexample in the tests. No exported
name is gone. What changes for code that uses them:

### Moving from 1.6.0

1. **`make-hyperlattice` signals `axiom-violation` for `:strong`** on a hyperlattice that
   isn't strong. Add `:strong nil` to take any hyperlattice, as before. With
   `:check nil` it returns a `strong-hyperlattice`, and `valid-p` then asks for
   `:strong` too.
2. **`make-superlattice` signals `axiom-violation` for `:order`** when its operations
   don't give one partial order. Add `:ordered nil` to take any superlattice.
3. **A method or a subclass on `finite-hyperstructure`** must name `hyperstructure`,
   since a method can't specialize on a type. `typep`, `check-type` and `typecase` need
   no change.
4. **A test for the exact class**, such as `(eq (type-of x) 'hyperlattice)`, may now find
   `strong-hyperlattice` or `ordered-superlattice`. `(typep x 'hyperlattice)` holds as
   before.
5. **A method on `projection-hyperlattice` that should also run for a
   `projection-lattice`** must name `projection-structure`. In a `typecase` with a
   projection type and a finite one, put the projection type first, since it is now a
   subtype.
6. **An operation on a projection type that lists its elements**, such as `elements`,
   signals `not-enumerable` in place of a plain `type-error`. It is still a `type-error`,
   with the structure for its datum.
7. **`structure-axioms`** returns longer lists, so code that compares one with a constant
   needs the new one.
8. **`make-probabilistic-hyperlattice`** returns a `probabilistic-lattice` for reading
   `:every`, and takes some lattices with reading `:bound` that it refused.
9. **`direct-product`** of an `m-hyperlattice` and a lattice has a value. It was an error.

### Added

- `hyperstructure`, the class above every type with a join and a meet, in the
  package `hyperlattices/hyperstructure`.
- `preordered-set` and `poset`, carriers with a preorder and with a partial
  order, with `make-preordered-set` and `make-poset`. The functions on elements,
  on the order and on axioms apply to them.
- `generalized-lattice`, a partial order that a join and a meet both give, and
  `multilattice`, a poset with its minimal upper and maximal lower bounds, with
  `make-generalized-lattice` and `make-multilattice`. `poset` and
  `generalized-lattice` were types of 0.1.5 that 1.0.0 dropped. The code is new.
- `ordered-superlattice`, a superlattice whose operations give one partial order,
  which is the superlattice of the literature, and `strong-hyperlattice`,
  `strong-quantum-measure-hyperlattice` and `strong-decoherence-hyperlattice`.
- The axioms `:antisymmetric`, `:order`, `:minimal-bounds`, `:bounds` and
  `:bounded`.
- `projection-structure`, the abstract class above both kinds of projection types.
- The condition `not-enumerable`, a `hyperlattice-error` and a `type-error`. An
  operation that goes through a whole carrier signals it for a structure whose
  elements can't be listed. Its datum is the structure.

### Changed

- `finite-hyperstructure` is a type and no longer a class: a `hyperstructure`
  whose elements can be listed. `typep`, `check-type` and `typecase` work as
  before. A method or a subclass must name `hyperstructure`.
- A class says which axioms hold, and one slot keeps an encoding, which computes
  the operations. The slots with tables and with the vectors for orthocomplements,
  probabilities, measures, states and decoherence functionals have left the
  classes. None of them was exported.
- Finite tables have left the library. An order is kept as two sets of bits for each
  element, the irreducible elements below it and those above it. A join or a meet
  that the order gives is read from the bits, and so are the upset and the
  superposition join. Any other hyperoperation is kept as its different sets, each
  once. The Boolean lattice of 256 elements takes about 20 kB, where its tables took
  4 MB.
- The axioms of a lattice are checked through its order, with a step for each pair
  of elements where there was one for each triple. When the check fails, the axioms
  are checked one by one, so the condition names the same axiom as before.
- A decoherence functional of rank *r* on a finite type is kept as a vector of *r*
  numbers for each element and one matrix of size *r*. `decoherence` computes a value
  when it is asked for, which takes a few times as long as reading a table.
- **`make-hyperlattice` asks for a strong hyperlattice**, and returns a
  `strong-hyperlattice`. With the new keyword `:strong nil` it takes any join
  hyperlattice, as before, and returns a `hyperlattice`.
- **`make-superlattice` asks for one partial order**, and returns an
  `ordered-superlattice`. With the new keyword `:ordered nil` it takes any
  superlattice, as before, and returns a `superlattice`.
- `hyperlattice` is also a `poset`. `m-hyperlattice` is under `superlattice` and
  `preordered-set`, and `lattice` under `strong-hyperlattice`, `multilattice` and
  `m-hyperlattice`. `probabilistic-hyperlattice` and `orthomodular-hyperlattice`
  are under `strong-hyperlattice`.
- **The projection types have joined the hierarchy.** `projection-hyperlattice` is
  an `orthomodular-hyperlattice`, and `projection-lattice` an
  `orthomodular-lattice`. With a density matrix they are a
  `decoherence-quantum-hyperlattice` and a `decoherence-quantum-lattice`.
- **`projection-lattice` is no longer a `projection-hyperlattice`**, nor is
  `projection-quantum-lattice` a `projection-quantum-hyperlattice`: the span is not
  the superposition join. Code that means both names `projection-structure`. In a
  `typecase`, a clause for a projection type must come before one for a type above
  it.
- The class `hyperstructure` stands in the error for a wrong argument where several
  types stood before, as in `join-set` of a number.
- `upset-hyperlattice`, `superposition-hyperlattice` and products of strong
  hyperlattices return a `strong-hyperlattice`. A quantum measure or a decoherence
  functional on one gives a type that is strong too.
- `structure-axioms` returns longer lists: `:order` for strong hyperlattices,
  `:preorder` and `:bounds` for lattices, and the axioms of a superlattice for an
  `m-hyperlattice`.
- The direct product of two m-hyperlattices, or of one and a lattice, is an
  `m-hyperlattice`. It was an error.
- `structure-axioms` names `:bounded` for the types that need a zero and a unit:
  those with a probability, a quantum measure or an orthocomplement. Their
  constructors check it as before.
- With `:reading :bound`, `make-probabilistic-hyperlattice` on a lattice for which
  the valuation law fails makes a `probabilistic-hyperlattice`. It was refused.
- With `:reading :every` and a check, `make-probabilistic-hyperlattice` returns a
  `probabilistic-lattice`, since only a lattice satisfies that reading.
- The axiom `:preorder` applies to every structure. It signalled an error on all
  but an `m-hyperlattice`.

### Fixed

- `longest-chain`, `height`, `covers`, `maximum-antichain` and `width` signal a
  `hyperlattice-error` on a superlattice whose relation is not reflexive and
  transitive. `longest-chain` and `height` could fail to return on one.

### Documentation and tests

- A page for each new package, and [docs/hyperstructure.md](docs/hyperstructure.md) with
  the hierarchy and how a structure is kept. The diagrams of the types are drawn from the
  classes by the new tool `tests/tools/class-diagrams.lisp`.
- The pages say that the `superlattice` of this library is wider than the one of the
  literature, and that its `generalized-lattice` is wider than what the literature calls
  by that name.
- Tests of the hierarchy, against axioms written without the library, for every pair of
  types; and of the bits against finite tables, for every function on every finite type.

## [1.6.0] - 2026-12-22

Roadmap milestone 1.6.0: projection hyperlattices, a postulate of this library
built on published results. Every symbol 1.5.0 exported is still exported, with
the same lambda list, and the class hierarchy of 1.5.0 is unchanged. The new
classes stand beside it.

### Added

- `projection-hyperlattice`, all projections on a finite-dimensional complex
  space with the superposition join, `projection-lattice`, the same projections
  with the span for a single-valued join, and `projection`, their element, in
  the package `hyperlattices/projection-hyperlattice`. Operations are computed
  when asked for, in exact arithmetic on rationals and complex rationals.
- `projection-index`, a growing set of projections under unique keys, with
  their order.
- `tensor-train`, an exact encoding of subspaces of a tensor product with one
  form for each subspace, in the package `hyperlattices/tensor-train`, and the
  generic functions that another encoding would specialize: `encode-basis`,
  `encode-product`, `decode-basis`, `factor-dimensions`, `basis-size`,
  `cut-sizes`, `canonical-form`, `basis-equal-p`, `append-bases`,
  `combine-basis`, `inner-products`, `tensor-basis`, `write-basis` and
  `read-basis`.
- Generic functions for projections: `make-projection-hyperlattice`,
  `make-projection-lattice`, `projection-onto`, `product-vector`, `superpose`,
  `projection-rank`, `projection-basis`, `projection-matrix`,
  `associativity-witness`, `element-key`, `write-element`, `read-element`,
  `make-projection-index`, `index-structure`, `store-element`,
  `stored-position` and `stored-element`.
- `projection-quantum-hyperlattice` and `projection-quantum-lattice`, with a
  density matrix R, the state s(p) = tr(p R) and the Kirkwood–Dirac values
  D(p, q) = tr(p R q), and the generic functions
  `make-projection-quantum-hyperlattice`, `density-matrix`, `state-support`,
  `purity`, `equal-states-p` and `conditional-state`.
- Composites of quantum systems: `tensor-product`, of two projection
  hyperlattices with or without states and of two projections;
  `reduced-state`, the state of a part; `schmidt-ranks`, which say across which
  cuts a pure state is entangled; and `split-basis`, for encodings.
- `in-join-p` and `equal-elements-p`, for every type.
- The condition `infinite-join`, a `not-single-valued`.
- Methods for the new classes on 30 generic functions of 1.5.0.
- Tests of the new types against echelon forms written without the library's
  matrices, the seven checks of [ROADMAP.md](ROADMAP.md) with what they found
  recorded there, and 21 deliberate breaks.
- Documentation: a page for each new package, three Hasse diagrams, and two
  experiments.

### Changed

- The `type-error` that those 30 generic functions signal names the wider types
  they apply to now.
- ROADMAP.md: the postulate of 1.6.0, with five theorems and their proofs. Two
  statements are corrected: the axioms of 1.4.0 admit functionals that are no
  Kirkwood–Dirac distribution, and Youssef's axioms fail for the two outcomes
  of a qubit. The milestone for composites is part of 1.6.0.

## [1.5.0] - 2026-12-21

Roadmap milestone 1.5.0: orthomodular and quantum hyperlattices, a postulate
of this library. Every symbol 1.4.0 exported is still exported, with the same
lambda list, and the class hierarchy of 1.4.0 is kept, with three classes
added to it.

### Added

- `orthomodular-hyperlattice`, a strong hyperlattice whose meet gives an
  orthomodular lattice L, with the join of L in x ∨ y whenever x ≤ y⊥, in the
  package `hyperlattices/orthomodular-hyperlattice`.
- `quantum-hyperlattice`, one with a state of L, and
  `decoherence-quantum-hyperlattice`, one with a decoherence functional of L,
  in the package `hyperlattices/quantum-hyperlattice`.
- Five generic functions: `make-orthomodular-hyperlattice`,
  `superposition-hyperlattice` (Nakano's hyperjoin on a modular lattice),
  `meet-lattice`, `make-quantum-hyperlattice` and
  `make-decoherence-quantum-hyperlattice`, each with a method on `t` that
  signals `type-error`.
- Methods for the new classes on `orthocomplement`, `orthogonal-p`,
  `commutes-p`, `probability`, `probabilities`, `state-p`, `mix-states`,
  `decoherence`, `conditional-quasiprobability`, `strongly-positive-p` and
  `direct-product`.
- The keyword `:weight` of `direct-product` when both factors are quantum
  lattices or hyperlattices: it gives the product the weighted state, or
  functional, of the two. Without it such a product has no state, as before.
- The axiom `:orthogonal-join`.
- Tests of the new types, and the six checks of [ROADMAP.md](ROADMAP.md), with
  what they found recorded there; 11 deliberate breaks.
- `tests/tools/hyperjoin-counts.lisp`, which counts the hyperjoins that
  satisfy the postulate on small lattices.
- Documentation: a page for each new package, four Hasse diagrams, and two
  experiments.

### Changed

- `orthomodular-lattice`, `quantum-lattice` and `decoherence-quantum-lattice`
  each have a second superclass: the hyperlattice of the same kind. No
  superclass is removed or reordered. `structure-axioms` of these lattices
  names `:strong` and `:orthogonal-join` too, which every lattice satisfies.
- `upset-hyperlattice` of an `orthomodular-lattice` returns an
  `orthomodular-hyperlattice` with the same orthocomplement, and that of a
  quantum lattice a quantum hyperlattice with the same state or functional.
  All are still hyperlattices with the joins they had.
- The `type-error` that `probability`, `probabilities`, `orthocomplement`,
  `orthogonal-p`, `commutes-p`, `state-p`, `mix-states`, `decoherence`,
  `conditional-quasiprobability` and `strongly-positive-p` signal names the
  wider types they apply to now.
- ROADMAP.md: the postulate of 1.5.0 asks for an orthomodular meet lattice.
  The condition it had before holds on the upset hyperlattice of every
  ortholattice, O₆ included. Composites of quantum systems have a milestone of
  their own.
- `tests/tools/join-readings.lisp` takes the definitions it shares with the new
  search from the tests. What it prints is the same.

## [1.4.0] - 2026-12-21

Roadmap milestone 1.4.0: ortholattices, orthomodular lattices and quantum
lattices, a postulate of this library. Every symbol 1.3.0 exported is still
exported, with the same lambda list, and the class hierarchy of 1.3.0 is
kept, with four classes added under `lattice`.

### Added

- `ortholattice`, a finite lattice with an orthocomplement, and
  `orthomodular-lattice`, in the package `hyperlattices/ortholattice`, with
  the constructors `horizontal-lattice` (MOₙ) and `pasted-lattice` (blocks
  pasted as in a Greechie diagram).
- `quantum-lattice`, an orthomodular lattice with a state s: s ≥ 0,
  s(1) = 1, additive on orthogonal pairs; and `decoherence-quantum-lattice`,
  whose state is the diagonal of a strongly positive decoherence functional,
  additive on orthogonal pairs and 0 on them. Both are in the package
  `hyperlattices/quantum-lattice`.
- Seventeen generic functions: `make-ortholattice`,
  `make-orthomodular-lattice`, `orthocomplementations`, `orthocomplement`,
  `orthogonal-p`, `commutes-p`, `orthomodular-p`, `blocks`,
  `make-quantum-lattice`, `state-p`, `find-state`, `mix-states`,
  `estimate-state`, `make-decoherence-quantum-lattice`, `born-lattice`,
  `conditional-quasiprobability` and `representing-density-matrix`, each with
  a method on `t` that signals `type-error`.
- Methods for the new classes on `probability`, `probabilities`,
  `decoherence`, `strongly-positive-p` and `direct-product`.
- The axioms `:orthocomplement-involution`,
  `:orthocomplement-order-reversing`, `:orthocomplement-complement`,
  `:orthomodular`, `:state-normalized`, `:state-non-negative`,
  `:state-additive`, `:decoherence-orthogonal-zero`,
  `:decoherence-orthogonal-additive` and `:decoherence-strongly-positive`.
- Tests of the new types, and the eight checks of [ROADMAP.md](ROADMAP.md),
  with what they found recorded there; 26 deliberate breaks.
- `tests/tools/join-readings.lisp`, the search that informs milestone 1.5.0.
- Documentation: a page for each new package, four Hasse diagrams, and two
  experiments.

### Changed

- The `type-error` that `probability`, `probabilities`, `decoherence` and
  `strongly-positive-p` signal has a wider expected type, such as
  `(or probabilistic-hyperlattice quantum-lattice)`, since they apply to two
  unrelated classes now.
- ROADMAP.md: the decoherence functional of 1.4.0 is additive on orthogonal
  pairs, not on every pair with meet 0. On MO₂ the axioms of 1.3.0 accept no
  decoherence functional, and the only quantum measure they accept is no
  state. The classes of 1.3.0 are unchanged, and docs/quantum-measure.md
  says where each kind belongs.
- CI: the first push of a new branch is compared with the last commit on main
  whose tests passed, so it no longer runs every test when no Lisp source
  changed. Downloads are tried again after a dropped connection.
- `tests/tools/deliberate-breaks.lisp` can run in parts at the same time,
  with `BREAKS_PART`.
- Internal helpers of quantum measures (the exact test for positive
  semidefinite matrices and the readers of tables of values) are shared with
  the new packages through `hyperlattices/internals`, which is not part of
  the API.

## [1.3.0] - 2026-12-21

Roadmap milestone 1.3.0: quantum measures, after R. D. Sorkin's quantum
measure theory, a postulate of this library. Every symbol 1.2.0 exported is
still exported, with the same lambda list, and the class hierarchy of 1.2.0
is kept, with four classes added to it. CI now also runs the tests with
SBCL on macOS and on Windows, and the source reads the same with CR LF
line ends.

### Added

- `quantum-measure-hyperlattice`, a bounded join hyperlattice with a
  quantum measure μ: μ(0) = 0, μ(1) = 1, μ ≥ 0 and Sorkin's third sum
  rule, I₃ = 0 on every triple of non-zero elements with pairwise meets
  0, under reading `:least` (the default) or `:every`. It has no upper
  bound and need not be monotone, so it is a subclass of `hyperlattice`
  and not of the probabilistic types. `quantum-measure-lattice` is its
  version on a lattice, a subclass of `lattice` and of
  `quantum-measure-hyperlattice`.
- `decoherence-hyperlattice`, a quantum measure structure whose measure is
  the diagonal of a decoherence functional: Hermitian, additive in each
  argument on disjoint pairs, with values in the complex rationals.
  `decoherence-lattice` is its version on a lattice. All four classes are
  in the package `hyperlattices/quantum-measure`.
- Ten generic functions: `make-quantum-measure-hyperlattice`,
  `quantum-measure-p`, `quantum-measure`, `quantum-measures`,
  `measure-reading`, `interference`, `make-decoherence-hyperlattice`,
  `decoherence-functional-p`, `decoherence` and `strongly-positive-p`,
  each with a method on `t` that signals `type-error`.
- The axioms `:measure-normalized`, `:measure-non-negative`,
  `:third-sum-rule`, `:decoherence-hermitian` and `:decoherence-additive`.
- Tests of the new types, and the four brute-force checks of
  [ROADMAP.md](ROADMAP.md): over every lattice up to 8 elements, and on
  the two-time histories of a qubit, with what they found recorded there.
- `tests/tools/sum-rules.lisp`, which prints where Sorkin's second sum
  rule fails to entail his third, on every lattice up to 8 elements.
- Documentation: a page for the new package, two Hasse diagrams, and two
  experiments.
- CI jobs that run the tests with SBCL on macOS, from Homebrew, and with
  SBCL 2.6.11 on Windows, from sbcl.org's installer pinned by its SHA-256.
  The Windows job checks out every text file with CR LF line ends and
  fails unless every Lisp and system file has them.
- `tests/tools/run-tests-lispworks.ps1`, which runs the tests with
  LispWorks 8.1 on Windows (`lw81.exe`) and prints
  `LISPWORKS-TESTS-PASSED` or `LISPWORKS-TESTS-FAILED`; the Windows CI
  job checks it with SBCL in Windows PowerShell and PowerShell 7.

### Changed

- ROADMAP.md: the 1.3.0 postulate gives a quantum measure non-negative
  rational values with no upper bound, in place of values in [0, 1], and
  asks the third sum rule of a decoherence functional, since check 2
  found that additivity alone does not give it.
- The generic-interface tests cover the new generic functions and package,
  and the test package of probabilistic lattices exports three more of its
  helpers for the tests of quantum measures.
- CI: the three SBCL jobs (Linux, macOS, Windows) decide whether a run
  passes, where only SBCL on Linux did; the other six Lisps still show
  their own results. The workflow starts on pushes to main and on
  tags, and once for each commit on a pull request. The tests run only
  when Lisp source or the CI itself has changed since the last commit on
  the branch whose run passed with all three SBCL jobs' tests run;
  otherwise the tests are skipped and every check finishes as passed. A
  newer commit on a pull request cancels the run still going for an older
  one.
- docs/testing.md describes the CI jobs and how to run the tests with
  LispWorks on Windows.

### Fixed

- With CR LF line ends, SBCL could not compile `src/conditions.lisp`: a
  `FORMAT` string that ended a line with a tilde had a Return after the
  tilde, where the tilde newline directive needs a Newline. The four such
  strings in `src/` and the five in `tests/tools/hasse-diagrams.lisp` now
  keep their text on one line and print exactly what they printed before;
  the Hasse diagrams are the same, byte for byte.

## [1.2.0] - 2026-12-20

Roadmap milestone 1.2.0: probabilistic hyperlattices, a postulate of this
library. Every symbol 1.1.0 exported is still exported, with the same
lambda list, and the class hierarchy of 1.1.0 is kept, with one class
added to it.

### Added

- `probabilistic-hyperlattice`, a bounded join hyperlattice with a
  probability P: P(0) = 0, P(1) = 1, x < y implies P(x) < P(y), and a
  hyper-valuation law under one of three readings, `:least` (the
  default), `:every` or `:bound`, each checked exactly with witnesses. It
  is a subclass of `hyperlattice`, in the package
  `hyperlattices/probabilistic-hyperlattice`.
- Three generic functions: `make-probabilistic-hyperlattice`,
  `hyper-valuation-p` and `probability-reading`, each with a method on
  `t` that signals `type-error`.
- The axiom `:hyper-valuation`.
- Tests of the new type, and the three brute-force checks of
  [ROADMAP.md](ROADMAP.md) over every lattice up to 8 elements, the upset
  hyperlattice of every lattice up to 6, and every join hyperlattice on
  the meet of a lattice up to 4, with what they found recorded there.
- Documentation: a page for the new package, a Hasse diagram of a
  probabilistic hyperlattice, and an experiment that compares the
  readings.
- A roadmap item for deriving the class hierarchy axiomatically, from
  type theory.

### Changed

- The library and its tests define no macros of their own. The six they
  had are replaced with plain definitions and functions:
  `define-generic` with 60 `defgeneric` forms, each with its method on
  `t`, and a helper function; `define-umbrella-package` with a
  `defpackage` that lists the symbols `hyperlattices` exports;
  `define-axiom` with a function for each axiom, registered in the axiom
  table; `do-bits` with the function `bitset-indices` and `dolist`;
  `defproperty` with `deftest` forms; and `failures` with a function. The
  API and the behaviour are unchanged. The internal package no longer
  exports `define-axiom`, `fail`, `do-bits` or `*generic-signatures*`;
  the tests keep their own table of the generic functions' signatures,
  and the test of `define-generic`'s expansion is now a test of the
  helper.
- `probabilistic-lattice` now has two superclasses, `lattice` and
  `probabilistic-hyperlattice`, so every probabilistic lattice is a
  probabilistic hyperlattice. It requires the axiom `:hyper-valuation` as
  well as its own; on a lattice that axiom asks nothing the valuation law
  does not. `structure-axioms` of a probabilistic lattice lists the
  probability axioms in a new order, and one 1.1.0 test that compared that
  order now checks the set instead.
- `probability` and `probabilities` have their methods on
  `probabilistic-hyperlattice`, which a probabilistic lattice inherits.
  They expect a `probabilistic-hyperlattice` where they expected a
  `probabilistic-lattice`.
- `make-probabilistic-hyperlattice` on a lattice makes a
  `probabilistic-lattice`, which asks the valuation law whatever its
  reading, so a lattice that satisfies `:bound` alone is refused there,
  though `hyper-valuation-p` accepts it.

### Fixed

- `docs/probabilistic-lattice.md` said that five generic functions have
  their methods on `lattice`; there are four.

## [1.1.0] - 2026-12-20

Roadmap milestone 1.1.0: probabilistic lattices, and the library
organized by algebraic data type around a generic interface. Every
symbol 1.0.0 exported is still exported by `hyperlattices`, with the same
lambda list, and the 1.0.0 tests pass; the only two changed are tests of
internal helpers, which now name them through a package of their own.

### Added

- `probabilistic-lattice`, a lattice with an L-probability function in
  Narens' sense (rational values, every axiom checked exactly with
  witnesses), with `make-probabilistic-lattice`, `probability`,
  `probabilities`, `probability-valuation-p`, `height-probability` and
  `l-probabilistic-p`; and the lattice properties it rests on: `modular-p`,
  `boolean-p`, `uniquely-complemented-p`, `pseudocomplement`,
  `pseudocomplemented-p`, `heyting-implication`, `heyting-p`, `regular-p`,
  `regular-elements`, `refutation-join`, `refutation-lattice` and `stone-p`.
- The package `hyperlattices/generic-interface`, restored: the 1.0.0
  rewrite dropped the name, which 0.1.5 used for its generic functions.
  It now holds one generic function for each operation of the library, 61
  in all, and none of 0.1.5's definitions or its global nicknames
  (`hyperlattices/api`, `hl/api`, `hl-api`).
- A package for each type, with its class and constructors:
  `hyperlattices/finite-hyperstructure`, `hyperlattices/superlattice`,
  `hyperlattices/hyperlattice`, `hyperlattices/lattice`,
  `hyperlattices/m-hyperlattice` and
  `hyperlattices/probabilistic-lattice`; and `hyperlattices/conditions`
  for the conditions. `hyperlattices` exports every symbol they export.
- Tests of the generic interface, and the brute-force checks of
  [ROADMAP.md](ROADMAP.md) over every lattice up to 8 elements and every
  distributive lattice with up to 6 join-irreducibles. CI runs them on all
  seven Lisps.
- Documentation in `docs/`: a page for each package, a quick start,
  experiments to try at the REPL, and a page on testing, with Hasse
  diagrams drawn by `tests/tools/hasse-diagrams.lisp`. Every example on
  the pages is checked against the library by `tests/tools/examples.lisp`,
  and `tests/tools/exports.lisp` checks that every exported symbol is
  documented.

### Changed

- Every function of 1.0.0 that operates on a structure is now a generic
  function, with methods on the class it applies to:
  `finite-hyperstructure` for the operations of every type, `lattice` for
  `upset-hyperlattice` and the lattice properties. An argument of no type
  a generic function applies to still signals `type-error`, and
  `direct-product` of two structures with no product still signals
  `hyperlattice-error`. `m-hyperlattice` has its own method for `leq`, and
  `superlattice`, `hyperlattice` and `lattice` their own methods for
  `direct-product`.
- The symbols of `hyperlattices` now belong to the packages above, so they
  print with those packages' names where `hyperlattices` is not used.
- The tests moved from `t/` to `tests/`; the system is still
  `hyperlattices/test`.
- [ROADMAP.md](ROADMAP.md): 1.1.0 is marked as implemented, and the
  ground rule of a separate system for each milestone is replaced by one
  package for each type. Check 2 is decided by exact linear algebra
  instead of a search over a rational grid, the claim that a finite
  lattice is L-probabilistic exactly when it is modular now excludes the
  one-element lattice, and checks 1 and 3 state the sizes tested.
- `tests/tools/deliberate-breaks.lisp` breaks the library through its
  methods, and covers the probabilistic lattices and the generic
  interface: 40 breaks.

### Removed

- `docs/api.md` and the tool that generated it, replaced by the pages in
  `docs/`.

## [1.0.1] - 2026-12-19

### Added

- [ROADMAP.md](ROADMAP.md): planned probabilistic lattices, probabilistic
  hyperlattices, complex-valued probabilities, quantum lattices and quantum
  hyperlattices, each with its postulates and brute-force checks. The
  README's "Not included" section links to it. No code changes.

## [1.0.0] - 2026-12-16

A rewrite. Version 0.1.5 loaded on SBCL, but most of its generic functions
returned their argument unchanged, its lattice join and meet were fixed
functions of the symbols `top` and `bottom`, its only test checked that 1 = 1,
and LispWorks rejected its class definitions (issue #1). Nothing in it is
kept. The public API is all new, and version 1.0.0 marks it as the stable
one (SemVer §5): a later breaking change to it needs a new major version.

### Removed

Every package, class and function of 0.1.5:

- Packages `hyperlattice`, `hyperlattices/generic-interface` (nicknames
  `hyperlattices/api`, `hl/api`, `hl-api`), `hyperlattices/hash-table-utils`,
  `hyperlattices/partially-ordered-set` (nicknames `hyperlattices/poset`,
  `hl/poset`, `hl-poset`, `partially-ordered-set`, `poset`),
  `hyperlattices/generalized-lattice` (nickname `generalized-lattice`),
  `hyperlattices/lattice` (nickname `lattice`),
  `hyperlattices/probabilistic-lattice` (nickname `probabilistic-lattice`),
  `hyperlattices/hyperlattice` (nickname `hyperlattice`) and
  `hyperlattices/probabilistic-hyperlattice` (nickname
  `probabilistic-hyperlattice`). The new code has one package,
  `hyperlattices`, with no global nicknames.
- Classes `poset`, `generalized-lattice`, `lattice`, `hyperlattice`,
  `probabilistic-lattice` and `prob-hyperlattice`. New classes named
  `lattice` and `hyperlattice` exist, but in another package and with other
  slots, constructors and meaning.
- Generic functions `supremum`, `infimum`, `join`, `meet`, `element-of`,
  `relation-of`, `supremum-of`, `infimum-of`, `member-p`, `closure`,
  `cover`, `dimension`, `chain`, `antichain`, `slice`, `combine`,
  `longest-chain-p`, `largest-antichain-p`, `homomorphic-p`,
  `isomorphic-p` and `congruent-p`. Of these, `join`, `meet` and
  `isomorphic-p` return under the same names as ordinary functions with new
  signatures.
- Functions and accessors `elements`, `leq`, `less-than-p`,
  `less-than-or-equal-p`, `greater-than-p`, `greater-than-or-equal-p`,
  `elements-of`, `sup-of`, `inf-of`, `puthash`, `merge-hash-tables`,
  `intersection-hash-tables` and `hash-keys`.
- The `lattice-`, `hyperlattice-` and `prob-hyperlattice-` families: `-sup`,
  `-inf`, `-add`, `-remove`, `-member-p`, `-sup-set`, `-inf-set` and
  `-closure`.
- Probabilistic lattices and probabilistic hyperlattices. No published
  definition matched what 0.1.5 sketched, so they are left out rather than
  guessed at.
- The dependencies on alexandria, serapeum, closer-mop and trivial-types.
- 25 pages under `docs/` that described features the code never had
  (plotting, machine learning, homomorphic encryption and others).

### Added

- One package, `hyperlattices`, with 68 exported symbols, documented in
  [docs/api.md](docs/api.md).
- Classes `finite-hyperstructure`, `superlattice`, `hyperlattice`, `lattice`
  and `m-hyperlattice`, ordered by inclusion of the structures.
- Constructors `make-lattice`, `make-hyperlattice`, `make-superlattice`,
  `make-m-hyperlattice`, `lattice-from-order`, `upset-hyperlattice`,
  `direct-product` and `operation-from-table`. Each checks its axioms and
  signals `axiom-violation` with witnesses when one fails.
- Operations `join-set`, `meet-set`, `join`, `meet`, `join-sets` and
  `meet-sets`; carrier functions `elements`, `cardinality` and `element-p`.
- Axiom checks `structure-axioms`, `axiom-description`, `axiom-violations`,
  `valid-p`, `check-axioms`, `strong-p` and `konstantinidou-mittas-p`.
- Order functions `leq`, `lt`, `join-leq`, `covers`, `bottom`, `top`,
  `bounded-p`, `principal-ideal`, `principal-filter`, `longest-chain`,
  `height`, `maximum-antichain` and `width`.
- Properties `complements`, `complemented-p`, `distributive-p`,
  `s-distributive-p`, `subhyperlattice-p`, `ideal-p`, `filter-p`,
  `prime-ideal-p` and `congruence-p`.
- Morphisms `homomorphism-p`, `isomorphism` and `isomorphic-p`.
- `print-tables`, and the examples `chain-lattice`, `boolean-lattice`,
  `diamond-lattice`, `pentagon-lattice` and `lashkenari-davvaz-hyperlattice`.
- Conditions `hyperlattice-error`, `axiom-violation`, `not-an-element` and
  `not-single-valued`, with their readers.
- A cl-falsify test suite (46 tests: known answers, properties checked
  against brute-force models, and hardening against bad input), with 100%
  sb-cover branch coverage and a deliberate-break check in `t/tools/`.
- `t/tools/api-reference.lisp`, which writes `docs/api.md` from the
  docstrings.
- GitHub Actions CI on SBCL, CCL, ECL, ABCL, Clasp, CLISP and CMUCL.

### Changed

- The test suite moved from Parachute to cl-falsify. Every check of the
  rewrite's Parachute suite is kept in `t/known-answers.lisp`.
- The README now states the definitions the code follows, with references,
  and the choices the definitions leave open.

### Fixed

- Issue #1: the LispWorks error on `funcallable-standard-class` is gone,
  because the code that caused it is gone.

[1.0.1]: https://github.com/thephoeron/hyperlattices/compare/v1.0.0...v1.0.1
[1.0.0]: https://github.com/thephoeron/hyperlattices/compare/e08614b...v1.0.0
