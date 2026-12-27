# HYPERLATTICES

[![Quicklisp](https://quickdocs.org/badge/hyperlattices.svg)](https://quickdocs.org/hyperlattices/)
[![CI](https://github.com/thephoeron/hyperlattices/actions/workflows/ci.yml/badge.svg)](https://github.com/thephoeron/hyperlattices/actions/workflows/ci.yml)
[![MIT License](https://img.shields.io/badge/license-MIT-blue.svg)](./LICENSE)

Posets, lattices, hyperlattices, superlattices and their quantum forms for
Common Lisp, following the axioms of the published literature. Portable ANSI
Common Lisp with no dependencies.

Version 1.0.0 is a rewrite, and its API is meant to be the stable one. It
replaces every class and function of 0.1.5; [CHANGELOG.md](./CHANGELOG.md)
lists what was removed and what replaces it. Version 1.1.0 adds
probabilistic lattices and organizes the library by algebraic data type:
each type is a class in a package of its own, and every operation is a
generic function in `hyperlattices/generic-interface`, specialized on the
most specific class it applies to. Version 1.2.0 adds probabilistic
hyperlattices, a postulate of this library, under three readings of the
valuation law. Version 1.3.0 adds quantum measures in the sense of Sorkin,
which need not be monotone, and decoherence functionals, their complex
form. Version 1.4.0 adds ortholattices, orthomodular lattices and quantum
lattices: a state on the propositions about a quantum system, estimated from
samples or given by a density matrix, with a decoherence functional that
carries its phase. Version 1.5.0 adds quantum hyperlattices, whose join may be
a set: the join of two outcomes of one measurement can hold the events that are
superpositions of them. Version 1.6.0 adds projection hyperlattices: all
projections on a complex space, not a finite selection, with their quantum
states and Kirkwood–Dirac values, and the composites of such systems, entangled
events and states included. Version 2.0.0 derives the class hierarchy from the axioms of
the types. Posets, generalized lattices and multilattices join it, a hyperlattice is
strong unless you ask otherwise, a type may be infinite, and finite orders are kept as
bits in place of tables. [CHANGELOG.md](./CHANGELOG.md#200---2026-12-22) has a guide for
code written for 1.6.0. Version 2.1.0 adds linear maps, which act on projections and
their states, on one factor or a few of many, and version 2.2.0 looks only at the factors
where a map acts. Version 2.3.0 does the same in less time, takes many
maps in one call, and says what many measurements of one state find. Version 2.4.0 adds the
numbers *p* + *q*√2, exact as all others here, so that the gate T has a map and the states after it
have their true probabilities.

The documentation is at
[thephoeron.github.io/hyperlattices](https://thephoeron.github.io/hyperlattices/),
from the pages in [docs/](./docs/index.md): a page for each package, a quick
start, and experiments to try at the REPL.

## What a hyperlattice is

### In brief

If you know algebraic data types, think of a lattice as an abstract type `L`
with two binary operations and a few laws, much as a monoid is a type with
one operation and its laws:

- **join** (∨) gives the least element above both arguments: `max` on
  integers, `union` on sets, or the least common supertype in a type system
  where every pair of types has one.
- **meet** (∧) gives the greatest element below both: `min`, `intersection`,
  or the greatest common subtype.

Both operations are idempotent (x ∨ x = x), associative and commutative, so
neither grouping nor argument order matters. They are tied together by
absorption (x ∨ (x ∧ y) = x and x ∧ (x ∨ y) = x). Reading x ≤ y as
x ∧ y = x gives a partial order in which x ∨ y is the least upper bound of x
and y, and x ∧ y the greatest lower bound.

A **hyperlattice** keeps the meet but lets the join return a non-empty *set*
of elements instead of a single one:

```
join : L × L → NonEmptySet(L)    ; a hyperoperation
meet : L × L → L
```

The laws are restated for sets. Where a lattice law says that two results are
equal, the hyperlattice law says either that an element belongs to a result,
or that two sets are equal once the join is applied to each element of a set
and the results are united. For example, take 0, 1 and 2 with `min` as the
meet, and let x ∨ y be every element at or above `max(x, y)`. Then
0 ∨ 1 = {1, 2}, and 1 ∨ 1 = {1, 2}, which contains 1 as idempotence asks. In
this library that structure is `(upset-hyperlattice (chain-lattice 3))`.

A **superlattice** makes the meet set-valued as well. By default this library checks
every law when you build a structure, and reports the elements that break one when it
fails.

### Formal definition

A *hyperoperation* on a set L maps each pair of elements to a subset of L.
For sets A and B, A ∨ B is the union of a ∨ b over a ∈ A and b ∈ B.

A **join hyperlattice** (Konstantinidou and Mittas, 1977) is a set with a
hyperoperation ∨ into the non-empty subsets and an ordinary operation ∧ such
that, for all x, y, z:

1. x ∈ x ∨ x and x ∧ x = x
2. (x ∨ y) ∨ z = x ∨ (y ∨ z) and (x ∧ y) ∧ z = x ∧ (y ∧ z)
3. x ∨ y = y ∨ x and x ∧ y = y ∧ x
4. x ∈ x ∧ (x ∨ y) and x ∈ x ∨ (x ∧ y)

These are the four axioms as restated by Soltani Lashkenari and Davvaz (2017).
Konstantinidou and Mittas add a fifth: x ∈ x ∨ y implies x ∧ y = y.
Kehayopulu (2019) argues it is better treated as an additional property, and
the class `hyperlattice` does so. Rasouli and Davvaz (2010) call a hyperlattice
**strong** when y ∈ x ∨ y implies x ∧ y = x, so that its join and its meet give one
order. Whenever ∨ and ∧ are commutative the two conditions are the same one
with x and y renamed, so on every valid structure `strong-p` and
`konstantinidou-mittas-p` agree; both names are kept because the literature
uses both. `make-hyperlattice` asks for a `strong-hyperlattice`, and with
`:strong nil` for a `hyperlattice` alone.

A **superlattice** (Mittas and Konstantinidou, 1989) makes ∧ multi-valued as
well, with idempotence and absorption read as membership. These laws give no order,
and the superlattice of Jakubík (1994) asks for one that both operations agree on. In
this library that is an `ordered-superlattice`, which `make-superlattice` makes unless
told otherwise. A **Morgado
hyperlattice** (m-hyperlattice) starts from a preorder and takes x ∨ y as the
set of least upper bounds of {x, y} and x ∧ y as the set of greatest lower
bounds, both required to be non-empty.

A **poset** has an order and no operations. When a join and a meet, both multi-valued,
agree with the order, it is a **generalized lattice**, and with the minimal upper and
the maximal lower bounds for them it is a **multilattice** (Benado, 1955).

### The types

One type is under another exactly when its axioms entail the other's, for operations
that mean the same. The diagram has the types up to lattices, the more general ones
higher:

![Hasse diagram of the types from preordered sets and hyperstructures down to lattices](./docs/assets/images/hasse/types-to-lattices.svg)

[ROADMAP.md](./ROADMAP.md) has a written proof for each entailment, and the tests hold a
counterexample for each pair of types without one. A type says which
axioms hold, and nothing about how the elements are kept. The probabilistic and quantum
types below have [a diagram with all 33](./docs/hyperstructure.md).

## Installing

The library is in [Quicklisp](https://www.quicklisp.org/beta/):

```lisp
(ql:quickload "hyperlattices")
```

Quicklisp's dist of 2026-12-26 has version 2.3.0. The numbers with √2 came
after it, in 2.4.0. To have them before the next dist, add
[Ultralisp](https://ultralisp.org/), which follows this repository, to
Quicklisp:

```lisp
(ql-dist:install-dist "http://dist.ultralisp.org/" :prompt nil)
```

In a new session, the same `ql:quickload` loads the latest version. Quicklisp
then takes any other library that Ultralisp has from there too. If you would
rather not, clone this repository into `~/quicklisp/local-projects/`, and the
same form loads your copy instead.

## Quick start

```lisp
(ql:quickload "hyperlattices")
(defpackage #:demo (:use #:cl) (:local-nicknames (#:hl #:hyperlattices)))
(in-package #:demo)

;; A lattice from a partial order
(defvar *n5* (hl:pentagon-lattice))
(hl:join *n5* :a :c)            ; => :TOP
(hl:distributive-p *n5*)        ; => NIL, (:B :A :C)

;; A hyperlattice from tables: Example 3 of Soltani Lashkenari and Davvaz (2017)
(defvar *h* (hl:lashkenari-davvaz-hyperlattice))
(hl:join-set *h* :b :c)         ; => (:A :B :C)
(hl:join *h* :b :c)             ; signals NOT-SINGLE-VALUED
(hl:valid-p *h*)                ; => T
(hl:strong-p *h*)               ; => NIL
(type-of *h*)                   ; => HYPERLATTICES/HYPERLATTICE:HYPERLATTICE
(hl:axiom-violations *h* :axioms '(:konstantinidou-mittas))
;; => ((:KONSTANTINIDOU-MITTAS :B :C))
(hl:print-tables *h*)

;; Your own hyperlattice: JOIN returns a list, MEET an element
(hl:make-hyperlattice '(0 1 2)
                      (lambda (a b) (loop for x from (max a b) to 2 collect x))
                      #'min)
;; Constructors check every axiom and signal AXIOM-VIOLATION with witnesses. This
;; one asks that the hyperlattice be strong, unless you add :STRONG NIL.

;; An order that is no lattice: A and B have two nearest upper bounds
(defun below (x y)
  (or (eql x y) (eql x 0) (eql y 1) (and (member x '(a b)) (member y '(c d)) t)))
(hl:maximum-antichain (hl:make-poset '(0 a b c d 1) #'below))        ; => (C D)
(hl:join-set (hl:make-multilattice '(0 a b c d 1) #'below) 'a 'b)    ; => (C D)

;; The standard hyperlattice on a lattice: a join b = everything above a ∨ b
(hl:upset-hyperlattice (hl:boolean-lattice 2))
```

## Probabilistic lattices

A *probabilistic lattice* is a finite lattice with an L-probability
function (Narens 2015, Def. 4.8): a map P into the rationals with
P(0) = 0, P(1) = 1, x < y ⇒ P(x) < P(y), and the valuation law
P(x ∨ y) + P(x ∧ y) = P(x) + P(y). Every axiom is checked exactly, with
witnesses, as for the other types.

| N₅: not modular, so no L-probability | M₃: modular, so the height probability (atoms 1/2) | 2³: Boolean, uniquely complemented |
|:-:|:-:|:-:|
| ![Hasse diagram of the pentagon lattice N5](./docs/assets/images/hasse/n5.svg) | ![Hasse diagram of the diamond lattice M3](./docs/assets/images/hasse/m3.svg) | ![Hasse diagram of the Boolean lattice of subsets of {a, b, c}](./docs/assets/images/hasse/b3.svg) |

```lisp
;; In the package DEMO of the quick start, with HL for HYPERLATTICES.

;; A finite lattice with at least two elements carries an L-probability
;; exactly when it is modular (Narens, Thm. 4.11, and Birkhoff's height
;; function for the converse).
(hl:l-probabilistic-p (hl:pentagon-lattice))   ; => NIL, (:A :C :B)
(hl:probabilities (hl:height-probability (hl:diamond-lattice)))
;; => ((:BOTTOM . 0) (:A . 1/2) (:B . 1/2) (:C . 1/2) (:TOP . 1))

;; Your own probabilities: a function of an element, or an alist
(hl:make-probabilistic-lattice (hl:boolean-lattice 2)
                               (lambda (x) (case x (0 0) (1 1/3) (2 2/3) (3 1))))

;; A weight of 0 on an atom gives a probability valuation in the sense of
;; Narens (2017), but not an L-probability, which must be strictly monotone.
(hl:probability-valuation-p (hl:boolean-lattice 2) '((0 . 0) (1 . 0) (2 . 1) (3 . 1)))
;; => T
(hl:make-probabilistic-lattice (hl:boolean-lattice 2) '((0 . 0) (1 . 0) (2 . 1) (3 . 1)))
;; signals AXIOM-VIOLATION: Axiom :PROBABILITY-STRICTLY-MONOTONE
;; (x < y implies P(x) < P(y)) fails for 0, 1.

;; Pseudocomplements and the refutation lattice (Narens, §§3.4-3.5)
(mapcar (lambda (x) (hl:pseudocomplement (hl:pentagon-lattice) x))
        (hl:elements (hl:pentagon-lattice)))   ; => (:TOP :C :C :B :BOTTOM)
(hl:regular-elements (hl:pentagon-lattice))     ; => (:BOTTOM :B :C :TOP)
```

Two points differ from Narens. Probabilities are rationals rather than values
in a nonstandard extension of [0, 1]; for finite lattices nothing is lost,
since the normalized height function of a finite modular lattice is a
rational L-probability. And a one-element lattice, though modular, has no
L-probability, because there 0 = 1. [ROADMAP.md](./ROADMAP.md) has the
definitions and results from the book, and the brute-force checks that the
test suite runs.

## Probabilistic hyperlattices

A *probabilistic hyperlattice* is a bounded join hyperlattice, ordered by its
meet, with a probability P: P(0) = 0, P(1) = 1, x < y ⇒ P(x) < P(y), and a
hyper-valuation law. The join is a set, so the law has to say which elements
of x ∨ y it speaks of, and the library offers three readings: `:least` (the
default), P(x) + P(y) = P(x ∧ y) + min P on x ∨ y; `:every`, the equation for
every element of x ∨ y; and `:bound`, ≤ for every element of x ∨ y. This is a
postulate of this library, not a published definition, and
[ROADMAP.md](./ROADMAP.md) records what its brute-force checks found. Every
probabilistic lattice is a probabilistic hyperlattice, those with reading `:every` are
exactly the probabilistic lattices, and all are strong.

```lisp
;; The upset hyperlattice of the chain 0 < 1 < 2 joins x and y to every
;; element at or above both.
(defvar *chain-up* (hl:upset-hyperlattice (hl:chain-lattice 3)))
(hl:make-probabilistic-hyperlattice *chain-up* '((0 . 0) (1 . 1/2) (2 . 1)))

;; :EVERY fails at once: 0 join 0 = {0, 1, 2} would need P(0) = P(1).
(hl:hyper-valuation-p *chain-up* '((0 . 0) (1 . 1/2) (2 . 1)) :reading :every)
;; => NIL, (:HYPER-VALUATION 0 0)
```

## Quantum measures

A *quantum measure* on a bounded join hyperlattice is a map μ into the
rationals with μ(0) = 0, μ(1) = 1, μ ≥ 0 and Sorkin's third sum rule:
I₃(a, b, c) = μ(a ∨ b ∨ c) − μ(a ∨ b) − μ(b ∨ c) − μ(a ∨ c) + μ(a) + μ(b) +
μ(c) = 0 for every triple of non-zero elements with pairwise meets 0. The
second sum rule, I₂(a, b) = μ(a ∨ b) − μ(a) − μ(b) = 0, is not asked, so two
disjoint elements may interfere, and a part can measure more than the whole.
A *decoherence functional* is its complex form: a Hermitian map D from pairs
to the complex rationals, additive in each argument on disjoint pairs, whose
diagonal is a quantum measure. On a hyperlattice the measure of a join that
is a set is read as its least value (`:least`, the default) or every value
(`:every`). This is a postulate of this library after R. D. Sorkin, "Quantum
Mechanics as Quantum Measure Theory" (1994), and [ROADMAP.md](./ROADMAP.md)
records what its brute-force checks found: on a lattice that is not
distributive, I₂ = 0 need not give I₃ = 0, so a probabilistic lattice need
not be a quantum measure.

```lisp
;; Amplitudes 1 and -1/2 on two disjoint histories: scaled so that the whole
;; measures 1, the first measures 4.
(hl:interference (hl:make-quantum-measure-hyperlattice
                  (hl:boolean-lattice 2) '((0 . 0) (1 . 4) (2 . 1) (3 . 1)))
                 1 2)
;; => -4, (-4)

;; M3's probability valuation breaks the third sum rule: a join b = 1 meets c.
(hl:quantum-measure-p (hl:diamond-lattice)
                      '((:bottom . 0) (:a . 1/2) (:b . 1/2) (:c . 1/2) (:top . 1)))
;; => NIL, (:THIRD-SUM-RULE :A :B :C)
```

## Quantum lattices

An *ortholattice* is a lattice with an orthocomplement *x*⊥, and an
*orthomodular lattice* one in which x ≤ y implies y = x ∨ (x⊥ ∧ y). Its
*blocks*, the maximal Boolean parts, are its contexts: the outcomes of one
measurement each. A *quantum lattice* is an orthomodular lattice with a
state s: s ≥ 0, s(1) = 1, and s(x ∨ y) = s(x) + s(y) whenever x ≤ y⊥. It may
carry a *decoherence functional* D, additive on orthogonal pairs, with
s(x) = D(x, x). A density matrix ρ gives one, D(x, y) = tr(Pₓ ρ Pᵧ), which
between rank-one projectors is the Kirkwood–Dirac quasiprobability. This is a
postulate of this library, and [ROADMAP.md](./ROADMAP.md) records what its
brute-force checks found.

| MO₂, a qubit measured along two axes | Two experiments that share the outcome c |
|:-:|:-:|
| ![Hasse diagram of MO2 with the Born probabilities of a qubit: 9/25 and 16/25 along z, 1/2 and 1/2 along x](./docs/assets/images/hasse/mo2-qubit.svg) | ![Hasse diagram of the pasting of the blocks {a, b, c} and {c, d, e}](./docs/assets/images/hasse/two-blocks.svg) |

```lisp
;; Two experiments share the outcome C, but saw it 40% and 50% of the time.
;; The nearest state is 1/20 away from both.
(multiple-value-bind (state distance)
    (hl:estimate-state (hl:pasted-lattice '((a b c) (c d e)))
                       '(((a . 30) (b . 30) (c . 40))
                         ((c . 50) (d . 25) (e . 25))))
  (list (hl:probability state 'c) distance))
;; => (9/20 1/20)

;; A state certain of the first outcome in both of two contexts: the lattice
;; allows it, and no qubit measured along two axes at right angles has it.
(defvar *sure*
  (hl:make-quantum-lattice
   (hl:horizontal-lattice 2)
   '((:bottom . 0) (1 . 1) (-1 . 0) (2 . 1) (-2 . 0) (:top . 1))))
```

[docs/quantum-lattice.md](./docs/quantum-lattice.md) goes on from there: the
density matrix behind a state, if there is one, and the conditional form
D(x, y) / D(y, y), whose values need not be probabilities.

## Quantum hyperlattices

An *orthomodular hyperlattice* is a strong hyperlattice whose meet gives an
orthomodular lattice L, with the join of L in x ∨ y whenever x ≤ y⊥. A *quantum
hyperlattice* adds a state of L, or a decoherence functional. This is a
postulate of this library, and [ROADMAP.md](./ROADMAP.md) records what its
brute-force checks found. The states and functionals are exactly those of L:
the hyperjoin puts no condition on them. What it adds is a record of which
events belong together. On the superposition join, Nakano's hyperjoin on a
modular lattice, that is which events are superpositions of the outcomes of a
measurement.

| a ∨ a⊥ on the superposition join, for a qubit | O₆, left out: no state tells the elements marked alike apart |
|:-:|:-:|
| ![Hasse diagram of MO2 with the superposition join of a and a' marked and the probabilities of a qubit: 9/10 and 1/10 for a and a', 1/2 for b and b'](./docs/assets/images/hasse/mo2-superposition-qubit.svg) | ![Hasse diagram of the hexagon O6 with the elements that no state tells apart marked alike: a and b, and b' and a'](./docs/assets/images/hasse/o6-merged.svg) |

```lisp
;; A qubit measured along two axes, K and -K for the outcomes along axis K.
(defvar *qubit*
  (hl:make-quantum-hyperlattice
   (hl:superposition-hyperlattice (hl:horizontal-lattice 2))
   '((:bottom . 0) (1 . 9/10) (-1 . 1/10) (2 . 1/2) (-2 . 1/2) (:top . 1))))
(hl:join-set *qubit* 1 -1)                      ; => (2 -2 :TOP)
(hl:join (hl:meet-lattice *qubit*) 1 -1)        ; => :TOP
```

[docs/quantum-hyperlattice.md](./docs/quantum-hyperlattice.md) goes on from
there.

## Projection hyperlattices and composites

The quantum types above are finite, and no finite type can be all of quantum
mechanics. A *projection hyperlattice* holds every projection on ℂⁿ, or equally
every subspace. It is an orthomodular hyperlattice with infinitely many elements. Its events, its states tr(p ρ), the values tr(p ρ q) and its composites
are those of quantum mechanics in dimension n, in exact arithmetic on complex
rationals. It computes an operation when asked, and tests whether an element is
in a join instead of listing the join. [ROADMAP.md](./ROADMAP.md) has the
postulate, five theorems with their proofs, and what its checks found.

| Projections of a qubit along three axes, with \|0⟩ ∨ \|1⟩ marked | Events of two qubits in a Bell state, with \|00⟩ ∨ \|11⟩ marked |
|:-:|:-:|
| ![Hasse diagram of the projections of a qubit along three axes, with those in the join of 0 and 1 marked](./docs/assets/images/hasse/qubit-projections.svg) | ![Hasse diagram of events of two qubits with their probabilities in a Bell state, with those in the join of 00 and 11 marked](./docs/assets/images/hasse/two-qubits.svg) |

```lisp
(defvar *q* (hl:make-projection-hyperlattice 2))
(defvar *zero* (hl:projection-onto *q* '((1 0))))
(defvar *one* (hl:projection-onto *q* '((0 1))))
(defvar *plus* (hl:projection-onto *q* '((1 1))))
(hl:in-join-p *q* *plus* *zero* *one*)          ; => T

;; Two qubits, and the Bell state (|00> + |11>)/sqrt 2. Vectors need no norm.
(defvar *pair* (hl:tensor-product *q* *q*))
(defvar *bell* (hl:make-projection-quantum-hyperlattice *pair* '((1 1 0 0 1))))
(hl:probability *bell* (hl:tensor-product *zero* *zero*))              ; => 1/2
(hl:decoherence *bell* (hl:tensor-product *zero* *zero*)
                       (hl:tensor-product *plus* *plus*))              ; => 1/4
(hl:density-matrix (hl:reduced-state *bell* '(0)))  ; => #2A((1/2 0) (0 1/2))

;; A linear map on the first qubit. Hadamard needs no root of 2 either.
(defvar *hadamard* (hl:make-linear-map '(2 2) (list (list (cons 0 #2A((1 1) (1 -1)))))))
(hl:probability (hl:transform *hadamard* *bell*)
                (hl:tensor-product *zero* *zero*))                     ; => 1/4
```

A projection is kept as an exact *tensor train*, which has one form for each
subspace and room for a GHZ state of 64 qubits. States with no structure still
need about 2ⁿ numbers. A *linear map* is a sum of products of small matrices, so one on
two of 64 qubits is short too. Quantum gates and circuits are planned in
[OPEN-BLACKFIRE](https://github.com/thephoeron/open-blackfire), on these maps.
[docs/projection-hyperlattice.md](./docs/projection-hyperlattice.md) and
[docs/linear-map.md](./docs/linear-map.md) go on from there.

## API

The library has a package for each type, a package for its generic
functions and one for its conditions. The package `hyperlattices` exports
every symbol they export, so code that uses the library needs only that
one. [docs/](./docs/index.md) has a page for each package.

| Package | Exports |
|---|---|
| `hyperlattices/generic-interface` | One generic function for each operation, 156 in all |
| `hyperlattices/conditions` | `hyperlattice-error` `axiom-violation` `not-an-element` `not-single-valued` `infinite-join` `not-enumerable` and their readers |
| `hyperlattices/hyperstructure` | `hyperstructure`, the class of every type with a join and a meet |
| `hyperlattices/finite-hyperstructure` | `finite-hyperstructure`, the type of those whose elements can be listed; `axiom-description` `operation-from-table` |
| `hyperlattices/preordered-set` | `preordered-set` `make-preordered-set` |
| `hyperlattices/poset` | `poset` `make-poset` |
| `hyperlattices/generalized-lattice` | `generalized-lattice` `make-generalized-lattice` |
| `hyperlattices/multilattice` | `multilattice` `make-multilattice` |
| `hyperlattices/superlattice` | `superlattice` `make-superlattice` |
| `hyperlattices/ordered-superlattice` | `ordered-superlattice` |
| `hyperlattices/hyperlattice` | `hyperlattice` `make-hyperlattice` `lashkenari-davvaz-hyperlattice` |
| `hyperlattices/strong-hyperlattice` | `strong-hyperlattice` |
| `hyperlattices/lattice` | `lattice` `make-lattice` `lattice-from-order` `chain-lattice` `boolean-lattice` `diamond-lattice` `pentagon-lattice` |
| `hyperlattices/m-hyperlattice` | `m-hyperlattice` `make-m-hyperlattice` |
| `hyperlattices/probabilistic-lattice` | `probabilistic-lattice` |
| `hyperlattices/probabilistic-hyperlattice` | `probabilistic-hyperlattice` |
| `hyperlattices/quantum-measure` | `quantum-measure-hyperlattice` `strong-quantum-measure-hyperlattice` `quantum-measure-lattice` `decoherence-hyperlattice` `strong-decoherence-hyperlattice` `decoherence-lattice` |
| `hyperlattices/ortholattice` | `ortholattice` `orthomodular-lattice` `horizontal-lattice` `pasted-lattice` |
| `hyperlattices/quantum-lattice` | `quantum-lattice` `decoherence-quantum-lattice` |
| `hyperlattices/orthomodular-hyperlattice` | `orthomodular-hyperlattice` |
| `hyperlattices/quantum-hyperlattice` | `quantum-hyperlattice` `decoherence-quantum-hyperlattice` |
| `hyperlattices/projection-hyperlattice` | `projection-structure` `projection-hyperlattice` `projection-lattice` `projection-quantum-hyperlattice` `projection-quantum-lattice` `root-two-quantum-hyperlattice` `root-two-quantum-lattice` `projection` `projection-index` |
| `hyperlattices/linear-map` | `linear-map` `root-two-map` |
| `hyperlattices/root-two` | `root-two-number` `make-root-two-number` |
| `hyperlattices/tensor-train` | `tensor-train` |
| `hyperlattices/flat-basis` | `flat-basis` |

The generic functions, by area:

| Area | Generic functions |
|---|---|
| Carrier | `elements` `cardinality` `element-p` |
| Operations | `join-set` `meet-set` (always lists), `join` `meet` (one element, or `not-single-valued`), `join-sets` `meet-sets` (extended to sets) |
| Axioms | `valid-p` `check-axioms` `axiom-violations` `structure-axioms` `strong-p` `konstantinidou-mittas-p` |
| Order | `leq` `lt` `join-leq` `covers` `bottom` `top` `bounded-p` `principal-ideal` `principal-filter` `longest-chain` `height` `maximum-antichain` `width` |
| Properties | `complements` `complemented-p` `distributive-p` `s-distributive-p` `subhyperlattice-p` `ideal-p` `filter-p` `prime-ideal-p` `congruence-p` |
| Morphisms and products | `homomorphism-p` (`:mode :strong` or `:weak`) `isomorphism` `isomorphic-p` `direct-product` `upset-hyperlattice` |
| Lattice properties | `modular-p` `boolean-p` `uniquely-complemented-p` `pseudocomplement` `pseudocomplemented-p` `heyting-implication` `heyting-p` `regular-p` `regular-elements` `refutation-join` `refutation-lattice` `stone-p` |
| Probabilities | `make-probabilistic-lattice` `make-probabilistic-hyperlattice` `probability` `probabilities` `probability-reading` `probability-valuation-p` `hyper-valuation-p` `height-probability` `l-probabilistic-p` |
| Quantum measures | `make-quantum-measure-hyperlattice` `quantum-measure-p` `quantum-measure` `quantum-measures` `measure-reading` `interference` `make-decoherence-hyperlattice` `decoherence-functional-p` `decoherence` `strongly-positive-p` |
| Ortholattices | `make-ortholattice` `make-orthomodular-lattice` `orthocomplementations` `orthocomplement` `orthogonal-p` `commutes-p` `orthomodular-p` `blocks` |
| Quantum lattices | `make-quantum-lattice` `state-p` `find-state` `estimate-state` `mix-states` `make-decoherence-quantum-lattice` `born-lattice` `conditional-quasiprobability` `representing-density-matrix`, and `probability` `probabilities` `decoherence` `strongly-positive-p` from above |
| Quantum hyperlattices | `make-orthomodular-hyperlattice` `superposition-hyperlattice` `meet-lattice` `make-quantum-hyperlattice` `make-decoherence-quantum-hyperlattice` |
| Projections | `make-projection-hyperlattice` `make-projection-lattice` `projection-onto` `product-vector` `superpose` `projection-rank` `projection-basis` `projection-matrix` `in-join-p` `equal-elements-p` `associativity-witness` `element-key` `write-element` `read-element` |
| States on projections | `make-projection-quantum-hyperlattice` `density-matrix` `state-support` `purity` `equal-states-p` `conditional-state`, and `probability` `decoherence` `conditional-quasiprobability` `mix-states` from above |
| Composites | `tensor-product` `reduced-state` `draw-values` `schmidt-ranks` |
| Linear maps | `make-linear-map` `place-linear-map` `linear-map-terms` `unitary-factor` `transform` `transform-in-turn` `transform-basis` |
| Exact numbers with √2 | `exact-sum` `exact-difference` `exact-product` `exact-quotient` `exact-conjugate` `exact-equal-p` `exact-sign` `exact-less-p` `exact-floor` `exact-float` `exact-rational-part` `exact-root-part` |
| Indexes of projections | `make-projection-index` `index-structure` `store-element` `stored-position` `stored-element` |
| Encodings | `encode-basis` `encode-product` `decode-basis` `factor-dimensions` `basis-size` `cut-sizes` `canonical-form` `basis-equal-p` `append-bases` `combine-basis` `inner-products` `tensor-basis` `split-basis` `write-basis` `read-basis` |
| Display | `print-tables` |

Every operation that needs a join or a meet has its method on `hyperstructure`, and
every one that needs only the order applies to `preordered-set` and `poset` too; the lattice properties and probabilities have
theirs on `lattice`, `make-probabilistic-hyperlattice` and
`hyper-valuation-p` on `hyperlattice` as well, and `probability`,
`probabilities` and `probability-reading` on `probabilistic-hyperlattice`.
The four constructors and predicates of quantum measures and decoherence
functionals have theirs on `hyperlattice`, the readers of a quantum measure
and `interference` on `quantum-measure-hyperlattice`, and `decoherence` and
`strongly-positive-p` on `decoherence-hyperlattice`. Those of ortholattices
and quantum lattices have theirs on `lattice`, `ortholattice`,
`orthomodular-lattice`, `quantum-lattice` and `decoherence-quantum-lattice`,
the first of these that has what the operation needs, and those that depend on
the meet lattice alone also on `orthomodular-hyperlattice`,
`quantum-hyperlattice` and `decoherence-quantum-hyperlattice`. An argument of
no type a generic function applies to signals `type-error`. An operation that lists
every element signals `not-enumerable`, a `type-error` too, on a projection
hyperlattice. The others compute their answer there.
Predicates that can fail return a second value with witnesses.

The order is x ≤ y iff x ∈ x ∧ y. For hyperlattices that means x ∧ y = x,
a partial order. For Morgado hyperlattices it recovers the preorder they were
built from. For a superlattice made with `:ordered nil` it need not be an order at
all, and the chain and antichain functions signal an error there. `join-leq` reads the order
from the join side (y ∈ x ∨ y). On a hyperlattice, x ≤ y always gives
y ∈ x ∨ y by absorption, and the converse is exactly the strong condition.

### Choices the definitions leave open

These follow one reading of the sources, and are flagged so that you can
judge them:

- **Homomorphisms.** `:mode :strong` asks f(x ∨ y) = f(x) ∨ f(y) and the same
  for ∧, with f applied to sets elementwise; `:mode :weak` asks only that the
  left side be contained in the right. Papers name these differently (good
  homomorphism, inclusion homomorphism), so check which one your source means.
- **Congruences.** `congruence-p` asks that related elements give related
  results: x ~ y implies that x ∨ z and y ∨ z meet the same classes, and
  likewise for ∧. For hyperstructures this is a regular relation in Corsini's
  sense; strongly regular relations are not offered.
- **Prime ideals in superlattices.** `prime-ideal-p` asks that x ∧ y meeting
  the ideal forces x or y into it. On hyperlattices ∧ is single-valued, so
  this is the usual condition.
- **Complements in superlattices.** `complements` asks that the unit be in
  x ∨ y and the zero in x ∧ y (membership, not equality).
- **Upset hyperlattices** are strong and satisfy the Konstantinidou–Mittas
  condition, and with two or more elements they are never distributive:
  0 ∧ (0 ∨ 0) = {0} but (0 ∧ 0) ∨ (0 ∧ 0) is the whole carrier.
- **Direct products** use `equal` as the carrier test (`equalp` if either
  factor does), so two factors whose elements differ only under `eq` can
  collapse. Use elements that `equal` tells apart.
- **Example 3 of Soltani Lashkenari and Davvaz (2017)** prints c ∧ b = b,
  which contradicts b ∧ c = a and commutativity;
  `lashkenari-davvaz-hyperlattice` uses a.

## Implementation notes

- **Representation.** A type says which axioms hold, and one slot of a structure holds
  an *encoding*, which keeps the carrier and computes the operations. A finite order is
  kept as two sets of bits for each element, integers whose bits are the
  join-irreducible elements below it and the meet-irreducible ones above it. A meet or
  a join is then a `logand` and one hash lookup, in any finite lattice. The hyperjoins
  with a rule, the upset and the superposition join, are computed from the same bits.
  Any other hyperoperation is kept as its sets, each different set once, with a small
  integer for each pair. A decoherence functional of rank r is kept as r numbers for
  each element and one r × r matrix.
- **Costs.** Building a structure calls your operations N² times. The axioms of a lattice
  are checked through its order, in N² steps on the bits. Checking associativity for
  other types is O(N³) set extensions. Width uses Dilworth's theorem through
  a bipartite matching, so it runs in polynomial time. Isomorphism search is
  backtracking with invariant pruning: exponential in the worst case, but
  fast for hand-sized examples.
- **Equality.** Each structure has a carrier test: `eq`, `eql`, `equal` (the
  default) or `equalp`, given as a symbol or a function. Elements can be any
  objects that test tells apart; duplicates keep their first occurrence.
- **Projections.** A projection is kept as a basis of its range, or
  of the complement when that is smaller, as a tensor train in reduced row
  echelon form at each cut. Order, meet, span and Kirkwood–Dirac values come from
  matrices of inner products as small as the ranks, so their cost depends on the
  ranks and the cuts and not on the dimension.
- **Packages.** One package for each type, one for the generic functions,
  one for the conditions, and `hyperlattices`, which exports them all; no
  global nicknames. Use package-local nicknames
  where your Lisp has them, as in the quick start; on one without them, such
  as CLISP 2.49, write the `hyperlattices:` prefix in full. The test suite
  does that, so that it runs everywhere.

## Not included

"Probabilistic hyperlattice", which 0.1.5 sketched, has no settled definition
in the hyperlattice literature. Since 1.2.0 the library offers it as a
postulate of its own, with the reading of its law left to the user, in
`hyperlattices/probabilistic-hyperlattice`. Probabilistic lattices, which
rest on Narens' published definition, are in
`hyperlattices/probabilistic-lattice` since 1.1.0. Quantum measures and
decoherence functionals, a postulate after Sorkin's quantum measure theory,
are in `hyperlattices/quantum-measure` since 1.3.0, and quantum lattices, a
postulate over orthomodular lattices, in `hyperlattices/quantum-lattice`
since 1.4.0. Quantum hyperlattices, for which no published definition was
found, are a postulate too, in `hyperlattices/quantum-hyperlattice` since
1.5.0. Projection hyperlattices, a postulate built on published theorems, and
the composites of quantum systems are in `hyperlattices/projection-hyperlattice`
since 1.6.0, and linear maps on them in `hyperlattices/linear-map` since 2.1.0. Maps and states
with √2 are there since 2.4.0. The
`generalized-lattice` of this library is wider than what the literature
calls a generalised lattice, which is a `multilattice` here. Gates and circuits are not
included.

## Running the Tests

The tests use [cl-falsify][], which `ql:quickload` fetches with them:

```lisp
(ql:quickload "hyperlattices/test")
(asdf:test-system "hyperlattices")
```

The suite needs more memory than the 1 GB that sbcl.org's SBCL takes unless told
otherwise: start it with `sbcl --dynamic-space-size 4GB`, as CI does.

Each test states the prediction it could falsify and records its seed, so any
failure can be replayed. Property tests compare the library with reference
models written from the definitions on plain lists. The tests of
probabilistic lattices also run the brute-force checks of
[ROADMAP.md](./ROADMAP.md) over every lattice up to 8 elements and every
distributive lattice with up to 6 join-irreducibles, and those of
probabilistic hyperlattices over the upset hyperlattice of every lattice up
to 6 elements and every join hyperlattice on the meet of a lattice up to 4,
those of quantum measures over every lattice up to 8 elements and the
two-time histories of a qubit, and those of quantum lattices and quantum
hyperlattices over every ortholattice up to 12 elements and exact density
matrices of size 2 and 3. Those of projection hyperlattices compare drawn
subspaces, states and composites of up to four factors with matrices written out
in full. Two more suites check the class hierarchy against axioms written without the
library, for every pair of types, and the bits against finite tables, for every function
on every finite type.
Passing results mean the predictions survived the trials run: they are
corroborated, not proven.

Nine tools live in `tests/tools/`: `coverage.lisp` (branch coverage with
sb-cover, report in `./coverage/`), `deliberate-breaks.lisp` (breaks the
library on purpose to show that the tests notice), `hasse-diagrams.lisp`
(writes the Hasse diagrams in `docs/assets/images/hasse/` as SVG),
`class-diagrams.lisp` (writes those of the types, from the classes themselves),
`examples.lisp` (checks every example in `docs/` against the library),
`exports.lisp` (checks that every exported symbol is documented),
`sum-rules.lisp` (prints where Sorkin's second sum rule fails to entail his
third, on every lattice up to 8 elements), `join-readings.lisp` (prints how a
decoherence functional can read a join that is a set) and
`hyperjoin-counts.lisp` (counts the hyperjoins that satisfy the postulate of
quantum hyperlattices on small lattices), and `map-times.lisp` (times whole sequences
of linear maps).
[docs/testing.md](./docs/testing.md) says more.

[cl-falsify]: https://github.com/thephoeron/cl-falsify

## Platform Support

CI runs the test suite on GitHub Actions on seven Lisps on Ubuntu 24.04
(x86-64), each installed from its most recent binary release. A second
workflow runs it with SBCL on macOS and on Windows. Every push to main,
every tag and every pull request starts both, but the tests run only when
Lisp source (`*.lisp`, `*.asd`) or the CI itself (`.github/workflows/`,
`.github/ci/`, `*.ps1`) has changed since the last commit on the branch (or,
for a new branch, on main) whose run passed with the tests of SBCL on Linux
run; otherwise the tests are skipped and every check finishes as passed. A
newer commit on a pull request cancels the run still going for an older one.

| Implementation | Version | Result |
|----------------|---------|--------|
| SBCL | 2.6.11 (sbcl.org binary release) | passes: 278 tests, 15149 trials |
| Clozure CL | 1.14 (binary release) | passes: 278 tests, 15149 trials |
| ECL | 21.2.1 (Ubuntu's package; ECL publishes no Linux binaries) | passes: 278 tests, 15149 trials |
| ABCL | 1.9.2 (abcl.org binary release, on OpenJDK 17.0.21.1) | passes: 278 tests, 15149 trials |
| Clasp | 3.0.1-432-g90f0ff882 (the developers' nightly Ubuntu 24.04 package) | fails 1 of 278 tests in most runs, by its own fractions (see below) |
| CLISP | 2.49.93+ (Ubuntu's package 1:2.49.20210628.gitde01f0f-3.1build3) | passes: 278 tests, 15149 trials |
| CMUCL | 21f (common-lisp.net binary release) | passes: 278 tests, 15149 trials |
| SBCL on macOS | 2.6.11 (Homebrew), macOS 26.7.3, arm64 | passes: 278 tests, 15149 trials |
| SBCL on Windows | 2.6.11 (sbcl.org installer), Windows Server 2025, with CR LF line ends | passes: 278 tests, 15149 trials |
| LispWorks on Windows | 8.1.2 | version 2.2.0 passes: 236 tests, 8298 trials; not in CI, run by the maintainer with `tests/tools/run-tests-lispworks.ps1` |

This Clasp gets some fractions wrong whose numerator or denominator is near 2^61, the end of its
fixnums. In CI it printed `-1152921504606846975/-2305843009213693952`, with a negative denominator.
The test `check-numbers-of-any-size` meets such numbers on purpose, and results of the library with
them can be wrong in Clasp.

SBCL on Linux decides whether a CI run passes, and each of the other Lisps
shows its own pass or fail. macOS and Windows are optional: CI doesn't wait
for them, and gives up on one that has no machine after 6 minutes. On Windows
every text file is checked out with CR LF line ends, and the tests need
cl-falsify 0.1.2 or later, the first version that reads them. GCL is not tested, because Quicklisp does not support it.

Results are from 2026-12-24, from CI on PR 17, and for LispWorks from the run on PR 15.

## References

- F. Marty, "Sur une généralisation de la notion de groupe", 8th Congress of
  Scandinavian Mathematicians, Stockholm (1934): the origin of hyperstructures.
- M. Konstantinidou, J. Mittas, "An introduction to the theory of
  hyperlattices", *Math. Balkanica* 7 (1977) 187–193.
- J. Mittas, M. Konstantinidou, "Sur une nouvelle génération de la notion de
  treillis. Les supertreillis et certaines de leurs propriétés générales",
  *Ann. Sci. Univ. Clermont-Ferrand 2, Math.* 94, fasc. 25 (1989) 61–83.
- S. Rasouli, B. Davvaz, "Lattices derived from hyperlattices", *Comm.
  Algebra* 38 (2010) 2720–2737.
- A. Soltani Lashkenari, B. Davvaz, *An. Şt. Univ. Ovidius Constanţa* 25(2)
  (2017): the four join-hyperlattice axioms, ideals, filters, distributivity.
- N. Kehayopulu, "Correction to the article 'An introduction to the theory of
  hyperlattices'", *Eur. J. Pure Appl. Math.* 12(2) (2019) 252–269.
- J. Jakubík, "On strong superlattices", *Math. Slovaca* 44 (1994) 131–138: the
  superlattice with an order, and strong superlattices.
- M. Benado (1955): multilattices, read through B. B. Koguep Njionou, L. Kwuida and
  C. Lele, "Formal Concepts and Residuation on Multilattices", *Fundamenta
  Informaticae* 188(4) (2023), arXiv:2006.07415v3, Definition 2.
- J. Morgado, *Introdução à Teoria dos Reticulados*: m-hyperlattices.
- G. Grätzer, *General Lattice Theory*, 2nd ed. (2003).
- L. Narens, *Probabilistic Lattices: With Applications to Psychology*,
  Advanced Series on Mathematical Psychology, World Scientific (2015).
- L. Narens, "Topological and Orthomodular Modeling of Context in Behavioral
  Science", *Frontiers in Physics* 5:4 (2017).
- R. D. Sorkin, "Quantum Mechanics as Quantum Measure Theory", *Mod. Phys.
  Lett. A* 9 (1994) 3119–3128, arXiv:gr-qc/9401003: quantum measures and the
  sum rules.
- J. Martin, D. O'Connor, R. D. Sorkin, "The Random Walk in Generalized
  Quantum Theory", *Phys. Rev. D* 71 (2005) 024029, arXiv:gr-qc/0403085:
  strong positivity of a decoherence functional.
- C. J. Isham, "Quantum Logic and the Histories Approach to Quantum Theory",
  *J. Math. Phys.* 35 (1994) 2157–2185, arXiv:gr-qc/9308006: decoherence
  functionals that are additive on orthogonal pairs.
- D. R. M. Arvidsson-Shukur et al., "Properties and applications of the
  Kirkwood–Dirac distribution", *New J. Phys.* 26 (2024) 121201,
  arXiv:2403.18899: the distribution and its conditional form.
- N. Cangiotti, A. Linzi, E. Talotti, "L-mosaics and orthomodular lattices",
  *Ital. J. Pure Appl. Math.* 54 (2025) 39–55, arXiv:2501.14793: the
  superposition join on ortholattices, after T. Nakano, "Rings and partly
  ordered systems", *Math. Z.* 99 (1967) 355–376, which was not read.
- N. Cangiotti, A. Linzi, "Towards a Theory of Quantum Hyperstructures",
  *Quantum Rep.* 8 (2026) 128: the nearest published type to a quantum
  hyperlattice.
- B. D. McKay, N. D. Megill, M. Pavičić, "Algorithms for Greechie Diagrams",
  *Int. J. Theor. Phys.* 39 (2000) 2381–2406, arXiv:quant-ph/0009039: when
  blocks can be pasted into a lattice.
- V. Fiorentino, S. Weigert, "Gleason's Theorem for a Qubit as Part of a
  Composite System", *Phys. Rev. A* 113, 062221, arXiv:2511.15607: a state of a
  qubit that extends to a composite is a density matrix.
- M. Amy, A. N. Glaudell, N. J. Ross, "Number-Theoretic Characterizations of Some
  Restricted Clifford+T Circuits", *Quantum* 4 (2020), arXiv:1908.06076: the
  exact universal gates over the complex rationals.
- OEIS A006966 (lattices) and A006981 (modular lattices), and J. Kohonen,
  "Generating modular lattices of up to 30 elements", arXiv:1708.03750: the
  counts of unlabeled lattices that the enumeration in the tests is checked
  against.

## About this release

Release 1.0.0 was written by Claude (Anthropic's AI model): first drafted in a
claude.ai conversation, then compiled, reviewed against the sources above,
fixed and given its cl-falsify suite, CI and documentation. It was
orchestrated by "the Phoeron" Colin J.E. Lupton, who maintains the library.
Release 1.1.0, the probabilistic lattices, the generic interface and the
organization by type, with their tests and documentation, was likewise
written by Claude and orchestrated by Colin, and so were release 1.2.0, the
probabilistic hyperlattices, release 1.3.0, the quantum measures and
decoherence functionals, release 1.4.0, the ortholattices and quantum
lattices, release 1.5.0, the quantum hyperlattices, release 1.6.0, the
projection hyperlattices and composites, release 2.0.0, the class hierarchy and
the encodings, release 2.1.0, the linear maps, releases 2.2.0 and 2.3.0, their faster ways, and release 2.4.0, the
states with √2.
Releases up to 0.1.5 were written by Colin with GitHub Copilot Chat.

## License

Copyright &copy; 2023--2026, "the Phoeron" Colin J.E. Lupton

Released under the MIT License. See [hyperlattices/LICENSE](./LICENSE) for more
information.
