# HYPERLATTICES

[![Quicklisp](https://quickdocs.org/badge/hyperlattices.svg)](https://quickdocs.org/hyperlattices/)
[![CI](https://github.com/thephoeron/hyperlattices/actions/workflows/ci.yml/badge.svg)](https://github.com/thephoeron/hyperlattices/actions/workflows/ci.yml)
[![MIT License](https://img.shields.io/badge/license-MIT-blue.svg)](./LICENSE)

Finite lattices, hyperlattices, superlattices and Morgado hyperlattices for
Common Lisp, following the axioms of the published literature. Portable ANSI
Common Lisp with no dependencies.

Version 1.0.0 is a rewrite, and its API is meant to be the stable one. It
replaces every class and function of 0.1.5; [CHANGELOG.md](./CHANGELOG.md)
lists what was removed and what replaces it.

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

A **superlattice** makes the meet set-valued as well. This library stores each
structure as finite tables and, by default, checks every law when you build
one, reporting the elements that break a law if one fails.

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
this library does so: `konstantinidou-mittas-p` checks it, and
`:konstantinidou-mittas` can be required at construction. Rasouli and Davvaz
(2010) call a hyperlattice **strong** when y ∈ x ∨ y implies x ∧ y = x.
Whenever ∨ and ∧ are commutative the two conditions are the same one with x
and y renamed, so on every valid structure `strong-p` and
`konstantinidou-mittas-p` agree; both names are kept because the literature
uses both.

A **superlattice** (Mittas and Konstantinidou, 1989) makes ∧ multi-valued as
well, with idempotence and absorption read as membership. A **Morgado
hyperlattice** (m-hyperlattice) starts from a preorder and takes x ∨ y as the
set of least upper bounds of {x, y} and x ∧ y as the set of greatest lower
bounds, both required to be non-empty.

Every lattice is a hyperlattice whose joins are singletons, and every
hyperlattice is a superlattice. The classes follow that inclusion: `lattice` ⊂
`hyperlattice` ⊂ `superlattice`, with `m-hyperlattice` beside them.

## Quick start

```lisp
(asdf:load-system "hyperlattices")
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
(hl:axiom-violations *h* :axioms '(:konstantinidou-mittas))
;; => ((:KONSTANTINIDOU-MITTAS :B :C))
(hl:print-tables *h*)

;; Your own hyperlattice: JOIN returns a list, MEET an element
(hl:make-hyperlattice '(0 1 2)
                      (lambda (a b) (loop for x from (max a b) to 2 collect x))
                      #'min)
;; Constructors check every axiom and signal AXIOM-VIOLATION with witnesses.

;; The standard hyperlattice on a lattice: a join b = everything above a ∨ b
(hl:upset-hyperlattice (hl:boolean-lattice 2))
```

## Probabilistic lattices

The system `hyperlattices/probability` adds probabilistic lattices in the
sense of Narens, in a package of its own, and leaves the core system and its
API unchanged. A *probabilistic lattice* is a finite lattice with an
L-probability function (Narens 2015, Def. 4.8): a map P into the rationals
with P(0) = 0, P(1) = 1, x < y ⇒ P(x) < P(y), and the valuation law
P(x ∨ y) + P(x ∧ y) = P(x) + P(y). Every axiom is checked exactly, with
witnesses, as in the core.

| N₅: not modular, so no L-probability | M₃: modular, so the height probability (atoms 1/2) | 2³: Boolean, uniquely complemented |
|:-:|:-:|:-:|
| ![Hasse diagram of the pentagon lattice N5](./docs/assets/images/hasse/n5.svg) | ![Hasse diagram of the diamond lattice M3](./docs/assets/images/hasse/m3.svg) | ![Hasse diagram of the Boolean lattice of subsets of {a, b, c}](./docs/assets/images/hasse/b3.svg) |

```lisp
(asdf:load-system "hyperlattices/probability")
(defpackage #:demo (:use #:cl)
  (:local-nicknames (#:hl #:hyperlattices) (#:hp #:hyperlattices/probability)))
(in-package #:demo)

;; A finite lattice with at least two elements carries an L-probability
;; exactly when it is modular (Narens, Thm. 4.11, and Birkhoff's height
;; function for the converse).
(hp:l-probabilistic-p (hl:pentagon-lattice))   ; => NIL, (:A :C :B)
(hp:probabilities (hp:height-probability (hl:diamond-lattice)))
;; => ((:BOTTOM . 0) (:A . 1/2) (:B . 1/2) (:C . 1/2) (:TOP . 1))

;; Your own probabilities: a function of an element, or an alist
(hp:make-probabilistic-lattice (hl:boolean-lattice 2)
                               (lambda (x) (case x (0 0) (1 1/3) (2 2/3) (3 1))))

;; A weight of 0 on an atom gives a probability valuation in the sense of
;; Narens (2017), but not an L-probability, which must be strictly monotone.
(hp:probability-valuation-p (hl:boolean-lattice 2) '((0 . 0) (1 . 0) (2 . 1) (3 . 1)))
;; => T
(hp:make-probabilistic-lattice (hl:boolean-lattice 2) '((0 . 0) (1 . 0) (2 . 1) (3 . 1)))
;; signals AXIOM-VIOLATION: Axiom :PROBABILITY-STRICTLY-MONOTONE
;; (x < y implies P(x) < P(y)) fails for 0, 1.

;; Pseudocomplements and the refutation lattice (Narens, §§3.4-3.5)
(mapcar (lambda (x) (hp:pseudocomplement (hl:pentagon-lattice) x))
        (hl:elements (hl:pentagon-lattice)))   ; => (:TOP :C :C :B :BOTTOM)
(hp:regular-elements (hl:pentagon-lattice))     ; => (:BOTTOM :B :C :TOP)
```

| Area | Functions |
|---|---|
| Probabilistic lattices | `probabilistic-lattice` `make-probabilistic-lattice` `probability` `probabilities` `probability-valuation-p` `height-probability` `l-probabilistic-p` |
| Lattice properties | `modular-p` `boolean-p` `uniquely-complemented-p` `pseudocomplement` `pseudocomplemented-p` `heyting-implication` `heyting-p` `regular-p` `regular-elements` `refutation-join` `refutation-lattice` `stone-p` |

Two points differ from Narens. Probabilities are rationals rather than values
in a nonstandard extension of [0, 1]; for finite lattices nothing is lost,
since the normalized height function of a finite modular lattice is a
rational L-probability. And a one-element lattice, though modular, has no
L-probability, because there 0 = 1. [ROADMAP.md](./ROADMAP.md) has the
definitions and results from the book, and the brute-force checks that the
test suite runs.

## API

The full reference, generated from the docstrings, is in
[docs/api.md](./docs/api.md).

| Area | Functions |
|---|---|
| Construction | `make-lattice` `make-hyperlattice` `make-superlattice` `make-m-hyperlattice` `lattice-from-order` `upset-hyperlattice` `direct-product` `operation-from-table` |
| Examples | `chain-lattice` `boolean-lattice` `diamond-lattice` `pentagon-lattice` `lashkenari-davvaz-hyperlattice` |
| Carrier | `elements` `cardinality` `element-p` |
| Operations | `join-set` `meet-set` (always lists), `join` `meet` (one element, or `not-single-valued`), `join-sets` `meet-sets` (extended to sets) |
| Axioms | `valid-p` `check-axioms` `axiom-violations` `structure-axioms` `axiom-description` `strong-p` `konstantinidou-mittas-p` |
| Order | `leq` `lt` `join-leq` `covers` `bottom` `top` `bounded-p` `principal-ideal` `principal-filter` `longest-chain` `height` `maximum-antichain` `width` |
| Properties | `complements` `complemented-p` `distributive-p` `s-distributive-p` `subhyperlattice-p` `ideal-p` `filter-p` `prime-ideal-p` `congruence-p` |
| Morphisms | `homomorphism-p` (`:mode :strong` or `:weak`) `isomorphism` `isomorphic-p` |
| Display | `print-tables` |
| Conditions | `hyperlattice-error` `axiom-violation` `not-an-element` `not-single-valued` and their readers |

Predicates that can fail return a second value with witnesses.

The order is x ≤ y iff x ∈ x ∧ y. For hyperlattices that means x ∧ y = x,
a partial order. For Morgado hyperlattices it recovers the preorder they were
built from. For a general superlattice it need not be a partial order, and the
chain and antichain functions assume that it is. `join-leq` reads the order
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

- **Representation.** The carrier is a simple vector. Both operations are N×N
  tables of *bitsets*: integers whose bit i means "element i is in the
  result". Union is `logior`, a subset test is one `logandc2`, and for
  carriers smaller than the fixnum width every set operation is a fixnum
  operation.
- **Costs.** Building a structure calls your operations N² times. Checking
  associativity is O(N³) set extensions. Width uses Dilworth's theorem through
  a bipartite matching, so it runs in polynomial time. Isomorphism search is
  backtracking with invariant pruning: exponential in the worst case, but
  fast for hand-sized examples.
- **Equality.** Each structure has a carrier test: `eq`, `eql`, `equal` (the
  default) or `equalp`, given as a symbol or a function. Elements can be any
  objects that test tells apart; duplicates keep their first occurrence.
- **Packages.** One package per system (`hyperlattices`, and
  `hyperlattices/probability` for the probabilistic types), no global
  nicknames. Use package-local nicknames
  where your Lisp has them, as in the quick start; on one without them, such
  as CLISP 2.49, write the `hyperlattices:` prefix in full. The test suite
  does that, so that it runs everywhere.

## Not included

"Probabilistic hyperlattice", which 0.1.5 sketched, has no settled definition
in the hyperlattice literature, so the library leaves it out rather than
guess. [ROADMAP.md](./ROADMAP.md) plans it as a postulate for 1.2.0, with
complex-valued probabilities, quantum lattices and quantum hyperlattices
after it. Probabilistic lattices, which rest on Narens' published definition,
are in `hyperlattices/probability` since 1.1.0.

## Running the Tests

The tests use [cl-falsify][], which is not in Quicklisp yet: clone it into
`~/quicklisp/local-projects/` first. Then:

```lisp
(ql:quickload (list "hyperlattices/test" "hyperlattices/probability/test"))
(asdf:test-system "hyperlattices")
(asdf:test-system "hyperlattices/probability")
```

Each test states the prediction it could falsify and records its seed, so any
failure can be replayed. Property tests compare the library with reference
models written from the definitions on plain lists. The suite of
`hyperlattices/probability` also runs the brute-force checks of
[ROADMAP.md](./ROADMAP.md) over every lattice up to 8 elements and every
distributive lattice with up to 6 join-irreducibles. Passing results mean the
predictions survived the trials run: they are corroborated, not proven.

Five tools live in `t/tools/`: `coverage.lisp` (branch coverage of both
systems with sb-cover, report in `./coverage/`), `deliberate-breaks.lisp` and
`probability-breaks.lisp` (break each system on purpose to show that the
tests notice), `api-reference.lisp` (writes `docs/api.md`) and
`hasse-diagrams.lisp` (writes the Hasse diagrams in
`docs/assets/images/hasse/` as SVG).

[cl-falsify]: https://github.com/thephoeron/cl-falsify

## Platform Support

CI runs the test suite on GitHub Actions for every push and pull request that
changes Lisp code, a system definition or the CI itself, on Ubuntu 24.04
(x86-64), with each Lisp installed from its most recent binary release:

| Implementation | Version | Result |
|----------------|---------|--------|
| SBCL | 2.6.11 (sbcl.org binary release) | passes: core 46 tests, 3771 trials; probability 19 tests, 168 trials |
| Clozure CL | 1.14 (binary release) | passes: core 46 tests, 3771 trials; probability 19 tests, 168 trials |
| ECL | 21.2.1 (Ubuntu's package; ECL publishes no Linux binaries) | passes: core 46 tests, 3771 trials; probability 19 tests, 168 trials |
| ABCL | 1.9.2 (abcl.org binary release, on OpenJDK 17.0.21.1) | passes: core 46 tests, 3771 trials; probability 19 tests, 168 trials |
| Clasp | 3.0.1-432-g90f0ff882 (the developers' nightly Ubuntu 24.04 package) | passes: core 46 tests, 3771 trials; probability 19 tests, 168 trials |
| CLISP | 2.49.93+ (Ubuntu's package 1:2.49.20210628.gitde01f0f-3.1build3) | passes: core 46 tests, 3771 trials; probability 19 tests, 168 trials |
| CMUCL | 21f (common-lisp.net binary release) | passes: core 46 tests, 3771 trials; probability 19 tests, 168 trials |

Only SBCL's result decides whether a CI run passes; each of the others shows
its own pass or fail. GCL is not tested, because Quicklisp does not support it.

Results are from the CI run on 2026-12-20, on PR 5.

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
- J. Morgado, *Introdução à Teoria dos Reticulados*: m-hyperlattices.
- G. Grätzer, *General Lattice Theory*, 2nd ed. (2003).
- L. Narens, *Probabilistic Lattices: With Applications to Psychology*,
  Advanced Series on Mathematical Psychology, World Scientific (2015).
- L. Narens, "Topological and Orthomodular Modeling of Context in Behavioral
  Science", *Frontiers in Physics* 5:4 (2017).
- OEIS A006966 (lattices) and A006981 (modular lattices), and J. Kohonen,
  "Generating modular lattices of up to 30 elements", arXiv:1708.03750: the
  counts of unlabeled lattices that the enumeration in the tests is checked
  against.

## About this release

Release 1.0.0 was written by Claude (Anthropic's AI model): first drafted in a
claude.ai conversation, then compiled, reviewed against the sources above,
fixed and given its cl-falsify suite, CI and documentation. It was
orchestrated by "the Phoeron" Colin J.E. Lupton, who maintains the library.
Release 1.1.0, the system `hyperlattices/probability` with its tests and
documentation, was likewise written by Claude and orchestrated by Colin.
Releases up to 0.1.5 were written by Colin with GitHub Copilot Chat.

## License

Copyright &copy; 2023--2026, "the Phoeron" Colin J.E. Lupton

Released under the MIT License. See [hyperlattices/LICENSE](./LICENSE) for more
information.
