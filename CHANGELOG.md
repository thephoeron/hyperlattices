# Changelog

All notable changes to HYPERLATTICES are listed here. The format follows
[Keep a Changelog](https://keepachangelog.com/en/1.1.0/), and the project uses
[Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [1.0.1] - UNRELEASED

### Added

- [ROADMAP.md](ROADMAP.md): planned probabilistic lattices, probabilistic
  hyperlattices, complex-valued probabilities, quantum lattices and quantum
  hyperlattices, each with its postulates and brute-force checks, and
  background on the quantum metamachines of the original Blackfire
  architecture. The README's "Not included" section links to it. No code
  changes.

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
