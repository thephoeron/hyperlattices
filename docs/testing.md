# Testing

The tests are in `tests/`, in the system `hyperlattices/test`, and use
[cl-falsify](https://github.com/thephoeron/cl-falsify). `ql:quickload`
fetches it with them:

```
(ql:quickload "hyperlattices/test")
(asdf:test-system "hyperlattices")
```

or `(cl-falsify:run 'hyperlattices-test:all)` for a report at the REPL.

The suite needs more memory than the 1 GB that sbcl.org's SBCL takes unless told
otherwise: start it with `sbcl --dynamic-space-size 4GB`, as CI does.

Each test states the prediction it could falsify and records its seed, so
that any failure can be replayed. Property tests compare the library with
reference models written from the definitions, on plain lists, without
the library's encodings. A pass means that the predictions survived
the trials run: they are corroborated, not proven.

## Suites

| Suite | Files | What it tests |
| --- | --- | --- |
| `hyperlattices-test:all` | `tests/suite.lisp` | Every test below. |
| `known-answers` | `tests/known-answers.lisp` | Fixed examples, with answers from the literature or worked by hand. |
| `properties` | `tests/properties.lisp` | Claims tested on drawn structures against the reference models. |
| `hardening` | `tests/hardening.lisp` | Malformed input, the conditions and their reports. |
| `generic-interface` | `tests/generic-interface.lisp` | Every exported generic function has a method on `t`; a wrong type signals `type-error` naming the argument and the type; the most specific method runs; `hyperlattices` exports exactly its component packages' symbols. |
| `hyperlattices/poset-test:all` | `tests/poset/` | Preordered sets, posets, generalized lattices and multilattices: known answers, refusals, every relation on 1, 2 or 3 elements, and drawn orders against models on lists of pairs. |
| `hyperlattices/hierarchy-test:all` | `tests/hierarchy/` | The class hierarchy: the axioms of 30 types, counting the readings of a law as types, are written again without the library. For each of the 870 pairs, one class is under the other exactly when the axioms entail, with a counterexample among 15 small structures for each of the 624 pairs that don't. Each constructor takes exactly the structures that satisfy its axioms. |
| `hyperlattices/encodings-test:all` | `tests/encodings/` | The bits against finite tables: every generic function on every finite type gives the same answers and the same errors on both, on lattices, orders and operations that satisfy no law. What each structure keeps, how small a functional is kept, and what every function answers for structures whose elements can't be listed, the projections and the divisibility of the natural numbers. |
| `hyperlattices/probabilistic-lattice-test:all` | `tests/probabilistic-lattice/` | Probabilistic lattices and the lattice properties: known answers, refusals, and the brute-force checks of [ROADMAP.md](https://github.com/thephoeron/hyperlattices/blob/main/ROADMAP.md) over every lattice of up to 8 elements and every distributive lattice of the down-sets of an order of up to 6 points. |
| `hyperlattices/probabilistic-hyperlattice-test:all` | `tests/probabilistic-hyperlattice/` | Probabilistic hyperlattices and the three readings: known answers, refusals, and the brute-force checks of ROADMAP.md over every lattice of up to 8 elements, the upset hyperlattice of every lattice of up to 6, and every join hyperlattice on the meet of a lattice of up to 4. |
| `hyperlattices/quantum-measure-test:all` | `tests/quantum-measure/` | Quantum measures and decoherence functionals: known answers, refusals, and the four brute-force checks of ROADMAP.md, over every lattice of up to 8 elements and the histories of a qubit. |
| `hyperlattices/ortholattice-test:all` | `tests/ortholattice/` | Ortholattices and orthomodular lattices: known answers, refusals, and checks 1, 4 and 5 of milestone 1.4.0, over every ortholattice of up to 12 elements and every lattice of up to 8. |
| `hyperlattices/quantum-lattice-test:all` | `tests/quantum-lattice/` | States and decoherence functionals: known answers, refusals, laws on drawn qubits and counts, and checks 1 to 3 and 6 to 8 of milestone 1.4.0, against exact matrices written without the library's. |
| `hyperlattices/orthomodular-hyperlattice-test:all` | `tests/orthomodular-hyperlattice/` | Orthomodular hyperlattices and the superposition join: known answers, refusals, and checks 2, 3 and 6 of milestone 1.5.0, over every ortholattice of up to 12 elements and every strong hyperjoin on 2², against the postulate written without the library's tables. |
| `hyperlattices/quantum-hyperlattice-test:all` | `tests/quantum-hyperlattice/` | Quantum hyperlattices: known answers, refusals, and checks 1, 2, 4 and 5 of milestone 1.5.0. |
| `hyperlattices/projection-hyperlattice-test:all` | `tests/projection-hyperlattice/` | Projection hyperlattices, tensor trains, flat bases and indexes: known answers, refusals, and the checks of milestone 1.6.0 on drawn subspaces, against echelon forms written on lists without the library's matrices. Linear maps: known answers, refusals, and the checks of milestones 2.1.0 and 2.2.0 on drawn maps, vectors, events and states, against whole matrices multiplied out, and with an encoding that keeps plain lists. The drawn tests take one of both encodings of the library. The checks of milestone 2.3.0: matrices against sums and eliminations on lists, and maps on 12 to 40 qubits, one by one and in turn, against tables of the entries that are not 0. The checks of milestone 2.4.0: numbers, maps and states with √2 against matrices of polynomials in an eighth root of unity, and every exported generic function on a state with √2. |

The run on SBCL 2.6.11 is 278 tests and 15149 trials, in about 45 seconds.
The enumeration of lattices is checked against OEIS A006966 (1, 1, 1, 2,
5, 15, 53, 222 lattices of 1 to 8 elements) and the count of modular ones
against OEIS A006981 and Kohonen's table (1, 1, 1, 2, 4, 8, 16, 34).

The tests that call the library's internal helpers name them through
`hyperlattices/internals`, a package that is not part of the API.

## Tools

Each tool is a script, run from the repository root with
`sbcl --non-interactive --no-userinit --load tests/tools/NAME.lisp`.

| Tool | What it does |
| --- | --- |
| `coverage.lisp` | Branch coverage of the library under its tests, with sb-cover. The report goes to `./coverage/`. On SBCL 2.6.11 it counts 1782 branches, and 1776 are covered. Four of the others are on an `nconc` in a `loop`, over lists that are never empty here (one in `src/preordered-set.lisp`, two in `src/quantum-measure.lisp`, one in `src/quantum-lattice/quantum-lattice.lisp`). One is on a `typep` in `src/finite-hyperstructure/structure.lisp` that the tests see return both true and false. The last, in `src/projection-hyperlattice/root-two-states.lisp`, is for an improper list in the place of a vector, which is a `type-error` for every kind of state and has no test. |
| `deliberate-breaks.lisp` | Shows that the tests can fail: it redefines part of the library wrongly, as a method or a function, runs the tests aimed at it, then takes the added methods off and reloads the source. It has 211 breaks, all caught, and no test fails after the restore. Set `BREAKS_PART` to `1/4`, `2/4` and so on to run it in parts at the same time. |
| `hasse-diagrams.lisp` | Writes the Hasse diagrams in `docs/assets/images/hasse/` as SVG, from the library's own covering relation. |
| `class-diagrams.lisp` | Writes the Hasse diagrams of the types in the same place, from the classes themselves. It stops when a type has no place in the diagram or a line crosses a box. |
| `examples.lisp` | Runs every example in `docs/`, each page in a fresh SBCL, and compares each result with the one on the page. |
| `sum-rules.lisp` | Prints check 2 of milestone 1.3.0: on every lattice of up to 8 elements, whether Sorkin's second sum rule entails his third, by exact linear algebra, with a witness for every lattice where it does not. The suite `hyperlattices/quantum-measure-test:all` checks the same search. |
| `join-readings.lisp` | Prints the search at the end of milestone 1.4.0: on small orthomodular hyperlattices, whether a decoherence functional can tell apart two elements of one join, under three readings of a join that is a set. No test repeats it. |
| `hyperjoin-counts.lisp` | Prints check 6 of milestone 1.5.0: the ways to join the orthogonal pairs of 2², MO₂, MO₃, 2³ and O₆ in a strong hyperlattice, with and without the last condition of the postulate, in about 35 seconds. The suite `hyperlattices/orthomodular-hyperlattice-test:all` checks the small ones. |
| `map-times.lisp` | Prints how long nine sequences of linear maps take, with a new map for each step, with each kind of map made once and placed, with all maps ready, and in one call of `transform-in-turn`, and a number for the final state that has to be the same in every version. |
| `exports.lisp` | Checks that every exported symbol is named on its package's page, that every generic function has a heading on the page of the type it is documented with, and that `hyperlattices` exports exactly the symbols of its component packages. |

`examples.lisp` and `exports.lisp` run on SBCL; continuous integration
doesn't run them.

## Continuous integration

GitHub Actions starts two workflows for every push to main, every tag,
every commit on a pull request and every run started by hand: `ci.yml`,
which decides, and `other-systems.yml`, which is optional. The first job
of each, `changes` (`.github/ci/changes.sh`), decides whether the tests run:
they run when Lisp source (`*.lisp`, `*.asd`) or the CI itself
(`.github/workflows/`, `.github/ci/`, `*.ps1`) has changed since the
last commit on the branch whose run of `ci.yml` passed with the tests of
SBCL run, and when there is no such commit or it can't tell. A new
branch has no such commit of its own, so it is compared with the last
one on main. Otherwise
the macOS and Windows jobs are skipped and each Linux job skips its
steps, and every check finishes as passed. A newer commit on a pull
request cancels the runs still going for an older one.

`ci.yml` runs the tests on Ubuntu 24.04 on seven Lisps: SBCL,
Clozure CL, ECL, ABCL, Clasp, CLISP and CMUCL, each installed from its
most recent binary release. SBCL decides whether a run passes; each of the
other six shows its own pass or fail. The README lists the versions and the
latest results. The time limit is 10 minutes for SBCL and 20 for the others.

SBCL gets 4 GB of memory on Linux and Windows, in place of the 1 GB that it starts with. `gcd` in
SBCL 2.6.11 needs 0.5 GB for a few pairs of large integers, such as

```lisp
(gcd 766247770432944429511480512521383558305939069251616766
     1532495540865888859355268023988996076767379371325390860)
```

where it shifts a number by 2^31 bits on its way. The result is right, and the memory is free again
afterwards. Tests with numbers near the limits of machine words meet such a pair in some runs.

`other-systems.yml` runs them with SBCL on macOS, from Homebrew, and with
SBCL 2.6.11 on Windows, from sbcl.org's installer, within 5 and 8 minutes.
Nothing waits for these two. A time limit counts only once a job has a
machine, and GitHub may have no Mac free, so the job `limit on the wait`
cancels the run when a machine is still missing after 6 minutes. The job
without a machine then reads as cancelled, and a result that the other
system has stays. The next commit is not tested again for that alone.

The Windows job checks out every text file with CR LF line ends, shows
how many of the `.lisp` and `.asd` files have them, and fails unless
all do, so the tests run on source with Windows line ends. It also runs
`tests/tools/run-tests-lispworks.ps1` with SBCL, in both Windows
PowerShell and PowerShell 7, and once with a Lisp that is not there, to
check that the runner passes and fails as it should.

The tests don't depend on line endings: none reads a file, and the
examples and reports they compare are made in memory. The source reads
the same with CR LF: no `FORMAT` string in the library or its tools
ends a line with `~`, since a CR before the line end would follow the
tilde.

## LispWorks on Windows

CI has no LispWorks. To run the tests with LispWorks 8.1 on Windows, put
Quicklisp in `quicklisp\` in the folder that LispWorks's
`user-homedir-pathname` names, and cl-falsify in
`quicklisp\local-projects\`. Then, from the top of the checkout:

```
powershell -NoProfile -ExecutionPolicy Bypass -File tests/tools/run-tests-lispworks.ps1
```

It starts `lw81.exe` from the PATH on `.github/ci/run-tests.lisp`, shows
what LispWorks printed, and ends with `LISPWORKS-TESTS-PASSED` and status
0, or `LISPWORKS-TESTS-FAILED` and status 1. `-Program` names another
LispWorks executable, and `-Lisp sbcl` runs the same check with SBCL.
