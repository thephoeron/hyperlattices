# HYPERLATTICES documentation

These pages document version 2.4.0. HYPERLATTICES builds posets, multilattices,
lattices, join hyperlattices, superlattices, Morgado hyperlattices, probabilistic
lattices, probabilistic hyperlattices, quantum measures, ortholattices,
quantum lattices and quantum hyperlattices from tables or from functions,
checks every axiom when it builds one, and reports the elements that break
an axiom when one fails. It also computes with all projections on a
finite-dimensional complex space, with their quantum states, and with the
composites of such systems, and applies linear maps to them. It is portable ANSI
Common Lisp with no dependencies.

The library is organized by algebraic data type. Each type has a class and
a package of its own. One type is under another exactly when its axioms entail the
other's, for operations that mean the same, and how the elements are kept is no part
of a type. Every operation on the types is a generic function in one package,
`hyperlattices/generic-interface`. Each type package specializes those generic functions on its class, so that a call
runs the method of the most specific class its arguments share. The
top-level package `hyperlattices` exports every symbol the others export,
so code that uses the library needs only that one.

| Page | Package | Contents |
| --- | --- | --- |
| [The generic interface](generic-interface.md) | `hyperlattices/generic-interface` | Every generic function, with the classes it has methods for. |
| [Conditions](conditions.md) | `hyperlattices/conditions` | The errors the library signals, and their readers. |
| [Hyperstructures](hyperstructure.md) | `hyperlattices/hyperstructure` | The class of every type with a join and a meet, the hierarchy, and how a structure is kept. |
| [Finite hyperstructures](finite-hyperstructure.md) | `hyperlattices/finite-hyperstructure` | Those whose elements can be listed, with every function that applies to all types, and the named axioms. |
| [Preordered sets](preordered-set.md) | `hyperlattices/preordered-set` | A reflexive and transitive relation, with no join or meet. |
| [Posets](poset.md) | `hyperlattices/poset` | A partial order, with no join or meet. |
| [Generalized lattices](generalized-lattice.md) | `hyperlattices/generalized-lattice` | A partial order that a join and a meet, both multi-valued, agree with. |
| [Multilattices](multilattice.md) | `hyperlattices/multilattice` | A poset with its minimal upper and maximal lower bounds. |
| [Superlattices](superlattice.md) | `hyperlattices/superlattice` | Both operations multi-valued and associative. |
| [Ordered superlattices](ordered-superlattice.md) | `hyperlattices/ordered-superlattice` | Superlattices whose operations give one partial order, as in the literature. |
| [Hyperlattices](hyperlattice.md) | `hyperlattices/hyperlattice` | Join hyperlattices: a multi-valued join and a single-valued meet. |
| [Strong hyperlattices](strong-hyperlattice.md) | `hyperlattices/strong-hyperlattice` | Hyperlattices whose join agrees with their order, the default. |
| [Lattices](lattice.md) | `hyperlattices/lattice` | Ordinary lattices, the example lattices, and the properties of lattices: modularity, complements, pseudocomplements, Heyting implication and the refutation lattice. |
| [Morgado hyperlattices](m-hyperlattice.md) | `hyperlattices/m-hyperlattice` | Hyperlattices built from a preorder. |
| [Probabilistic hyperlattices](probabilistic-hyperlattice.md) | `hyperlattices/probabilistic-hyperlattice` | Bounded hyperlattices with a probability, under one of three readings of the valuation law. |
| [Probabilistic lattices](probabilistic-lattice.md) | `hyperlattices/probabilistic-lattice` | Lattices with an L-probability function in the sense of Narens. |
| [Quantum measures](quantum-measure.md) | `hyperlattices/quantum-measure` | Bounded hyperlattices with a quantum measure in the sense of Sorkin, and decoherence functionals. |
| [Ortholattices](ortholattice.md) | `hyperlattices/ortholattice` | Lattices with an orthocomplement, orthomodular lattices, their blocks, and pasting them together. |
| [Quantum lattices](quantum-lattice.md) | `hyperlattices/quantum-lattice` | Orthomodular lattices with a state, estimated from samples or given by a density matrix, and with a decoherence functional and its conditional form. |
| [Orthomodular hyperlattices](orthomodular-hyperlattice.md) | `hyperlattices/orthomodular-hyperlattice` | Strong hyperlattices whose meet gives an orthomodular lattice, and the superposition join. |
| [Quantum hyperlattices](quantum-hyperlattice.md) | `hyperlattices/quantum-hyperlattice` | Orthomodular hyperlattices with a state or a decoherence functional. |
| [Projection hyperlattices](projection-hyperlattice.md) | `hyperlattices/projection-hyperlattice` | All projections on a complex space, computed when asked for, with or without a density matrix, composites of such systems, and an index that stores some projections. |
| [Linear maps](linear-map.md) | `hyperlattices/linear-map` | Linear maps of a tensor product of spaces, applied to projections and states, and the ones that keep every operation. |
| [Exact numbers with √2](root-two.md) | `hyperlattices/root-two` | The numbers *p* + *q*√2, and exact functions on them, for maps such as the gate T and the states that they make. |
| [Tensor trains](tensor-train.md) | `hyperlattices/tensor-train` | The encoding that keeps a projection, and what another encoding has to supply. |
| [Flat bases](flat-basis.md) | `hyperlattices/flat-basis` | Another encoding, with every entry of a vector, for deep circuits on few qubits. |

[Experiments](experiments.md) has things to try at the REPL, and
[Testing](testing.md) says how the library is tested and what the tools in
`tests/tools/` do.

The classes follow the inclusion of the structures they model. A line leads from each
type up to those it is a special case of:

![Hasse diagram of every type of the library, the more general ones higher](assets/images/hasse/types.svg)

[Hyperstructures](hyperstructure.md) says how the order of the types was derived.
Seven more classes stand on their own: `projection`, the elements of the projection
types, `projection-index`, a growing set of them, `tensor-train` and `flat-basis`, which keep
their bases, `linear-map` and `root-two-map`, which act on them, and `root-two-number`.

## Loading

From [Quicklisp](https://www.quicklisp.org/beta/), or for the latest version
from [Ultralisp](https://ultralisp.org/) or a checkout in
`~/quicklisp/local-projects/`:

```
(ql:quickload "hyperlattices")
```

[Testing](testing.md) says how to run the tests.

## Quick start

The examples on these pages are run in a package that uses
`common-lisp` and `hyperlattices`:

```
(defpackage #:demo (:use #:common-lisp #:hyperlattices))
(in-package #:demo)
```

The package `hyperlattices` defines no global nicknames. Where your Lisp
has package-local nicknames, `(:local-nicknames (#:hl #:hyperlattices))`
gives a short prefix instead.

A lattice from a partial order, and a few of its properties:

```lisp
(defparameter *n5* (pentagon-lattice))
(elements *n5*)                    ; => (:BOTTOM :A :B :C :TOP)
(join *n5* :a :c)                  ; => :TOP
(meet *n5* :b :c)                  ; => :BOTTOM
(leq *n5* :a :b)                   ; => T
(distributive-p *n5*)              ; => NIL, (:B :A :C)
(modular-p *n5*)                   ; => NIL, (:A :C :B)
```

A poset, which needs no join or meet, and the multilattice of the same order, whose
join is the set of the nearest upper bounds:

```lisp
(defun crown-leq (x y)
  (or (eql x y) (eql x 0) (eql y 1) (and (member x '(a b)) (member y '(c d)) t)))
(width (make-poset '(0 a b c d 1) #'crown-leq))            ; => 2
(join-set (make-multilattice '(0 a b c d 1) #'crown-leq) 'a 'b)  ; => (C D)
```

A hyperlattice, whose join may be a set of elements:

```lisp
(defparameter *h* (lashkenari-davvaz-hyperlattice))
(join-set *h* :b :c)               ; => (:A :B :C)
(join *h* :b :c)
;; signals NOT-SINGLE-VALUED: The join of :B and :C is (:A :B :C), not a single element; use JOIN-SET for the full result.
(valid-p *h*)                      ; => T
(strong-p *h*)                     ; => NIL
```

Your own structures: a function, or a table, for each operation. The
constructor checks every axiom of the type.

```lisp
(join-set (make-hyperlattice '(0 1 2)
                             (lambda (a b) (loop for x from (max a b) to 2 collect x))
                             #'min)
          0 1)
;; => (1 2)
(make-lattice '(0 1 2) #'max #'max)
;; signals AXIOM-VIOLATION: Axiom :ABSORPTION (x is in x meet (x join y) and in x join (x meet y)) fails for 0, 1.
```

Every operation is a generic function, specialized on the most specific
class:

```lisp
(class-of (direct-product (chain-lattice 2) (lashkenari-davvaz-hyperlattice)))
;; => #<STANDARD-CLASS HYPERLATTICES/HYPERLATTICE:HYPERLATTICE>
(handler-case (modular-p (lashkenari-davvaz-hyperlattice))
  (type-error (c) (type-error-expected-type c)))
;; => LATTICE
```

A probabilistic lattice:

```lisp
(probabilities (height-probability (diamond-lattice)))
;; => ((:BOTTOM . 0) (:A . 1/2) (:B . 1/2) (:C . 1/2) (:TOP . 1))
(l-probabilistic-p *n5*)           ; => NIL, (:A :C :B)
```

A quantum measure, which need not be monotone:

```lisp
(quantum-measures (make-quantum-measure-hyperlattice (boolean-lattice 2)
                                                     '((0 . 0) (1 . 4) (2 . 1) (3 . 1))))
;; => ((0 . 0) (1 . 4) (2 . 1) (3 . 1))
(quantum-measure-p (diamond-lattice)
                   '((:bottom . 0) (:a . 1/2) (:b . 1/2) (:c . 1/2) (:top . 1)))
;; => NIL, (:THIRD-SUM-RULE :A :B :C)
```

A quantum hyperlattice, in which the join of two outcomes of one measurement
holds their superpositions, the outcomes of the other:

```lisp
(defparameter *q*
  (make-quantum-hyperlattice
   (superposition-hyperlattice (horizontal-lattice 2))
   '((:bottom . 0) (1 . 9/10) (-1 . 1/10) (2 . 1/2) (-2 . 1/2) (:top . 1))))
(join-set *q* 1 -1)                ; => (2 -2 :TOP)
(mapcar (lambda (z) (probability *q* z)) (join-set *q* 1 -1))  ; => (1/2 1/2 1)
```

A projection hyperlattice, which holds every projection of a qubit and computes
what it is asked:

```lisp
(defparameter *p* (make-projection-hyperlattice 2))
(defun ray (a b) (projection-onto *p* (list (list a b))))
(in-join-p *p* (ray 3 #C(0 4)) (ray 1 0) (ray 0 1))  ; => T
(projection-matrix (ray 3 #C(0 4)))  ; => #2A((9/25 #C(0 -12/25)) (#C(0 12/25) 16/25))
```

Two qubits in a Bell state: each alone is in no pure state, and together they
are.

```lisp
(defparameter *bell*
  (make-projection-quantum-hyperlattice (tensor-product *p* *p*) '((1 1 0 0 1))))
(probability *bell* (tensor-product (ray 1 0) (ray 0 1)))  ; => 0
(list (purity *bell*) (purity (reduced-state *bell* '(0))))  ; => (1 1/2)
```

---

The Hyperlattice project logo generated with [Midjourney](https://www.midjourney.com) 5.1

Copyright &copy; 2023--2026, ["the Phoeron" Colin J.E. Lupton](https://thephoeron.github.io/). Released under the MIT License.

Back to [//thephoeron.github.io](https://thephoeron.github.io)
