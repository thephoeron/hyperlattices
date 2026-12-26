# Quantum hyperlattices

Package: `hyperlattices/quantum-hyperlattice`, also exported from
`hyperlattices`.

A **quantum hyperlattice** is an
[orthomodular hyperlattice](orthomodular-hyperlattice.md) with a **state** of
the lattice L of its meet: a map *s* into the rationals with *s*(0) = 0,
*s*(1) = 1, *s* ≥ 0 and *s*(*x* ⊔ *y*) = *s*(*x*) + *s*(*y*) whenever
*x* ⊥ *y*, for the join ⊔ of L. It may also carry a **decoherence functional**
D of L, as a [quantum lattice](quantum-lattice.md) may, with
*s*(*x*) = D(*x*, *x*). This is the postulate of milestone 1.5.0 of
[ROADMAP.md](https://github.com/thephoeron/hyperlattices/blob/main/ROADMAP.md),
not a published definition.

**What the hyperjoin adds, and what it doesn't.** *s* and D are read at
*x* ⊔ *y*, which the postulate puts in *x* ∨ *y*. So the states and the
functionals of a quantum hyperlattice are exactly those of L, and the other
elements of a join put no condition on them. The hyperjoin adds a record of
which events belong together. On the superposition join, that record says
which events are superpositions of the outcomes of a measurement:

![Hasse diagram of MO2 with the superposition join of a and a' marked and the probabilities of a qubit: 9/10 and 1/10 for a and a', 1/2 for b and b'](assets/images/hasse/mo2-superposition-qubit.svg)

Here *a* and *a*⊥ are the outcomes of a qubit along *z* and *b* and *b*⊥ those
along *x*. *a* ∨ *a*⊥ holds *b*, whose probability 1/2 is neither at least
*s*(*a*) + *s*(*a*⊥) = 1 nor equal to it. A law that asked for either would
forbid this state.

Every quantum lattice is a quantum hyperlattice with a single-valued join:

```
orthomodular-hyperlattice
├── orthomodular-lattice
│   └── quantum-lattice
│       └── decoherence-quantum-lattice
└── quantum-hyperlattice
    ├── quantum-lattice
    └── decoherence-quantum-hyperlattice
        ├── decoherence-quantum-lattice
        ├── projection-quantum-hyperlattice
        └── root-two-quantum-hyperlattice
```

## The classes

### `quantum-hyperlattice`

An orthomodular hyperlattice with a state. It adds the axioms
`:state-normalized`, `:state-non-negative` and `:state-additive` (see
[the axioms](finite-hyperstructure.md#axioms)), asked of L.

### `decoherence-quantum-hyperlattice`

A quantum hyperlattice whose state is the diagonal of a decoherence functional
of L. It adds `:decoherence-hermitian`, `:decoherence-orthogonal-zero`,
`:decoherence-orthogonal-additive` and `:decoherence-strongly-positive`.

## Making them

`upset-hyperlattice` and `superposition-hyperlattice`, on
[the page before](orthomodular-hyperlattice.md), make a quantum hyperlattice
from a quantum lattice and keep its state or its functional. A qubit with
Bloch vector (0, 3/5, 4/5), measured along *z* (1 and −1) and *x* (2 and −2):

```lisp
(defun matrix (&rest rows)
  (make-array (list (length rows) (length rows)) :initial-contents rows))

(defparameter *mo2* (horizontal-lattice 2))
(defparameter *qubit*
  (superposition-hyperlattice
   (born-lattice *mo2*
                 (list (cons 1 (matrix '(1 0) '(0 0)))
                       (cons -1 (matrix '(0 0) '(0 1)))
                       (cons 2 (matrix '(1/2 1/2) '(1/2 1/2)))
                       (cons -2 (matrix '(1/2 -1/2) '(-1/2 1/2))))
                 (matrix '(9/10 #C(0 -3/10)) '(#C(0 3/10) 1/10)))))

(typep *qubit* 'decoherence-quantum-hyperlattice)  ; => T
(probabilities *qubit*)
;; => ((:BOTTOM . 0) (1 . 9/10) (-1 . 1/10) (2 . 1/2) (-2 . 1/2) (:TOP . 1))
```

### `make-quantum-hyperlattice` *hyperlattice state* `&key` *check*

Make one from an orthomodular *hyperlattice* and *state*, a function of an
element or an alist from elements to rationals. With *check* (the default)
every axiom is checked, and the first that fails signals
[`axiom-violation`](conditions.md) with witnesses. Given an
`orthomodular-lattice`, it returns a `quantum-lattice`.

```lisp
(defparameter *up* (upset-hyperlattice *mo2*))
(defparameter *sure*
  (make-quantum-hyperlattice *up* '((:bottom . 0) (1 . 1) (-1 . 0) (2 . 1) (-2 . 0) (:top . 1))))
(probability *sure* 2)             ; => 1
```

### `make-decoherence-quantum-hyperlattice` *hyperlattice functional* `&key` *check*

Make one from *functional*, a function of two elements or an alist from conses
(*x* . *y*) to values. The axioms are those of
[`make-decoherence-quantum-lattice`](quantum-lattice.md), asked of L. Given an
`orthomodular-lattice`, it returns a `decoherence-quantum-lattice`.

```lisp
(defparameter *copy*
  (make-decoherence-quantum-hyperlattice *up* (lambda (x y) (decoherence *qubit* x y))))
(equal (probabilities *copy*) (probabilities *qubit*))  ; => T
```

## Asking them

`probability`, `probabilities`, `decoherence`,
`conditional-quasiprobability`, `strongly-positive-p`, `state-p` and
`mix-states` do what they do on a [quantum lattice](quantum-lattice.md). Two
states mix only when they are on one hyperlattice, with one hyperjoin.

For orthogonal *x* and *y* and every *z* in their superposition join, a density
matrix gives D(*z*, *z*) = D(*z*, *x*) + D(*z*, *y*): the probability of a
superposition is the sum of its Kirkwood–Dirac values with the two parts, and
the imaginary parts cancel.

```lisp
(mapcar (lambda (z) (list z (decoherence *qubit* z 1) (decoherence *qubit* z -1)
                          (decoherence *qubit* z z)))
        (join-set *qubit* 1 -1))
;; => ((2 #C(9/20 3/20) #C(1/20 -3/20) 1/2) (-2 #C(9/20 -3/20) #C(1/20 3/20) 1/2) (:TOP 9/10 1/10 1))
```

[`meet-lattice`](orthomodular-hyperlattice.md) gives L as a quantum lattice,
with the state or the functional. The functions of quantum lattices that have
no method here, such as `representing-density-matrix`, take it:

```lisp
(class-name (class-of (meet-lattice *qubit*)))  ; => DECOHERENCE-QUANTUM-LATTICE
(state-p *up* '((:bottom . 0) (1 . 1/2) (-1 . 1/3) (2 . 1) (-2 . 0) (:top . 1)))
;; => NIL, (:STATE-ADDITIVE 1 -1)
```

### Direct products and the weight

When both factors of a [`direct-product`](superlattice.md) have a state, the
keyword `:weight`, a rational from 0 to 1, gives the product the state
*weight* · *s₁*(*x*) + (1 − *weight*) · *s₂*(*y*) at (*x* . *y*). When both
have a decoherence functional, so does the product. Without `:weight` the
product has no state, as for two quantum lattices in 1.4.0.

```lisp
(defparameter *pair* (direct-product *qubit* *sure* :weight 1/3))
(class-name (class-of *pair*))              ; => QUANTUM-HYPERLATTICE
(list (probability *pair* '(:top . :bottom)) (probability *pair* '(:bottom . :top)))
;; => (1/3 2/3)
```

The two probabilities add up to 1 for every state of a product: it describes
one system or the other, never both. It is not the composite of two quantum
systems, which [`tensor-product`](projection-hyperlattice.md#composites) makes
from projections.

## What the tests found

- A map is a state on the upset hyperlattice and on the superposition join
  exactly when it is one on L, for every map in quarters on the atoms of MO₂
  and for maps near a state on the other orthomodular lattices of up to 8
  elements.
- D(*z*, *z*) = D(*z*, *x*) + D(*z*, *y*) on the superposition join holds for
  123 states of a qubit, and for five of a three-level system measured in two
  bases that share a vector.
- None of the readings that [probabilistic
  hyperlattices](probabilistic-hyperlattice.md) offer suits a state. The least
  value admits a map on 2² that is 0 on both atoms. The other two leave no
  state on the superposition join of MO₂.
- Nothing is lost by asking L to be orthomodular. On each of the 74
  ortholattices of 2 to 12 elements that are not, there are *x* < *y* that no
  additive map tells apart. On O₆ they are *a* and *b*, and *b*⊥ and *a*⊥:

![Hasse diagram of the hexagon O6 with the elements that no state tells apart marked alike: a and b, and b' and a'](assets/images/hasse/o6-merged.svg)

[Testing](testing.md) says how to run the checks.

## Sources

The state and the decoherence functional have the sources of
[quantum lattices](quantum-lattice.md#sources), and the hyperjoins those of
[orthomodular hyperlattices](orthomodular-hyperlattice.md#sources).
