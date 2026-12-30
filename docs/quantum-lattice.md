# Quantum lattices

Package: `hyperlattices/quantum-lattice`, also exported from
`hyperlattices`.

A **quantum lattice** is the postulate of milestone 1.4.0 of
[ROADMAP.md](https://github.com/thephoeron/hyperlattices/blob/main/ROADMAP.md):
an [orthomodular lattice](ortholattice.md) with a **state**, a map *s*
into the rationals with

- *s*(0) = 0 and *s*(1) = 1;
- *s*(*x*) ≥ 0; and
- *s*(*x* ∨ *y*) = *s*(*x*) + *s*(*y*) whenever *x* ⊥ *y*, that is, *x* ≤ *y*⊥.

So a state is an ordinary probability inside each block, the outcomes of one
measurement, and two blocks that share an element agree on its probability.
Nothing relates elements that no block holds together. In particular, a state
need not satisfy the valuation law of
[probabilistic lattices](probabilistic-lattice.md), and it may be 0 on an
element other than 0, so a quantum lattice is not a probabilistic lattice.

A state can also carry a **decoherence functional**, a map D from pairs of
elements to the complex rationals that is

- Hermitian: D(*y*, *x*) is the complex conjugate of D(*x*, *y*);
- 0 on orthogonal pairs, and additive on them in each argument:
  D(*x* ∨ *y*, *z*) = D(*x*, *z*) + D(*y*, *z*) whenever *x* ⊥ *y*;
- strongly positive: the matrix of all its values is positive semidefinite;

with *s*(*x*) = D(*x*, *x*). Inside a block D says nothing new. Between
elements of different blocks it carries what the probabilities miss, the
phase.

**Is it quantum mechanics?** For a density matrix ρ and a projector P*ₓ* for
each element, D(*x*, *y*) = tr(P*ₓ* ρ P*ᵧ*) satisfies the postulate, and
*s*(*x*) = tr(P*ₓ* ρ) is the Born rule. Between two rank-one projectors that
D is the Kirkwood–Dirac quasiprobability. The converse fails: a finite
orthomodular lattice has states that no density matrix gives, because
Gleason's theorem is about the infinite lattice of all subspaces.
[`representing-density-matrix`](#representing-density-matrix-lattice-projectors)
decides which kind a state is, for the projectors you name.

**This is not the decoherence functional of 1.3.0.**
[That one](quantum-measure.md) is additive on every pair with meet 0. On sets
of histories, a Boolean lattice, "meet 0" and "orthogonal" are the same
relation. On MO₂ they are not: the axioms of 1.3.0 refuse the functional of a
qubit there, and accept no functional at all. The two kinds stay beside each
other, for histories and for contexts.

Every quantum lattice is also a [quantum hyperlattice](quantum-hyperlattice.md),
whose join may be a set: `quantum-lattice` and `decoherence-quantum-lattice`
have the classes of that page as their second superclasses.

The generic functions on this page are in
[the generic interface](generic-interface.md): those that take a state, a
functional, counts or projectors have their methods on `orthomodular-lattice`,
the readers on the two classes below.

## The classes

### `quantum-lattice`

An orthomodular lattice with a state. It adds the axioms `:state-normalized`,
`:state-non-negative` and `:state-additive` (see
[the axioms](finite-hyperstructure.md#axioms)).

### `decoherence-quantum-lattice`

A quantum lattice whose state is the diagonal of a decoherence functional. It
adds `:decoherence-hermitian`, `:decoherence-orthogonal-zero`,
`:decoherence-orthogonal-additive` and `:decoherence-strongly-positive`.

## States

### `make-quantum-lattice` *lattice state* `&key` *check*

Make a quantum lattice from the orthomodular *lattice* and *state*, a function
of an element or an alist from elements to rationals. With *check* (the
default) every axiom is checked, and the first that fails signals
[`axiom-violation`](conditions.md) with witnesses. A value that is not a
rational signals [`hyperlattice-error`](conditions.md).

On MO₂ the two blocks share only 0 and 1, so any two probabilities make a
state:

```lisp
(defparameter *mo2* (horizontal-lattice 2))
(defparameter *sure*
  (make-quantum-lattice *mo2* '((:bottom . 0) (1 . 1) (-1 . 0) (2 . 1) (-2 . 0) (:top . 1))))

(probability *sure* 2)             ; => 1
(typep *sure* 'probabilistic-lattice)  ; => NIL
```

### `state-p` *lattice state*

True when *state*, given as for `make-quantum-lattice`, is a state on
*lattice*. The second value is (*axiom* . *witnesses*) for the first axiom that
fails.

```lisp
(state-p *mo2* '((:bottom . 0) (1 . 1/2) (-1 . 1/3) (2 . 1) (-2 . 0) (:top . 1)))
;; => NIL, (:STATE-ADDITIVE 1 -1)
```

### `probability` *structure x* and `probabilities` *structure*

The probability of the element *x*, and a fresh alist of all of them, as on
[probabilistic hyperlattices](probabilistic-hyperlattice.md).

### `find-state` *lattice*

A quantum lattice on *lattice* with some state, or `nil` when there is none.
The answer is exact, from a linear program over the atoms. With `nil` comes a
proof: an alist from sets of atoms, each the atoms of a block, to integers.
Added up with those integers, the blocks leave no atom with a negative
total, although the integers themselves add up to a negative number. Since a
state adds up to 1 on each block, no state can do that.

```lisp
(typep (find-state *mo2*) 'quantum-lattice)  ; => T
```

Not every orthomodular lattice has a state, as Greechie showed in 1971.
[Experiments](experiments.md#a-lattice-with-no-state) builds one of 128
elements.

### `mix-states` *first second weight*

The state *weight* · *s₁* + (1 − *weight*) · *s₂* of two quantum lattices on one
lattice, for a rational *weight* from 0 to 1. When both carry a decoherence
functional, so does the mixture. Two structures that are not on one lattice
signal `hyperlattice-error`.

```lisp
(defparameter *other*
  (make-quantum-lattice *mo2* '((:bottom . 0) (1 . 0) (-1 . 1) (2 . 1/2) (-2 . 1/2) (:top . 1))))
(probabilities (mix-states *sure* *other* 1/4))
;; => ((:BOTTOM . 0) (1 . 1/4) (-1 . 3/4) (2 . 5/8) (-2 . 3/8) (:TOP . 1))
```

The [`direct-product`](superlattice.md) of two quantum lattices has no state,
unless you give [`:weight`](quantum-hyperlattice.md#direct-products-and-the-weight).

### `estimate-state` *lattice contexts*

Estimate a state from samples. *contexts* is a list with one alist for each
measurement, from its outcomes to how often each was seen. The outcomes must
be non-zero, pairwise orthogonal elements that join to 1.

Counts from different measurements seldom agree exactly on an element they
share, so the result is the nearest state: the first value is a quantum
lattice, and the second is the least number *t* for which some state is within
*t* of every observed frequency. Several states may be equally near, and the
first value is one of them. The answer is exact, and *t* = 0 says that the
frequencies already are a state. How large a *t* your sample sizes can explain
is a question for statistics that this function does not answer.

Two experiments share the outcome *c*, seen 40 times in 100 by one and 50
times in 100 by the other. The nearest state puts it halfway:

```lisp
(defparameter *two* (pasted-lattice '((a b c) (c d e))))
(multiple-value-bind (state distance)
    (estimate-state *two* '(((a . 30) (b . 30) (c . 40))
                            ((c . 50) (d . 25) (e . 25))))
  (list (probability state 'c) distance))
;; => (9/20 1/20)
```

## Decoherence functionals

### `born-lattice` *lattice projectors density* `&key` *check*

The quantum lattice of a density matrix: D(*x*, *y*) = tr(P*ₓ* ρ P*ᵧ*).
*projectors* is a function of an atom or an alist from atoms to matrices, and
*density* is ρ. Every matrix is a square array of rationals or complex
rationals. The library checks that the projectors are projectors, that those
of a block add up to the identity, that they are ordered as the elements are,
and that ρ is a density matrix; anything else signals `hyperlattice-error`.

A qubit is measured along two axes, *z* and *x*. Its state is
3/5 |0⟩ + 4*i*/5 |1⟩. The atoms 1 and −1 stand for |0⟩ and |1⟩, along *z*, and
the atoms 2 and −2 for |+⟩ and |−⟩, along *x*:

![Hasse diagram of MO2 with the Born probabilities of the qubit with the amplitudes 3/5 and 4i/5](assets/images/hasse/mo2-qubit.svg)

```lisp
(defun matrix (&rest rows)
  (make-array (list (length rows) (length rows)) :initial-contents rows))

(defparameter *z-and-x*
  (list (cons 1 (matrix '(1 0) '(0 0)))
        (cons -1 (matrix '(0 0) '(0 1)))
        (cons 2 (matrix '(1/2 1/2) '(1/2 1/2)))
        (cons -2 (matrix '(1/2 -1/2) '(-1/2 1/2)))))
(defparameter *qubit*
  (born-lattice *mo2* *z-and-x* (matrix '(9/25 #C(0 -12/25)) '(#C(0 12/25) 16/25))))

(probabilities *qubit*)
;; => ((:BOTTOM . 0) (1 . 9/25) (-1 . 16/25) (2 . 1/2) (-2 . 1/2) (:TOP . 1))
```

### `make-decoherence-quantum-lattice` *lattice functional* `&key` *check*

Make one from *functional* itself, a function of two elements or an alist from
conses (*x* . *y*) to values, without any matrices. The axioms are what is
checked, and they admit functionals that no density matrix gives, such as one on
MO₂ that is certain of both |0⟩ and |+⟩. A
[projection hyperlattice](projection-hyperlattice.md) has only the states of
quantum mechanics.

```lisp
(defparameter *copy*
  (make-decoherence-quantum-lattice *mo2* (lambda (x y) (decoherence *qubit* x y))))
(equal (probabilities *copy*) (probabilities *qubit*))  ; => T
```

### `decoherence` *structure x y*

The value D(*x*, *y*). It is 0 on 1 and −1, two outcomes of one measurement,
and complex on 1 and 2, outcomes of two:

```lisp
(decoherence *qubit* 1 -1)         ; => 0
(decoherence *qubit* 1 2)          ; => #C(9/50 -6/25)
(decoherence *qubit* 2 1)          ; => #C(9/50 6/25)
```

### `strongly-positive-p` *structure*

Strong positivity is an axiom here, so this is true of every structure that
was checked when it was made.

### `conditional-quasiprobability` *structure x given*

Q(*x* | *given*) = D(*x*, *given*) / D(*given*, *given*), the conditional form
of the Kirkwood–Dirac quasiprobability (Arvidsson-Shukur et al., 2024,
eq. (25)). For a pure state and rank-one projectors it is the *weak value* of
P*ₓ* with the later outcome *given*.

It behaves as a conditional probability should in every way but one. It adds
over orthogonal *x*. It is 1 when *x* ≥ *given* and 0 when *x* ⊥ *given*, and
where the two commute it is *s*(*x* ∧ *given*) / *s*(*given*). But where they
don't commute it need not lie between 0 and 1, or be real:

```lisp
(conditional-quasiprobability *qubit* 1 2)   ; => #C(9/25 -12/25)
(conditional-quasiprobability *qubit* -1 2)  ; => #C(16/25 12/25)
```

The meet would make "1 and 2" impossible, since 1 ∧ 2 = 0. D(1, 2) stands for
it instead, and that has a price: the order matters. D(2, 1) is the conjugate
of D(1, 2), so Bayes' rule has a conjugate in it, Q(*x* | *y*) *s*(*y*) =
conj(Q(*y* | *x*)) *s*(*x*):

```lisp
(= (* (conditional-quasiprobability *qubit* 1 2) (probability *qubit* 2))
   (conjugate (* (conditional-quasiprobability *qubit* 2 1) (probability *qubit* 1))))
;; => T
```

An element of probability 0 cannot be a condition, and signals
`hyperlattice-error`.

### `representing-density-matrix` *lattice projectors*

A density matrix ρ that gives the state of *lattice*, and its decoherence
functional when it has one, with *projectors* given as for `born-lattice`. The
second value says what is known:

| Second value | First value | Meaning |
| --- | --- | --- |
| `:unique` | ρ | This is the only one. |
| `:found` | ρ | This is one; there may be others. |
| `:none` | `nil` | There is none. |
| `:unknown` | `nil` | The method can't tell. |

The method takes the shortest Hermitian matrix that gives the values. For
2 × 2 matrices that always settles the question, so `:unknown` is only
possible from 3 × 3 on. When it happens, you can still test a matrix of your
own with `born-lattice`.

The state alone does not fix the qubit above, because no measurement along
*z* or *x* sees its phase. D does fix it:

```lisp
(nth-value 1 (representing-density-matrix
              (make-quantum-lattice *mo2* (probabilities *qubit*)) *z-and-x*))
;; => :FOUND
(nth-value 1 (representing-density-matrix *qubit* *z-and-x*))  ; => :UNIQUE
(aref (representing-density-matrix *qubit* *z-and-x*) 0 1)     ; => #C(0 -12/25)
```

And `*sure*` is a state that no qubit has, since it is certain of an outcome
along *z* and of one along *x*, |0⟩ and |+⟩:

```lisp
(representing-density-matrix *sure* *z-and-x*)  ; => NIL, :NONE
```

That answer is about these projectors. The state with probability 9/10 for
both 1 and 2 has no density matrix when the axes are at right angles, but has
one when they are close enough together.

## What the tests found

The tests compare the library with matrices written without it. In short:

- On the Boolean lattices of 2 to 16 elements, states are exactly the
  probability measures.
- Of the 441 states of MO₂ with probabilities in twentieths, 317 have a
  density matrix when the two axes of the qubit are at right angles. The other
  124 are states that no density matrix gives for those axes.
- Every orthomodular lattice of 2 to 12 elements has a state. One of 128
  elements, built from the affine plane of order 3, has none.
- D from a density matrix satisfies every axiom for five states of a qubit
  and three of a three-level system. It gives the matrix back, uniquely,
  whenever no vector of one basis is orthogonal to one of the other.
- (1 + σ_y)/2 and (1 − σ_y)/2 have the same state on MO₂, and D tells them
  apart.
- The conditional form agrees with the weak value on 708 pairs of outcomes
  from 20 pure states of a qubit. 420 of the values are not between 0 and 1.

The counts are in ROADMAP.md, and [Testing](testing.md) says how to run
the checks.

## Sources

- L. Narens, "Topological and Orthomodular Modeling of Context in Behavioral
  Science", *Frontiers in Physics* 5:4 (2017), DOI
  [10.3389/fphy.2017.00004](https://doi.org/10.3389/fphy.2017.00004): the
  state, there called an orthoprobability.
- C. J. Isham, "Quantum Logic and the Histories Approach to Quantum Theory",
  *J. Math. Phys.* 35 (1994) 2157–2185, DOI
  [10.1063/1.530544](https://doi.org/10.1063/1.530544),
  [arXiv gr-qc/9308006v1](https://arxiv.org/abs/gr-qc/9308006v1): axiom H4,
  pp. 26–27 (a decoherence functional is additive on orthogonal pairs).
- J. Martin, D. O'Connor and R. D. Sorkin, "The Random Walk in Generalized
  Quantum Theory", *Phys. Rev. D* 71 (2005) 024029, DOI
  [10.1103/PhysRevD.71.024029](https://doi.org/10.1103/PhysRevD.71.024029),
  [arXiv gr-qc/0403085v2](https://arxiv.org/abs/gr-qc/0403085v2):
  Definition 1 (strong positivity).
- D. R. M. Arvidsson-Shukur et al., "Properties and applications of the
  Kirkwood–Dirac distribution", *New J. Phys.* 26 (2024) 121201,
  [arXiv 2403.18899v2](https://arxiv.org/abs/2403.18899v2): eq. (8), p. 5
  (the distribution), eq. (25), p. 7 (the conditional form), and p. 14, below
  eq. (50) (weak values).

Whether these arXiv versions match the published papers has not been
determined.
