# Quantum measures

Package: `hyperlattices/quantum-measure`, also exported from
`hyperlattices`.

A **quantum measure** is the postulate of milestone 1.3.0 of
[ROADMAP.md](https://github.com/thephoeron/hyperlattices/blob/main/ROADMAP.md),
after R. D. Sorkin's quantum measure theory. Sorkin measures sets of
histories, and for mutually disjoint sets *A*, *B*, *C* he defines the
interference terms below, where μ(*A*) is the measure of *A*, which he writes
as |*A*|:

- I₁(*A*) = μ(*A*),
- I₂(*A*, *B*) = μ(*A* ⊔ *B*) − μ(*A*) − μ(*B*),
- I₃(*A*, *B*, *C*) = μ(*A* ⊔ *B* ⊔ *C*) − μ(*A* ⊔ *B*) − μ(*B* ⊔ *C*) −
  μ(*A* ⊔ *C*) + μ(*A*) + μ(*B*) + μ(*C*).

I₂ = 0 is classical additivity. I₃ = 0 without I₂ = 0 is the level of
quantum mechanics: the measure of two disjoint sets need not be the sum of
their measures, but the interference of three is fixed by the interference
of pairs.

Here the sets are elements of a finite bounded hyperlattice, "disjoint"
means a meet of 0, and the disjoint union is the join. A quantum measure
is a map μ into the rationals with

- μ(0) = 0 and μ(1) = 1,
- μ(*x*) ≥ 0, and
- I₃(*a*, *b*, *c*) = 0 for every triple of non-zero elements whose
  pairwise meets are 0 (the third sum rule).

It has no upper bound and need not be monotone, so it is not a probability
in the sense of [probabilistic lattices](probabilistic-lattice.md) or
[probabilistic hyperlattices](probabilistic-hyperlattice.md): a part can
measure more than the whole. The join of a hyperlattice is a set, so the
measure of a join is read as in 1.2.0, and a structure records its reading:

| Reading | The measure of a join *x* ∨ *y* in Iₙ |
| --- | --- |
| `:least` (A), the default | the least value of μ on *x* ∨ *y* |
| `:every` (B) | every value: the law holds for every choice of an element from each join |

The bound reading of 1.2.0 is an inequality and cannot state I₃ = 0. On a
lattice every join is one element, so the two readings agree.

A **decoherence functional** is the complex form of a quantum measure: a
map D from pairs of elements to the complex rationals that is

- Hermitian: D(*y*, *x*) is the complex conjugate of D(*x*, *y*);
- additive in each argument on disjoint pairs: D(*w*, *z*) =
  D(*x*, *z*) + D(*y*, *z*) whenever *x* ∧ *y* = 0, *x* and *y* are
  non-zero and *w* ∈ *x* ∨ *y*, and D(0, *z*) = 0;

and whose diagonal μ(*x*) = D(*x*, *x*) is a quantum measure under reading
`:every`. Sorkin asks only that the diagonal be non-negative (weak
positivity), and so does the library; `strongly-positive-p` checks the
stronger condition of Martin, O'Connor and Sorkin. On a lattice that is not
distributive, additivity alone does not give I₃ = 0 (see
[What the tests found](#what-the-tests-found)), so the third sum rule is an
axiom of a decoherence functional here, not a consequence. Every axiom is
checked exactly, in rational arithmetic, and a failure names its witnesses.

**Where to use it.** "Disjoint" here means a meet of 0. For sets of
histories, a Boolean lattice, that is what Sorkin means. For the propositions
of a quantum system it asks too much: on MO₂, a qubit measured along two axes,
the elements that meet in 0 include outcomes of different measurements, and no
functional satisfies these axioms there. For those, use the decoherence
functional of [quantum lattices](quantum-lattice.md), which is additive only
on orthogonal pairs.

The class `quantum-measure-hyperlattice` is under [`hyperlattice`](hyperlattice.md),
since a quantum measure puts no condition on how the join agrees with the order. Three
kinds of hyperlattice have it: any, [strong](strong-hyperlattice.md) ones and
[lattices](lattice.md). Each has a second class, for a measure that comes from a
decoherence functional:

```
hyperlattice
└── quantum-measure-hyperlattice
    ├── strong-quantum-measure-hyperlattice    also under strong-hyperlattice
    │   ├── quantum-measure-lattice            also under lattice
    │   │   └── decoherence-lattice
    │   └── strong-decoherence-hyperlattice
    │       └── decoherence-lattice
    └── decoherence-hyperlattice
        └── strong-decoherence-hyperlattice
```

The constructors return the class for the hyperlattice they are given. The package
exports the six classes. The generic functions on this page are in
[the generic interface](generic-interface.md): four have their methods on
`hyperlattice`, four on `quantum-measure-hyperlattice` and two on
`decoherence-hyperlattice`.

## The classes

### `quantum-measure-hyperlattice`

A bounded join hyperlattice with a quantum measure. Its required
axioms are a hyperlattice's and `:bounded`, `:measure-normalized`,
`:measure-non-negative` and `:third-sum-rule` (see
[the axioms](finite-hyperstructure.md#axioms)).

### `strong-quantum-measure-hyperlattice`

A quantum measure on a [strong hyperlattice](strong-hyperlattice.md).

### `quantum-measure-lattice`

A lattice with a quantum measure.

### `decoherence-hyperlattice`

A quantum measure structure whose measure is the diagonal of a decoherence
functional. It adds the axioms `:decoherence-hermitian` and
`:decoherence-additive`, and its reading is always `:every`.

### `strong-decoherence-hyperlattice`

A decoherence functional on a strong hyperlattice.

### `decoherence-lattice`

A lattice with a decoherence functional.

## Quantum measures

### `make-quantum-measure-hyperlattice` *hyperlattice measure* `&key` *reading check*

Make a quantum measure structure from the bounded *hyperlattice* and
*measure*, a function of an element or an alist from elements to values.
Every value must be a rational. *reading* is `:least` (the default) or
`:every`. A hyperlattice with no zero or no unit, an unknown reading or a
value that is not a rational signals [`hyperlattice-error`](conditions.md).
With *check* (the default) the hyperlattice axioms and the three axioms of
a quantum measure are checked, and the first that fails signals
[`axiom-violation`](conditions.md) with witnesses. Given a
[`lattice`](lattice.md), it returns a `quantum-measure-lattice`, and given a
[`strong-hyperlattice`](strong-hyperlattice.md) a
`strong-quantum-measure-hyperlattice`.

Two disjoint histories with the amplitudes 1 and −1/2 have the measures
|1|² = 1 and |−1/2|² = 1/4, and together |1 − 1/2|² = 1/4. Scaled so that
the whole measures 1, the first measures 4: more than the whole.

![Hasse diagram of the subsets of {a, b} with a quantum measure that is not monotone](assets/images/hasse/b2-quantum-measure.svg)

```lisp
(defparameter *q* (make-quantum-measure-hyperlattice (boolean-lattice 2)
                                                     '((0 . 0) (1 . 4) (2 . 1) (3 . 1))))

(class-name (class-of *q*))        ; => QUANTUM-MEASURE-LATTICE
(quantum-measure *q* 1)            ; => 4
(measure-reading *q*)              ; => :LEAST
(typep *q* 'probabilistic-hyperlattice)  ; => NIL
(type-of (make-quantum-measure-hyperlattice (upset-hyperlattice (chain-lattice 2))
                                            '((0 . 0) (1 . 1))))
;; => STRONG-QUANTUM-MEASURE-HYPERLATTICE
```

### `quantum-measure-p` *hyperlattice measure* `&key` *reading*

True when *measure*, given as for `make-quantum-measure-hyperlattice`, is
a quantum measure on the bounded *hyperlattice* under *reading*. The second
value is (*axiom* . *witnesses*) for the first axiom that fails.

The diamond lattice M₃ has one probability valuation, which gives each
atom 1/2: each pair of atoms joins to the top, so P(*x*) + P(*y*) = 1. It
satisfies the second sum rule on every pair of atoms, and yet
I₃(*a*, *b*, *c*) = 1 − 3 + 3/2 = −1/2, because *a* ∨ *b* = 1 is not
disjoint from *c*. A probabilistic lattice on a lattice that is not
distributive need not be a quantum measure:

![Hasse diagram of M3 with the probability of each element](assets/images/hasse/m3-probability.svg)

```lisp
(quantum-measure-p (diamond-lattice)
                   '((:bottom . 0) (:a . 1/2) (:b . 1/2) (:c . 1/2) (:top . 1)))
;; => NIL, (:THIRD-SUM-RULE :A :B :C)
(quantum-measure-p (boolean-lattice 2) '((0 . 1/2) (1 . 1/2) (2 . 1/2) (3 . 1)))
;; => NIL, (:MEASURE-NORMALIZED 0)
```

### `quantum-measure` *structure x*

The quantum measure of the element *x*.

### `quantum-measures` *structure*

A fresh alist of (*element* . *measure*), in carrier order.

```lisp
(quantum-measures *q*)             ; => ((0 . 0) (1 . 4) (2 . 1) (3 . 1))
```

### `measure-reading` *structure*

The reading of the third sum rule that *structure* satisfies: `:least` or
`:every`. A decoherence structure reads `:every`.

### `interference` *structure* `&rest` *elements*

Sorkin's interference term Iₙ of the *n* *elements*, which must be
non-zero with pairwise meets 0: the sum, over every non-empty subset *S* of
the *elements*, of (−1)ⁿ⁻|*S*| times the measure of the join of *S*. The
first value reads the measure of a join that is a set as its least value;
the second is the sorted list of the values over every choice of an element
from each join. On a lattice the list is the first value alone. Elements
that are zero or not disjoint signal `hyperlattice-error`.

```lisp
(interference *q* 1 2)             ; => -4, (-4)
(interference *q* 1)               ; => 4, (4)
```

On the upset hyperlattice of the subsets of {*a*, *b*, *c*}, *x* ∨ *y* is
every element at or above the lattice join. The counting measure
μ(*S*) = |*S*|/3 is monotone, so the least value on each join is μ at the
lattice join, and reading (A) is the lattice's sum rule, which holds.
Reading (B) asks I₃ = 0 for every choice, and choosing *abc* for
*a* ∨ *b* gives 1 − 1 − 2/3 − 2/3 + 1 = −1/3:

```lisp
(defparameter *u* (upset-hyperlattice (boolean-lattice 3)))
(defparameter *count* (make-quantum-measure-hyperlattice *u* (lambda (x) (/ (logcount x) 3))))

(join-set *u* 1 2)                 ; => (3 7)
(interference *count* 1 2 4)       ; => 0, (-1 -2/3 -1/3 0)
(quantum-measure-p *u* (lambda (x) (/ (logcount x) 3)) :reading :every)
;; => NIL, (:THIRD-SUM-RULE 1 2 4)
```

## Decoherence functionals

### `make-decoherence-hyperlattice` *hyperlattice functional* `&key` *check*

Make a decoherence structure from the bounded *hyperlattice* and
*functional*, a function of two elements or an alist from conses
(*x* . *y*) to values. Every value must be a rational or a complex rational,
such as `#C(1/2 -1/3)`. With *check* (the default) the hyperlattice axioms,
Hermitian symmetry, additivity and the axioms of the quantum measure
μ(*x*) = D(*x*, *x*) are checked. Given a lattice, it returns a
`decoherence-lattice`.

A pure state whose histories have the amplitudes ψ gives
D(*x*, *y*) = ψ(*x*) ψ(*y*)\*, scaled so that D(1, 1) = 1. With the
amplitudes 1 and −1/2 of the example above, D(1, 1) = 1/4, so the scale is
4. Sorkin's I₂ is twice the real part of D:

```lisp
(defun amplitude (x)
  (+ (if (logbitp 0 x) 1 0) (if (logbitp 1 x) -1/2 0)))

(defparameter *d* (make-decoherence-hyperlattice
                   (boolean-lattice 2)
                   (lambda (x y) (* 4 (amplitude x) (conjugate (amplitude y))))))

(quantum-measures *d*)             ; => ((0 . 0) (1 . 4) (2 . 1) (3 . 1))
(decoherence *d* 1 2)              ; => -2
(interference *d* 1 2)             ; => -4, (-4)
(measure-reading *d*)              ; => :EVERY
```

### `decoherence-functional-p` *hyperlattice functional*

True when *functional*, given as for `make-decoherence-hyperlattice`, is a
decoherence functional on the bounded *hyperlattice*. The second value is
(*axiom* . *witnesses*) for the first axiom that fails, Hermitian symmetry
and additivity first.

```lisp
(decoherence-functional-p (boolean-lattice 2)
                          (lambda (x y) (cond ((and (= x 1) (= y 2)) #C(0 1))
                                              ((= x y 3) 1)
                                              (t 0))))
;; => NIL, (:DECOHERENCE-HERMITIAN 1 2)
```

### `decoherence` *structure x y*

The value D(*x*, *y*).

### `strongly-positive-p` *structure*

True when the decoherence functional of *structure* is strongly positive
(Martin, O'Connor and Sorkin 2005, Definition 1): every matrix
[D(*xᵢ*, *xⱼ*)] over finitely many elements is positive semidefinite. That
holds exactly when the matrix over all the elements is, and the library
checks it by Gaussian elimination in exact arithmetic. The second value is
a list of elements whose matrix has a negative determinant.

With D(*a*, *a*) = D(*b*, *b*) = 1/2 and D(*a*, *b*) = *i*, the measure is
1/2, 1/2 and 1/2 + 1/2 + *i* − *i* = 1, so D is a decoherence functional,
but the matrix on *a* and *b* has determinant 1/4 − 1:

```lisp
(defparameter *weak*
  (make-decoherence-hyperlattice
   (boolean-lattice 2)
   (lambda (x y)
     (loop for (i j value) in '((0 0 1/2) (0 1 #C(0 1)) (1 0 #C(0 -1)) (1 1 1/2))
           when (and (logbitp i x) (logbitp j y)) sum value))))

(quantum-measures *weak*)          ; => ((0 . 0) (1 . 1/2) (2 . 1/2) (3 . 1))
(strongly-positive-p *weak*)       ; => NIL, (1 2)
(strongly-positive-p *d*)          ; => T, NIL
```

## Histories of a qubit

The roadmap's checks 3 and 4 measure the histories of a qubit. At the first
time the qubit is found in |0⟩ or |1⟩, at the second in |+⟩ or |−⟩, so
there are four histories, *a* = |0⟩|+⟩, *b* = |1⟩|+⟩, *c* = |0⟩|−⟩ and
*d* = |1⟩|−⟩, and their sets form the Boolean lattice of 16 elements. A set
of histories has the class operator C, the sum of B A over its members, and
the state ρ gives D(*S*, *T*) = Tr(C_*S* ρ C_*T*†). For
ψ = 3/5 |0⟩ + 4/5 |1⟩ the vectors B A ψ are (3/10, 3/10), (2/5, 2/5),
(3/10, −3/10) and (−2/5, 2/5), and μ of a set is the squared norm of their
sum:

![Hasse diagram of the sets of four two-time histories of a qubit, with the quantum measure of the qubit with the amplitudes 3/5 and 4/5](assets/images/hasse/b4-histories.svg)

μ(*a*) + μ(*b*) = 9/50 + 16/50, but μ(*ab*) = 49/50: the two ways of
reaching |+⟩ interfere, with I₂ = 12/25. Coarser sets follow the first time
alone: μ(*ac*) = 9/25 and μ(*bd*) = 16/25 are the probabilities of |0⟩ and
|1⟩, and they add up. The state 3/5 |0⟩ + 4*i*/5 |1⟩ gives the same 9/25
and 16/25, but D(*a*, *b*) = −6*i*/25 in place of 6/25, and μ(*ab*) = 1/2:
the phase that the first-time probabilities miss is in the decoherence
functional, and in the measure of the second-time sets.

```lisp
(defparameter *histories*
  (make-quantum-measure-hyperlattice
   (boolean-lattice 4)
   (lambda (set)
     (let ((sum (list 0 0)))
       (loop for vector in '((3/10 3/10) (2/5 2/5) (3/10 -3/10) (-2/5 2/5))
             for k from 0
             when (logbitp k set) do (setf sum (mapcar #'+ sum vector)))
       (+ (expt (first sum) 2) (expt (second sum) 2))))))

(quantum-measure *histories* 3)    ; => 49/50
(interference *histories* 1 2)     ; => 12/25, (12/25)
(interference *histories* 5 10)    ; => 0, (0)
```

## What the tests found

The tests check the postulate by brute force against reference models of
their own, as ROADMAP.md asks, and `tests/tools/sum-rules.lisp` prints the
search of check 2 in full. In short:

- On each of the 36 distributive lattices of 1 to 8 elements, every
  valuation, and so every probabilistic lattice, has I₂ = 0 on every
  disjoint pair and I₃ = 0 on every disjoint triple.
- Over every lattice of 1 to 8 elements, I₂ = 0 fails to give I₃ = 0 on 1,
  3, 9 and 32 lattices of 5, 6, 7 and 8 elements, none distributive, and a
  decoherence functional that is additive in each argument fails to give
  I₃ = 0 on the same 45 lattices. Each has a witness with μ ≥ 0 and
  μ(1) = 1, which the library refuses.
- On the 31 modular lattices up to 8 elements that are not distributive,
  the height probability is a quantum measure exactly on the 16 that have
  no disjoint triple.
- The decoherence functionals of the histories above, of a pure and a
  mixed state, are Hermitian, additive and strongly positive, with
  I₂ = 2 Re D on every disjoint pair.

The counts are in ROADMAP.md, and [Testing](testing.md) says how to run
the checks.

## Sources

- R. D. Sorkin, "Quantum Mechanics as Quantum Measure Theory", *Mod. Phys.
  Lett. A* 9 (1994) 3119–3128, DOI
  [10.1142/S021773239400294X](https://doi.org/10.1142/S021773239400294X),
  [arXiv gr-qc/9401003v2](https://arxiv.org/abs/gr-qc/9401003v2): eq. (1)
  (the interference terms), the lemma after it, and p. 8 (the measure as
  half the diagonal of a bi-additive I with non-negative diagonal, and I as
  twice the real part of the decoherence functional). The arXiv record says
  that v2 corrects only a typo in eq. (3); whether it matches the published
  version has not been determined.
- J. Martin, D. O'Connor and R. D. Sorkin, "The Random Walk in Generalized
  Quantum Theory", *Phys. Rev. D* 71 (2005) 024029, DOI
  [10.1103/PhysRevD.71.024029](https://doi.org/10.1103/PhysRevD.71.024029),
  [arXiv gr-qc/0403085v2](https://arxiv.org/abs/gr-qc/0403085v2):
  Definition 1 (strong positivity). Whether v2 matches the published
  version has not been determined.
