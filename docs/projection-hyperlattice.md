# Projection hyperlattices

Package: `hyperlattices/projection-hyperlattice`, also exported from
`hyperlattices`.

A **projection hyperlattice** holds all projections on a finite-dimensional
complex space: the operators P with P² = P = P†, which are the sharp events of
a quantum system. A projection and its range determine each other, so its
elements are just as well all subspaces of the space. The order is inclusion of
the ranges, the meet is the intersection, and the join is the superposition
join of [orthomodular hyperlattices](orthomodular-hyperlattice.md), with + for
the span:

*x* ∨ *y* = {*z* : *x* + *z* = *y* + *z* = *x* + *y*}.

This is the postulate of milestone 1.6.0 of
[ROADMAP.md](https://github.com/thephoeron/hyperlattices/blob/main/ROADMAP.md),
not a published definition. It has the axioms of an orthomodular hyperlattice,
apart from being finite. The roadmap has the proof, and says in what sense its
events, states and dynamics are those of quantum mechanics.

![Hasse diagram of the projections of a qubit along three axes, with those in the join of |0> and |1> marked: |+>, |->, |+i>, |-i> and 1](assets/images/hasse/qubit-projections.svg)

These are eight of the projections of a qubit. The marked ones are in
|0⟩ ∨ |1⟩: every superposition of the two, and the identity.

**Computed, not tabulated.** The other types of this library list their
elements in tables. This one has infinitely many, so it computes an operation
when it is asked for, and [`elements`](finite-hyperstructure.md) and
`cardinality` don't apply to it. The join is a set that it can test, with
[`in-join-p`](finite-hyperstructure.md), but not list. No constructor checks an
axiom, since they hold for every dimension.

**Exact.** The entries of vectors are rationals and complex rationals, such as
`#C(3/5 4/5)`. Vectors need not be normalized, so |+⟩ is `(1 1)`.

**The classes** share the generic functions of the finite types, but are not
subclasses of [`hyperlattice`](hyperlattice.md) or [`lattice`](lattice.md),
whose instances hold tables:

```
projection-hyperlattice
├── projection-lattice
│   └── projection-quantum-lattice
└── projection-quantum-hyperlattice
    └── projection-quantum-lattice
projection
projection-index
```

The examples use a qubit, and a register of three:

```lisp
(defparameter *qubit* (make-projection-hyperlattice 2))

(defparameter *zero* (projection-onto *qubit* '((1 0))))

(defparameter *one* (projection-onto *qubit* '((0 1))))

(defparameter *plus* (projection-onto *qubit* '((1 1))))

(defparameter *register* (make-projection-hyperlattice '(2 2 2)))
```

## The classes

### `projection-hyperlattice`

All projections on a space, with the superposition join.

### `projection-lattice`

The same projections, with the span for a single-valued join: a modular
ortholattice.

### `projection-quantum-hyperlattice`

A projection hyperlattice with a state. See [states](#states).

### `projection-quantum-lattice`

A projection lattice with a state.

### `projection`

An element. It prints its rank and the dimensions of the factors of the space.
It is kept as a basis of its range, or of the orthocomplement of its range when
that has the smaller dimension, in one [encoding](tensor-train.md). So
[`orthocomplement`](ortholattice.md) costs next to nothing, and a projection of
nearly full rank is as cheap as one of small rank.

```lisp
(list *zero* (top *register*))
;; => (#<PROJECTION of rank 1 on 2> #<PROJECTION of rank 8 on 2^3>)
```

### `projection-index`

A growing set of projections, each stored once, with their order. See
[below](#an-index-of-projections).

## Making them

### `make-projection-hyperlattice` *factors* `&key` *encoding*

*factors* is the dimension of the space, or the list of the dimensions of its
factors. The space of three qubits has the factors (2 2 2), and naming them
gives an encoding that can make use of them. *encoding* is the name of a class,
[`tensor-train`](tensor-train.md) unless given.

### `make-projection-lattice` *factors* `&key` *encoding*

The same projections as a `projection-lattice`.
[`meet-lattice`](orthomodular-hyperlattice.md) and
[`superposition-hyperlattice`](orthomodular-hyperlattice.md) go from one to the
other.

```lisp
(defparameter *lattice* (meet-lattice *qubit*))
*lattice*                          ; => #<PROJECTION-LATTICE on 2>
(superposition-hyperlattice *lattice*)  ; => #<PROJECTION-HYPERLATTICE on 2>
```

### `projection-onto` *structure vectors*

The projection onto the span of *vectors*, a list. A vector is a sequence of all
its entries, or one that `product-vector` or `superpose` returned. They need not
be orthogonal or independent.

```lisp
(projection-onto *register* '((1 0 0 0 0 0 0 1) (1 0 0 0 0 0 0 -1) (1 0 0 0 0 0 0 0)))
;; => #<PROJECTION of rank 2 on 2^3>
```

### `product-vector` *structure vectors*

The tensor product of *vectors*, one for each factor, without listing its
entries.

### `superpose` *structure weights vectors*

The sum of *vectors* with *weights*.

```lisp
(defparameter *big* (make-projection-hyperlattice (make-list 64 :initial-element 2)))
(defparameter *all-zero* (product-vector *big* (make-list 64 :initial-element '(1 0))))
(defparameter *all-one* (product-vector *big* (make-list 64 :initial-element '(0 1))))
(defparameter *ghz* (projection-onto *big* (list (superpose *big* '(1 1) (list *all-zero* *all-one*)))))
*ghz*                              ; => #<PROJECTION of rank 1 on 2^64>
(projection-rank (orthocomplement *big* *ghz*))  ; => 18446744073709551615
```

## Reading a projection

### `projection-rank` *projection*

The dimension of its range.

### `projection-basis` *projection*

A basis of its range, as lists of entries. It depends on the range alone, and
the vectors are neither normalized nor orthogonal in general.

### `projection-matrix` *projection*

The matrix P. Like `projection-basis`, it lists every entry, so it is for small
spaces.

```lisp
(projection-basis (projection-onto *register* '((0 2 2 0 0 0 0 0))))  ; => ((0 1 1 0 0 0 0 0))
(projection-matrix *plus*)         ; => #2A((1/2 1/2) (1/2 1/2))
```

## The join

[`join-set`](finite-hyperstructure.md) returns the join when it is finite. That
is when one of the elements is 0, or when both are the same ray. In any other
case the span has infinitely many subspaces of one dimension less that contain
neither, and all of them are in the join. Then `join-set` and `join` signal
[`infinite-join`](conditions.md).

```lisp
(in-join-p *qubit* *plus* *zero* *one*)        ; => T
(in-join-p *qubit* *zero* *zero* *one*)        ; => NIL
(join-set *qubit* *zero* (bottom *qubit*))     ; => (#<PROJECTION of rank 1 on 2>)
(join *qubit* *zero* *one*)
;; signals INFINITE-JOIN: The join of #<PROJECTION of rank 1 on 2> and #<PROJECTION of rank 1 on 2> has infinitely many elements; use IN-JOIN-P to test one, or JOIN on the MEET-LATTICE for the span.
(join *lattice* *zero* *one*)                  ; => #<PROJECTION of rank 2 on 2>
(in-join-p *big* *ghz*
           (projection-onto *big* (list *all-zero*))
           (projection-onto *big* (list *all-one*)))
;; => T
```

### `associativity-witness` *structure x y w z*

The join is associative: when *z* is in *u* ∨ *w* for some *u* in *x* ∨ *y*,
there is a *v* in *y* ∨ *w* with *z* in *x* ∨ *v*. This returns the one that the
proof gives, (*y* + *w*) ∧ (*x* + *z*).

```lisp
(defun ray (&rest entries) (projection-onto *register* (list entries)))
(let* ((x (ray 1 0 0 0 0 0 0 0)) (y (ray 0 1 0 0 0 0 0 0)) (w (ray 0 0 1 0 0 0 0 0))
       (u (ray 1 1 0 0 0 0 0 0)) (z (ray 1 1 1 0 0 0 0 0))
       (v (associativity-witness *register* x y w z)))
  (list (in-join-p *register* u x y) (in-join-p *register* z u w)
        (in-join-p *register* v y w) (in-join-p *register* z x v)
        (projection-basis v)))
;; => (T T T T ((0 1 1 0 0 0 0 0)))
```

## Everything else

These do what they do on the finite types:

| Generic functions | On |
| --- | --- |
| `element-p`, `equal-elements-p`, `leq`, `lt`, `bottom`, `top`, `bounded-p`, `height`, `meet`, `meet-set`, `join`, `join-set`, `in-join-p`, `strong-p`, `konstantinidou-mittas-p`, `orthocomplement`, `orthogonal-p`, `commutes-p` | both |
| `modular-p`, `orthomodular-p`, `boolean-p`, `distributive-p` | `projection-lattice` |

Compare projections with [`equal-elements-p`](finite-hyperstructure.md), since
two of one range are not `eql`. An argument that is no projection of the space
signals [`not-an-element`](conditions.md). *x* and *y* commute exactly when
their matrices do.

```lisp
(equal-elements-p *qubit* *one* (orthocomplement *qubit* *zero*))  ; => T
(commutes-p *qubit* *zero* *plus*)  ; => NIL
(height *register*)                ; => 8
(boolean-p *lattice*)              ; => NIL
```

## States

A density matrix R gives every projection *p* the probability
*s*(*p*) = tr(*p* R), and every pair the value D(*p*, *q*) = tr(*p* R *q*) of a
[decoherence functional](quantum-lattice.md), which is the Kirkwood–Dirac
quasiprobability of R. On a finite [quantum lattice](quantum-lattice.md) a state
is a table of values, and some tables belong to no quantum system. Here the
state is made from vectors or from a matrix, so it is always quantum.

![Hasse diagram of the projections of a qubit along three axes with their probabilities in the state 3/5 |0> + 4i/5 |1>: 9/25 and 16/25 along z, 1/2 and 1/2 along x, 49/50 and 1/50 along y](assets/images/hasse/qubit-state.svg)

R is kept as a basis of its range and a matrix on that basis, in a form that
depends on R alone. So a pure state costs one vector, whatever the dimension,
and a mixed state as many as its rank.

### `make-projection-quantum-hyperlattice` *structure state*

The projections of *structure* with *state*, which is one of these:

- a density matrix, as an array;
- a mixture, as a list of conses of a weight and a vector, with rational weights
  that add up to 1;
- one vector from `product-vector` or `superpose`, for a pure state.

Vectors need not be normalized. Anything else signals
[`hyperlattice-error`](conditions.md). On a `projection-lattice` the result is a
`projection-quantum-lattice`. `meet-lattice` and `superposition-hyperlattice`
keep the state.

```lisp
(defparameter *state* (make-projection-quantum-hyperlattice *qubit* '((1 3 #C(0 4)))))
*state*                            ; => #<PROJECTION-QUANTUM-HYPERLATTICE on 2 with a state of rank 1>
(probability *state* *zero*)       ; => 9/25
(decoherence *state* *zero* *plus*)  ; => #C(9/50 -6/25)
(conditional-quasiprobability *state* *zero* *plus*)  ; => #C(9/25 -12/25)
(handler-case (make-projection-quantum-hyperlattice *qubit* #2A((3/2 0) (0 -1/2)))
  (hyperlattice-error (c) (princ-to-string c)))
;; => "#2A((3/2 0) (0 -1/2)) has a negative eigenvalue."
```

[`probability`, `decoherence`, `conditional-quasiprobability`,
`strongly-positive-p` and `mix-states`](quantum-lattice.md) do what they do on a
quantum lattice. `strongly-positive-p` is always true. The probability of a
superposition is the sum of its two Kirkwood–Dirac values, as on the finite
types:

```lisp
(+ (decoherence *state* *plus* *zero*) (decoherence *state* *plus* *one*))  ; => 1/2
(probability *state* *plus*)       ; => 1/2
```

### `density-matrix` *structure*

The matrix R, with every entry, so for small spaces.

### `state-support` *structure*

The projection onto the range of R, which is the least event that is certain.

### `purity` *structure*

tr(R²): 1 for a pure state and less for a mixed one.

### `equal-states-p` *first second*

True when both have the same density matrix, however they were made.

```lisp
(defparameter *half* (make-projection-quantum-hyperlattice *qubit* '((1/2 1 0) (1/2 0 1))))
(density-matrix *half*)            ; => #2A((1/2 0) (0 1/2))
(equal-states-p *half* (make-projection-quantum-hyperlattice *qubit* '((1/2 1 1) (1/2 1 -1))))
;; => T
(purity *half*)                    ; => 1/2
(state-support *state*)            ; => #<PROJECTION of rank 1 on 2>
```

### `conditional-state` *structure given*

The state after the event *given* was found, *x* R *x* / tr(*x* R) for
*x* = *given*. Below *given* its probabilities are those of *structure* divided
by that of *given*. An event of probability 0 signals `hyperlattice-error`.

```lisp
(defparameter *ghz-state*
  (make-projection-quantum-hyperlattice *big* (superpose *big* '(1 1) (list *all-zero* *all-one*))))
(probability *ghz-state* (projection-onto *big* (list *all-zero*)))  ; => 1/2
(probability (conditional-state *ghz-state* (projection-onto *big* (list *all-zero*))) *ghz*)
;; => 1/2
```

## Keys and streams

### `element-key` *structure element*

A positive integer that belongs to *element* alone among the elements of
*structure*. It is the octets of `write-element`, read as one number.

### `write-element` *structure element sink*

Send *element* to the function *sink*, one octet at a call.

### `read-element` *structure source*

The element that `write-element` sent, from the function *source*.

```lisp
(= (element-key *qubit* *one*) (element-key *qubit* (projection-onto *qubit* '((0 #C(0 7))))))
;; => T
(let ((octets '()))
  (write-element *big* *ghz* (lambda (octet) (push octet octets)))
  (setf octets (nreverse octets))
  (list (length octets)
        (equal-elements-p *big* *ghz* (read-element *big* (lambda () (pop octets))))))
;; => (2147 T)
```

## An index of projections

An index gives each projection put into it a position, counted from 0, that
never changes. Projections are only added. The positions form a finite ordered
set, so `elements`, `cardinality`, `element-p`, `leq`, `lt`,
`equal-elements-p` and `covers` apply to them. Once a projection is stored, its
order against the others is one bit, and nothing is decoded to read it.

The order helps with events that are related. Among the pure states of a system
it is empty, since no ray is below another, and then the index is a table of
unique keys that costs a comparison for each pair.

### `make-projection-index` *structure*

An empty index for projections of *structure*.

### `store-element` *index x*

Store the projection *x* unless it is there. Return its position, and true when
it is new.

### `stored-position` *index x*

The position of *x*, or `nil` when it is not stored.

### `stored-element` *index position*

The projection at *position*.

### `index-structure` *index*

The projection hyperlattice that the index is for.

```lisp
(defparameter *index* (make-projection-index *qubit*))
(mapcar (lambda (x) (store-element *index* x)) (list (bottom *qubit*) *zero* *plus* (top *qubit*)))
;; => (0 1 2 3)
(store-element *index* *zero*)     ; => 1, NIL
(stored-position *index* *one*)    ; => NIL
(leq *index* 1 3)                  ; => T
(covers *index*)                   ; => ((0 . 1) (0 . 2) (1 . 3) (2 . 3))
*index*                            ; => #<PROJECTION-INDEX of 4 on 2>
```

## Limits

- **Size.** Some states of *n* qubits need about 2ⁿ numbers in every encoding.
  [Tensor trains](tensor-train.md) are small for states with little
  entanglement across their cuts, and larger than a plain list for states with
  no structure.
- **Events of middle rank.** A projection is kept as a basis of its range or of
  its complement, so one of rank 2¹⁹ on 20 qubits, such as "qubit 5 is 0",
  needs 2¹⁹ vectors.
- **Numbers.** (|0⟩ + e^(iπ/4) |1⟩)/√2 has no complex rational multiple, so it
  is only approached.
- **Finite dimension.** The closed subspaces of an infinite-dimensional space
  are not modular, and the join is not associative there.
