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
not a published definition. It is an orthomodular hyperlattice with infinitely many
elements. The roadmap has the proof, and says in what sense its
events, states and dynamics are those of quantum mechanics.

![Hasse diagram of the projections of a qubit along three axes, with those in the join of the rays of 0 and 1 marked: the rays of +, -, +i and -i, and the greatest element](assets/images/hasse/qubit-projections.svg)

These are eight of the projections of a qubit. The marked ones are in
|0⟩ ∨ |1⟩: every superposition of the two, and the identity.

**Computed, not listed.** The other types of this library list their elements. This
one has infinitely many, so it computes an operation when it is asked for.
[`elements`](finite-hyperstructure.md), `cardinality` and every other function that
goes through a whole carrier signal [`not-enumerable`](conditions.md). The join is a set that it can test, with
[`in-join-p`](finite-hyperstructure.md), but not list. No constructor checks an
axiom, since they hold for every dimension.

**Exact.** The entries of vectors are rationals and complex rationals, such as
`#C(3/5 4/5)`. Vectors need not be normalized, so |+⟩ is `(1 1)`.

**The classes** are types of the hierarchy like any other. The projections with the
superposition join are an [`orthomodular-hyperlattice`](orthomodular-hyperlattice.md),
and those with the span an [`orthomodular-lattice`](ortholattice.md). With a density
matrix they are a
[`decoherence-quantum-hyperlattice`](quantum-hyperlattice.md) and a
[`decoherence-quantum-lattice`](quantum-lattice.md). The two joins differ, so neither
kind is a subclass of the other. What they share, the order, the meet and the
orthocomplement, is in the abstract class `projection-structure`:

```
projection-structure
├── projection-hyperlattice                 also under orthomodular-hyperlattice
│   ├── projection-quantum-hyperlattice     also under decoherence-quantum-hyperlattice
│   └── root-two-quantum-hyperlattice       also under decoherence-quantum-hyperlattice
└── projection-lattice                      also under orthomodular-lattice
    ├── projection-quantum-lattice          also under decoherence-quantum-lattice
    └── root-two-quantum-lattice            also under decoherence-quantum-lattice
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

### `projection-structure`

All projections on a space, whatever their join is. Abstract: a method on it runs for
all six classes below. It is a [`poset`](poset.md).

```lisp
(typep *qubit* 'orthomodular-hyperlattice)     ; => T
(typep (make-projection-lattice 2) 'lattice)   ; => T
(typep (make-projection-lattice 2) 'projection-hyperlattice)  ; => NIL
(handler-case (elements *qubit*)
  (not-enumerable () :not-enumerable))
;; => :NOT-ENUMERABLE
```

### `projection-hyperlattice`

All projections on a space, with the superposition join.

### `projection-lattice`

The same projections, with the span for a single-valued join: a modular
ortholattice.

### `projection-quantum-hyperlattice`

A projection hyperlattice with a state. See [states](#states).

### `projection-quantum-lattice`

A projection lattice with a state.

### `root-two-quantum-hyperlattice`

A projection hyperlattice with a state that may have √2 in it. See
[below](#states-with-the-root-of-2).

### `root-two-quantum-lattice`

The same for a projection lattice.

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
[`tensor-train`](tensor-train.md) unless given. [`flat-basis`](flat-basis.md) is for up to about
25 qubits that all depend on each other.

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

![Hasse diagram of the projections of a qubit along three axes with their probabilities in the state with the amplitudes 3/5 and 4i/5: 9/25 and 16/25 along z, 1/2 and 1/2 along x, 49/50 and 1/50 along y](assets/images/hasse/qubit-state.svg)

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

[`transform`](linear-map.md) moves a state, or a projection, by a linear map, such as a
unitary matrix on one factor.

### States with the root of 2

A density matrix may have entries *p* + *q*√2, each a [`root-two-number`](root-two.md).
`make-projection-quantum-hyperlattice` takes them in a matrix, in the weights and in the vectors of a
mixture, and [`transform`](linear-map.md#root-two-map) makes them with a map such as the gate T. The
structure is then a `root-two-quantum-hyperlattice`, or a `root-two-quantum-lattice`.

Every function on this page has a method for them, and returns the true value: a rational or a complex
rational where it is one, and a `root-two-number` where it needs √2.

```lisp
;; e^(i pi/4)
(defparameter *omega* (make-root-two-number 0 #C(1/2 1/2)))
(defparameter *turned* (make-projection-quantum-hyperlattice *qubit* (list (list 1 1 *omega*))))
*turned*                           ; => #<ROOT-TWO-QUANTUM-HYPERLATTICE on 2 with a state of rank 1>
(probability *turned* *zero*)      ; => 1/2
(probability *turned* *plus*)      ; => #<1/2+1/4*sqrt(2)>
(decoherence *turned* *zero* *plus*)  ; => #<1/4+#C(1/8 -1/8)*sqrt(2)>
(purity *turned*)                  ; => 1
(density-matrix *turned*)
;; => #2A((1/2 #<#C(1/4 -1/4)*sqrt(2)>) (#<#C(1/4 1/4)*sqrt(2)> 1/2))
```

- **The events are the same as without √2**, the projections with complex rational entries. So the least
  event that is certain can have a larger rank than the state. Here it is 1, since no ray of complex
  rationals is that of the state.
- **[`equal-states-p`](#equal-states-p-first-second) compares the density matrices**, whatever the two
  classes are. Eight gates T are 1, and the state after them is equal to the one before, though its class
  still says that it may have √2 in it.
- **The state has a class of its own**, and is no `projection-quantum-hyperlattice`. A method that you
  write for that class doesn't run for it, and so can't take part of a number for the whole.
- **`split` gets the true probabilities** in [`draw-values`](#draw-values-structure-positions-number-split),
  so use the functions on [exact numbers](root-two.md) in it.

```lisp
(projection-rank (state-support *turned*))  ; => 2
(let ((state *turned*) (tee (make-linear-map 2 `(((0 . ,(make-array '(2 2) :initial-contents
                                                          `((1 0) (0 ,*omega*)))))))))
  (loop repeat 8 do (setf state (transform tee state)))
  (equal-states-p state *turned*))
;; => T
```

## Composites

The composite of two systems is the projection hyperlattice of the tensor
product of their spaces. Its events and states include all the entangled ones,
which no combination of finite [quantum lattices](quantum-lattice.md) in this
library has.

![Hasse diagram of events of two qubits with their probabilities in the Bell state 00 + 11, scaled, with those in the join of 00 and 11 marked: the Bell events P+ and P- and the event E that both bits are equal](assets/images/hasse/two-qubits.svg)

Ten events of two qubits, with their probabilities in the Bell state
|00⟩ + |11⟩, scaled. *P+* and *P−* are the events |00⟩ ± |11⟩, *E* says that both
bits are equal and *A0* that the first is 0. The marked ones are in the join of
the product events 00 and 11.

### `tensor-product` *first second*

The composite of two of a kind, with the factors of *first* before those of
*second*:

- **Two structures** give the projections on the product of the spaces.
- **Two structures with states** give it with the product of the states, which
  describes independent systems: *s* and D multiply.
- **Two projections** *p* and *q* give the event *p* ⊗ *q*, "*p* of the first
  system and *q* of the second". With the [`top`](finite-hyperstructure.md) of a
  system for one of them, it is an event of the other alone.

Structures with different kinds of join, or of which only one has a state,
signal [`hyperlattice-error`](conditions.md).

```lisp
(defparameter *pair* (tensor-product *qubit* *qubit*))
*pair*                             ; => #<PROJECTION-HYPERLATTICE on 2^2>
(defparameter *bell* (make-projection-quantum-hyperlattice *pair* '((1 1 0 0 1))))
(probability *bell* (tensor-product *zero* *zero*))       ; => 1/2
(probability *bell* (tensor-product *zero* *one*))        ; => 0
(probability *bell* (tensor-product *zero* (top *qubit*)))  ; => 1/2
(in-join-p *pair* (state-support *bell*) (tensor-product *zero* *zero*) (tensor-product *one* *one*))
;; => T
```

The outcomes 1 and −1 along two axes with cosine *c* and sine *s* have the
correlation that quantum mechanics gives them, and the four of the CHSH
inequality add up to more than 2, the most that shared chance allows:

```lisp
(defun correlation (state axis-1 axis-2)
  "The mean product of the outcomes along two axes, each a list of a cosine and a sine."
  (flet ((up (axis) (projection-onto *qubit* (list (list (+ 1 (first axis)) (second axis))))))
    (let* ((p (up axis-1)) (q (up axis-2))
           (p* (orthocomplement *qubit* p)) (q* (orthocomplement *qubit* q)))
      (- (+ (probability state (tensor-product p q)) (probability state (tensor-product p* q*)))
         (probability state (tensor-product p q*)) (probability state (tensor-product p* q))))))
(let ((z '(1 0)) (x '(0 1)) (u '(20/29 21/29)) (v '(20/29 -21/29)))
  (+ (correlation *bell* z u) (correlation *bell* z v)
     (correlation *bell* x u) (- (correlation *bell* x v))))
;; => 82/29
```

82/29 is about 2.8276, just below 2√2, which no quantum state exceeds. The axes
that reach 2√2 need √2. A state with it reaches 2√2 at axes that don't, those of the matrices X and Y
for both qubits:

```lisp
(defparameter *bell-turned*
  (make-projection-quantum-hyperlattice *pair* (list (list 1 1 0 0 *omega*))))
(let ((x *plus*) (y (projection-onto *qubit* '((1 #C(0 1)))))
      (sum 0))
  (flet ((add (sign p q)
           (setf sum (exact-sum sum (exact-product sign (probability *bell-turned*
                                                                     (tensor-product p q)))))))
    (loop for (p q sign) in (list (list x x 1) (list x y 1) (list y x 1) (list y y -1))
          for not-p = (orthocomplement *qubit* p)
          for not-q = (orthocomplement *qubit* q)
          do (add sign p q)
             (add sign not-p not-q)
             (add (- sign) p not-q)
             (add (- sign) not-p q)))
  sum)
;; => #<2*sqrt(2)>
```

### `reduced-state` *structure positions*

The state of a part of the system: a structure on the factors at *positions*
alone, an increasing list counted from 0. The rest is traced out, whole runs of
factors at a time, so the cost depends on the cuts and not on the dimension.

```lisp
(density-matrix (reduced-state *bell* '(0)))  ; => #2A((1/2 0) (0 1/2))
(density-matrix (reduced-state (conditional-state *bell* (tensor-product *zero* (top *qubit*))) '(1)))
;; => #2A((1 0) (0 0))
(reduced-state *ghz-state* '(5 40))  ; => #<PROJECTION-QUANTUM-HYPERLATTICE on 2^2 with a state of rank 2>
```

For one qubit among many, ask the reduced state: *p* ⊗ 1 on 64 qubits has a rank
of 2⁶³ and can't be kept.

### `draw-values` *structure positions number split*

What *number* measurements find, each of them in the state of *structure*, when each looks at
the value of every factor at *positions*, an increasing list counted from 0. The values 0, 1
and so on stand for the basis vectors of a factor. The result is a list of conses of a list of
values and of how many measurements found it, in increasing order. The structure keeps its
state.

No chance is in the library, so *split* brings it. It is a function of a positive integer *n*
and a list of probabilities, exact and with the sum 1, and returns how many of *n* independent
draws find each value. This one takes the exact share of each value, which works when these
are whole numbers, and shows the probabilities:

```lisp
(defun exact-shares (n probabilities)
  "The part of N for each of PROBABILITIES."
  (loop for p in probabilities collect (* n p)))

(draw-values *bell* '(0 1) 1000 #'exact-shares)     ; => (((0 0) . 500) ((1 1) . 500))
(draw-values *ghz-state* '(5 40) 10 #'exact-shares)  ; => (((0 0) . 5) ((1 1) . 5))
```

and this one draws, for any number of values:

```lisp
(defun drawn-shares (n probabilities)
  "How many of N draws with RANDOM find each value of PROBABILITIES."
  (let ((counts (make-list (length probabilities) :initial-element 0))
        (common (reduce #'lcm probabilities :key #'denominator)))
    (loop repeat n
          do (loop with left = (random common)
                   for p in probabilities
                   for k from 0
                   do (decf left (* common p))
                   when (minusp left) do (incf (nth k counts)) and return nil))
    counts))

(reduce #'+ (draw-values *bell* '(0 1) 1000 #'drawn-shares) :key #'cdr)  ; => 1000
```

*split* is called only where more than one value is possible, for the first factor first. A
thousand measurements that all find the same are as much work as one.

### `schmidt-ranks` *object*

For a pure state or a ray, the Schmidt rank at the cut after each factor but the
last. It is entangled across a cut exactly when that is more than 1. Any other
rank signals `hyperlattice-error`, and whether a mixed state is entangled is not
answered here.

```lisp
(schmidt-ranks *bell*)             ; => (2)
(schmidt-ranks (tensor-product *plus* *zero*))  ; => (1)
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
  no structure. A [flat basis](flat-basis.md) is such a list.
- **Events of middle rank.** A projection is kept as a basis of its range or of
  its complement, so one of rank 2¹⁹ on 20 qubits, such as "qubit 5 is 0",
  needs 2¹⁹ vectors. Its probability is that of |0⟩ in the
  [`reduced-state`](#reduced-state-structure-positions) of that qubit.
- **Numbers.** The entries of a state are complex rationals, with √2 where a state needs it. A turn
  by e^(iπ/8), or a rotation by an angle that is no multiple of 45°, needs other roots, so it is only
  approached. An event has complex rationals alone: the ray of (|0⟩ + e^(iπ/4) |1⟩)/√2 is a
  state here and no event.
- **Finite dimension.** The closed subspaces of an infinite-dimensional space
  are not modular, and the join is not associative there.
