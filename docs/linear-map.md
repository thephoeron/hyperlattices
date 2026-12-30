# Linear maps

Package: `hyperlattices/linear-map`, also exported from `hyperlattices`.

A **linear map** here takes a tensor product ℂ^(d₁) ⊗ … ⊗ ℂ^(dₘ) to itself. It
acts on the [projections](projection-hyperlattice.md) of that space and on their
states. It is kept as a sum of *terms*, and a term is a product of one matrix for each
factor it touches, with 1 on every other factor. So a map that touches two of
sixty-four qubits is as short as one that touches both of two.

**Exact, up to a number.** The entries are rationals and complex rationals. The
matrix [[1, 1], [1, −1]] is √2 times a unitary matrix, and √2 is not among them, but
it needs no scale here: a projection does not show it, and a state is scaled to trace 1.
What matters is that U\*U = *c* for some number *c* > 0, the
[`unitary-factor`](#unitary-factor-map) of the map. Where a map does need √2, as the gate T
does, it is a [`root-two-map`](#root-two-map).

**No gate has a name here.** This is linear algebra. Quantum gates, circuits and
measurement are planned in [OPEN-BLACKFIRE](https://github.com/thephoeron/open-blackfire),
on these maps.

The examples use one qubit and two:

```lisp
(defparameter *qubit* (make-projection-hyperlattice 2))

(defparameter *pair* (make-projection-hyperlattice '(2 2)))

(defparameter *zero* (projection-onto *qubit* '((1 0))))

(defparameter *plus* (projection-onto *qubit* '((1 1))))
```

## Making one

### `linear-map`

The class. A map prints the dimensions of its factors and the number of its terms.

### `make-linear-map` *factors terms*

*factors* is the list of the dimensions of the factors, or one dimension. *terms* is a
list of terms, and the map is their sum. A term is a list of conses of the position of
a factor, counted from 0, and a square matrix of its dimension. The term `()` is the
identity, and no terms at all are the map to 0.

The matrices are copied. Two matrices for one factor in one term, a position that
there is not, or a matrix of another size or with other numbers signal
[`hyperlattice-error`](conditions.md).

```lisp
(defparameter *hadamard* (make-linear-map 2 (list (list (cons 0 #2A((1 1) (1 -1)))))))
*hadamard*                         ; => #<LINEAR-MAP on 2, 1 term>
```

X on the second qubit when the first is 1 is a sum of two products. For the
projection P onto 1 it is 1 + P ⊗ (X − 1), and X with any number of controls has two
terms as well:

```lisp
(defparameter *controlled-x*
  (make-linear-map '(2 2) (list '()
                                (list (cons 0 #2A((0 0) (0 1)))
                                      (cons 1 #2A((-1 1) (1 -1)))))))
*controlled-x*                     ; => #<LINEAR-MAP on 2^2, 2 terms>
```

### `root-two-map`

The class of a map with a [`root-two-number`](root-two.md) in some matrix. `make-linear-map` makes one
when it is given such a number, and every function on this page but `transform-basis` takes it. It is no
`linear-map`, since it takes a vector of complex rationals to one that no encoding keeps.

```lisp
(defparameter *tee*                ; 1 on |0>, and e^(i pi/4) on |1>
  (make-linear-map 2 (list (list (cons 0 (make-array '(2 2)
                                                     :initial-contents
                                                     (list (list 1 0)
                                                           (list 0 (make-root-two-number
                                                                    0 #C(1/2 1/2))))))))))
*tee*                              ; => #<ROOT-TWO-MAP on 2, 1 term>
(unitary-factor *tee*)             ; => 1
```

### `linear-map-terms` *map*

The terms, as `make-linear-map` takes them. [`factor-dimensions`](tensor-train.md)
gives the factors.

```lisp
(linear-map-terms *hadamard*)      ; => (((0 . #2A((1 1) (1 -1)))))
(factor-dimensions *controlled-x*)  ; => (2 2)
```

### `place-linear-map` *map positions factors*

*map* on some of the factors of a larger space, with 1 on the others. *positions* lists
where its factors go, in their order, and *factors* is the list of all dimensions. So a
map is written once, on factors of its own, and used anywhere:

```lisp
(defparameter *placed* (place-linear-map *controlled-x* '(3 1) '(2 2 2 2)))
*placed*                           ; => #<LINEAR-MAP on 2^4, 2 terms>
(mapcar (lambda (term) (mapcar #'car term)) (linear-map-terms *placed*))  ; => (NIL (3 1))
```

The first qubit of `*controlled-x*`, the one that controls, is now the last of four. The
[`unitary-factor`](#unitary-factor-map) of *map* is computed once and kept, and each
placed map has it from the start.

A list of another length, a position twice or that there is not, or a factor of another
dimension signals [`hyperlattice-error`](conditions.md).

## Applying one

### `transform` *map object*

The image of *object*, which is one of these:

- **A projection.** The projection onto the image of its range. *map* must have a
  `unitary-factor`.
- **A structure with a state**, a
  [`projection-quantum-hyperlattice`](projection-hyperlattice.md) or a
  `projection-quantum-lattice`. A structure of the same class with the state
  K R K\*/tr(K R K\*), for the map K and the density matrix R, and that trace as a
  second value. *map* may be any map that does not take the state to 0.

The structure given stays as it was. A structure with no state has nothing to move,
since a map with a `unitary-factor` permutes its elements, and signals a `type-error`.

```lisp
(equal-elements-p *qubit* *plus* (transform *hadamard* *zero*))  ; => T
(defparameter *start* (make-projection-quantum-hyperlattice *pair* '((1 1 0 1 0))))
(defparameter *bell* (transform *controlled-x* *start*))
(schmidt-ranks *start*)            ; => (1)
(schmidt-ranks *bell*)             ; => (2)
(density-matrix *bell*)
;; => #2A((1/2 0 0 1/2) (0 0 0 0) (0 0 0 0) (1/2 0 0 1/2))
```

![Hasse diagram of the projections of a qubit along three axes, each with its image under Hadamard beside it: the rays of 0 and + change places, so do those of 1 and -, and those of +i and -i, while the least and the greatest element stay](assets/images/hasse/qubit-hadamard.svg)

The diagram has the image of each event beside it. 0 and 1 stay, and each pair of
orthogonal rays goes to another such pair.

**A map with √2** takes a structure with a state to a
[`root-two-quantum-hyperlattice`](projection-hyperlattice.md#states-with-the-root-of-2) or a
`root-two-quantum-lattice`, which gives the true probabilities. The events of the structure stay the
projections with complex rationals. So the image of one under such a map can be none of them, and
then it is refused:

```lisp
(defparameter *turned* (transform *tee* (make-projection-quantum-hyperlattice *qubit* '((1 1 1)))))
*turned*                           ; => #<ROOT-TWO-QUANTUM-HYPERLATTICE on 2 with a state of rank 1>
(probability *turned* *plus*)      ; => #<1/2+1/4*sqrt(2)>
(equal-elements-p *qubit* *zero* (transform *tee* *zero*))  ; => T
(transform *tee* *plus*)
;; signals SIMPLE-HYPERLATTICE-ERROR: The image of #<PROJECTION of rank 1 on 2> has the root of 2 in it, so it is no element of the structure.
```

**The second value** is the weight of the outcome. For a map with a `unitary-factor` it
is that factor. For a projection it is the probability of the event, and the state is
that of [`conditional-state`](projection-hyperlattice.md):

```lisp
(defparameter *second-is-1* (make-linear-map '(2 2) (list (list (cons 1 #2A((0 0) (0 1)))))))
(nth-value 1 (transform *second-is-1* *bell*))  ; => 1/2
(density-matrix (transform *second-is-1* *bell*))
;; => #2A((0 0 0 0) (0 0 0 0) (0 0 0 0) (0 0 0 1))
(transform *second-is-1* *start*)
;; signals SIMPLE-HYPERLATTICE-ERROR: #<LINEAR-MAP on 2^2, 1 term> takes the state of #<PROJECTION-QUANTUM-HYPERLATTICE on 2^2 with a state of rank 1> to 0.
```

### `transform-in-turn` *maps object*

The image of *object* under each of the list *maps*, one after another, the first of them
first. The result is that of `transform` for one map after another, in less time when there
are many. For a structure with a state the second value is the product of the traces, which
is tr(K R K\*) for the product K of all *maps*. No maps leave *object* as it is.

An element of *maps* is a linear map on the whole space of *object*, or a list of a linear
map on fewer factors and the position of each of them. The list stands for the map that
`place-linear-map` makes, and nothing is made. So a circuit is short to write:

```lisp
(defparameter *one-h* (make-linear-map 2 (list (list (cons 0 #2A((1 1) (1 -1)))))))
(defparameter *four* (make-projection-hyperlattice '(2 2 2 2)))
(multiple-value-list
 (transform-in-turn (list (list *one-h* 0) (list *controlled-x* 0 1)
                          (list *controlled-x* 1 2) (list *controlled-x* 2 3))
                    (make-projection-quantum-hyperlattice
                     *four* (product-vector *four* '((1 0) (1 0) (1 0) (1 0))))))
;; => (#<PROJECTION-QUANTUM-HYPERLATTICE on 2^4 with a state of rank 1> 2)
```

Something else in the list, a map on another space and maps that take the state to 0 signal
[`hyperlattice-error`](conditions.md). So does a projection for *object* when one of *maps*
has no `unitary-factor`.

### `transform-basis` *map basis*

The images of the vectors of *basis*, an encoded basis such as a
[tensor train](tensor-train.md). They are exact and in the same order, but not in
canonical form. A map of *k* terms gives cuts *k* times as large, and
[`canonical-form`](tensor-train.md) makes them as small as they can be. `transform`
does that by itself.

```lisp
(decode-basis (transform-basis *hadamard* (encode-basis 'tensor-train '(2) '((1 0) (0 1)))))
;; => ((1 1) (1 -1))
(transform-basis *controlled-x* (encode-product 'tensor-train '(2 2) '((1 1) (1 0))))
;; => #<TENSOR-TRAIN 1 vector in 2^2, cuts up to 2>
```

## Maps that keep everything

### `unitary-factor` *map*

The number *c* > 0 with U\*U = *c* for the map U, or NIL when there is none. The
matrix of U is never written out, so this works for any number of factors, as long as
the map has few terms. It is computed at the first call and kept.

```lisp
(unitary-factor *hadamard*)        ; => 2
(unitary-factor *controlled-x*)    ; => 1
(unitary-factor *second-is-1*)     ; => NIL
(unitary-factor (make-linear-map 2 (list (list (cons 0 #2A((#C(1 1) 1) (-1 #C(1 -1))))))))  ; => 3
```

The last one is no multiple of a unitary matrix with complex rational entries, since 3
is no sum of two squares of rationals. For a `root-two-map` the number may be a
[`root-two-number`](root-two.md).

A map U with a `unitary-factor` keeps the order, the meet, the span, the
orthocomplement and the superposition join. The probability of a moved event in the
moved state is the old one, and so is the Kirkwood–Dirac value of two:

```lisp
(defparameter *event* (tensor-product *zero* *plus*))
(list (probability *start* *event*)
      (probability *bell* (transform *controlled-x* *event*)))
;; => (1/4 1/4)
```

**[`homomorphism-p`](finite-hyperstructure.md) asks for less.** It looks at the join
and the meet, which every invertible linear map keeps. The map [[1, 1], [0, 1]] keeps
both, and takes the orthogonal |0⟩ and |1⟩ to |0⟩ and |0⟩ + |1⟩. So `transform` refuses
to move an event with it:

```lisp
(defparameter *shear* (make-linear-map 2 (list (list (cons 0 #2A((1 1) (0 1)))))))
(unitary-factor *shear*)           ; => NIL
(transform *shear* *zero*)
;; signals SIMPLE-HYPERLATTICE-ERROR: #<LINEAR-MAP on 2, 1 term> is no multiple of a unitary map, so it has no image of an event.
```

`homomorphism-p` also goes through a whole carrier, so on a projection hyperlattice it
signals [`not-enumerable`](conditions.md).

## Many factors

Hadamard on the first of 64 qubits and X on each of the others, controlled by the one
before, give the state |0…0⟩ + |1…1⟩, scaled, with no cut above 2:

```lisp
(defun after-chain (count)
  "The state of COUNT qubits after Hadamard on the first and a chain of controlled X."
  (let* ((factors (make-list count :initial-element 2))
         (space (make-projection-hyperlattice factors))
         (state (make-projection-quantum-hyperlattice
                 space (product-vector space (make-list count :initial-element '(1 0))))))
    (setf state (transform (make-linear-map factors (list (list (cons 0 #2A((1 1) (1 -1)))))) state))
    (loop for k from 1 below count
          do (setf state (transform (make-linear-map
                                     factors (list '() (list (cons (1- k) #2A((0 0) (0 1)))
                                                             (cons k #2A((-1 1) (1 -1))))))
                                    state)))
    state))
(defparameter *ghz* (after-chain 64))
*ghz*                              ; => #<PROJECTION-QUANTUM-HYPERLATTICE on 2^64 with a state of rank 1>
(reduce #'max (schmidt-ranks *ghz*))  ; => 2
(density-matrix (reduced-state *ghz* '(5 40)))
;; => #2A((1/2 0 0 0) (0 0 0 0) (0 0 0 0) (0 0 0 1/2))
```

The cost is set by the cuts. Maps that build no structure double them every two qubits
until nothing is saved over a plain list of numbers. [Tensor trains](tensor-train.md)
says what decides the size.

**`transform` looks only where the map acts.** It starts at the factors that the map
touches, and goes on to each side as far as something changes. For a map with a
`unitary-factor` the factors after the last one never change. A map that finds one qubit
in |0⟩ can change them all, and then they are all visited. [ROADMAP.md](https://github.com/thephoeron/hyperlattices/blob/main/ROADMAP.md)
has the proof that nothing is missed.

**Make a map once.** Next to that, making a map and finding its `unitary-factor` is much
of the work. `transform` asks for that number, and it is kept with the map and with every
map placed from it. The table has the milliseconds for a whole sequence of maps, the
middle one of three runs on one machine with SBCL 2.6.11, from
`tests/tools/map-times.lisp`. The first two columns have a new map for each step, the next
two each kind of map made once and placed, and the last one the same kinds in one call of
`transform-in-turn`:

| Sequence | Maps | 2.2.0, new | 2.3.0, new | 2.2.0, placed | 2.3.0, placed | 2.3.0, in turn |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Bell pair, 2 qubits | 2 | 0.10 | 0.08 | 0.009 | 0.005 | 0.003 |
| GHZ state, 64 qubits | 64 | 4.9 | 4.0 | 0.56 | 0.41 | 0.17 |
| Line cluster, 64 qubits | 127 | 5.2 | 5.4 | 0.85 | 0.74 | 0.18 |
| The same, then \|0⟩ found on each | 191 | 9.7 | 8.0 | 3.6 | 3.2 | 0.32 |
| Hadamard, Z and Hadamard on each of 64 qubits | 192 | 5.0 | 3.4 | 2.2 | 0.90 | 0.09 |
| Drawn maps, 8 qubits | 48 | 4.8 | 4.0 | 2.5 | 1.8 | 1.3 |
| Drawn maps, 10 qubits | 50 | 3.5 | 3.3 | 1.5 | 1.1 | 0.77 |
| GHZ state, 256 qubits, with every X controlled by the first | 256 | 160 | 22 | 139 | 4.9 | 0.41 |
| Drawn maps, 14 qubits | 84 | 16.1 | 10.9 | 11.9 | 7.3 | 5.6 |

The library does the step between two far qubits once when all the qubits between them have
equal cores, and adds fractions as whole numbers. The more qubits lie between, and the larger
the cuts are, the more that saves.

**Give many maps at once.** `transform` puts the cores of the state into a vector, and makes
a new state of it, for each map. `transform-in-turn` does that once for all of them. On many
qubits that is most of the work. It also joins maps, where the joined map has no more terms
than each of them: maps of one matrix each, and controlled gates that share their control or
their target. So a hundred controlled X with one control cross the qubits between them as
one map. A map is joined past others only when it shares no factor with them.

## An encoding of your own

An encoding needs a method on `transform-basis` for `linear-map` and its class, and
then `transform` works with it. It then makes all images and their canonical form, since
only the encodings of the library have a faster way. `unitary-factor` does not depend on the encoding.
