# Flat bases

Package: `hyperlattices/flat-basis`, also exported from `hyperlattices`.

A **flat basis** keeps a list of vectors in a tensor product with every entry. It is the second
*encoding* of the projections of a [projection hyperlattice](projection-hyperlattice.md), beside
[tensor trains](tensor-train.md), and has a method for each generic function that is documented
there. Name it to use it:

```lisp
(defparameter *space* (make-projection-hyperlattice '(2 2 2) :encoding 'flat-basis))
(defparameter *ghz* (make-projection-quantum-hyperlattice *space* '((1 1 0 0 0 0 0 0 1))))
(probability *ghz* (projection-onto *space* '((1 0 0 0 0 0 0 0))))  ; => 1/2
(state-support *ghz*)              ; => #<PROJECTION of rank 1 on 2^3>
```

Every result is exact, and is the same as with tensor trains. Even the basis of a projection is:
both encodings keep the reduced row echelon form of its vectors.

## When to use it

**Its size is that of the space**, whatever the vectors are. A vector of *n* qubits takes
16 · 2ⁿ octets: 16 MB for 20 qubits, 0.5 GB for 25, and as much again while a map acts. A tensor train can be far smaller, or, when
every qubit depends on every other, larger and much slower. So a train is for many qubits and
shallow circuits, and a flat basis for deep circuits on few qubits.

Here are the times of [`transform-in-turn`](linear-map.md#transform-in-turn-maps-object) for layers
of a Hadamard matrix on each qubit and *n*/3 maps on three drawn qubits, each with −1 for the
values 1, 1, 1 and 1 for all others (milliseconds, SBCL 2.6.11 on Linux):

| Qubits | Layers | Tensor train | Flat basis |
| ---: | ---: | ---: | ---: |
| 10 | 2 | 0.2 | 0.5 |
| 10 | 4 | 1.5 | 0.7 |
| 10 | 8 | 13 | 1.5 |
| 10 | 16 | 820 | 3.3 |
| 16 | 2 | 3.4 | 15 |
| 16 | 4 | 40 | 25 |
| 16 | 8 | over 12,000 | 41 |
| 16 | 16 | over 12,000 | 81 |
| 20 | 2 | 1.8 | 340 |
| 20 | 4 | 165 | 620 |
| 20 | 8 | over 12,000 | 1,140 |
| 20 | 16 | over 12,000 | 2,230 |

**Mixed states** take a vector for each dimension of the support. A projection onto more than half
of the space is kept by its complement, as with trains.

## The class

### `flat-basis`

A list of vectors, printed with their number and the factors. Its name is also the name of the
encoding.

```lisp
(defparameter *listed* (encode-basis 'flat-basis '(2 2) '((1/2 0 0 #C(0 1/2)) (0 1 1 0))))
*listed*                           ; => #<FLAT-BASIS 2 vectors in 2^2>
(decode-basis *listed*)            ; => ((1/2 0 0 #C(0 1/2)) (0 1 1 0))
(decode-basis (canonical-form *listed*))  ; => ((1 0 0 #C(0 1)) (0 1 1 0))
(inner-products *listed* *listed*) ; => #2A((1/2 0) (0 2))
```

A space of more than 2³⁰ dimensions signals [`hyperlattice-error`](conditions.md), since a vector
in it has too many entries to list.

```lisp
(handler-case (make-projection-quantum-hyperlattice
               (make-projection-hyperlattice (make-list 40 :initial-element 2)
                                             :encoding 'flat-basis)
               '((1 1)))
  (hyperlattice-error () :refused))  ; => :REFUSED
```

## Whole numbers in machine words

A vector is one positive rational times whole numbers, the real and the imaginary parts of its
entries. While none is above 2⁴⁴ they are kept in arrays of 64-bit words, which need no memory of
their own for each number. Before a linear map is applied, the largest entry that it could make is
known from the largest that there is. If that may be above 2⁴⁴, all entries are divided by their
greatest common divisor, and if that is not enough, the vector goes on with integers of any size,
which are slower and as exact. So nothing overflows and nothing is rounded.
[ROADMAP.md](https://github.com/thephoeron/hyperlattices/blob/main/ROADMAP.md#every-entry-in-machine-words)
has the proof.

The numbers stay small in circuits of matrices with the entries 0, ±1 and ±i, up to a common
factor. Rotations by an angle with a rational tangent make them longer with each step.

---

Written by Claude (Anthropic), orchestrated by "the Phoeron" Colin J.E. Lupton, who
maintains the library.

Back to the [documentation index](index.md).
