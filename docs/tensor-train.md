# Tensor trains

Package: `hyperlattices/tensor-train`, also exported from `hyperlattices`.

A **tensor train** keeps a list of vectors in a tensor product
ℂ^(d₁) ⊗ … ⊗ ℂ^(dₘ) as *m* small matrices, one for each factor. Physicists
call it a matrix product state. It is the first *encoding* of the projections
of a [projection hyperlattice](projection-hyperlattice.md), which needs no more
of an encoding than the generic functions on this page.

**Exact, with one form for each span.** The usual normal form of a train needs
square roots. This one takes the reduced row echelon form at each cut instead,
which stays in the rationals and complex rationals. The rows at a cut span a
space that depends only on the span of the vectors, and that space has one
echelon form. So two lists of vectors have the same span exactly when their
trains in [`canonical-form`](#canonical-form-basis) are equal. With one factor,
the train is the echelon matrix of the vectors.

**What decides the size.** The matrix of a factor has *r* rows and *d* *s*
columns, for the sizes *r* and *s* of the cuts to its left and right. A product
vector has cuts of size 1, and |0…0⟩ + |1…1⟩ cuts of size 2, however many
factors there are. A vector with no structure has cuts up to the square root of
the dimension, and its fractions grow as well, so there a plain list of numbers
is shorter: a [flat basis](flat-basis.md) is one. The order of the factors matters too: a train is small when parts
that depend on each other are near each other.

The examples use vectors of two and of forty qubits:

```lisp
(defparameter *pair* (encode-basis 'tensor-train '(2 2) '((1 0 0 1) (0 1 1 0) (1 1 1 1))))

(defparameter *forty* (make-list 40 :initial-element 2))

(defparameter *zeros* (encode-product 'tensor-train *forty* (make-list 40 :initial-element '(1 0))))

(defparameter *ones* (encode-product 'tensor-train *forty* (make-list 40 :initial-element '(0 1))))
```

## The class

### `tensor-train`

A list of vectors, printed with their number, the factors and the size of the
largest cut. Its name is also the name of the encoding.

```lisp
*pair*                             ; => #<TENSOR-TRAIN 3 vectors in 2^2, cuts up to 2>
*zeros*                            ; => #<TENSOR-TRAIN 1 vector in 2^40, cuts up to 1>
```

## Making and reading them

### `encode-basis` *encoding factors vectors*

The list *vectors* in *encoding*, the name of its class. *factors* is a list of
positive integers, and each vector a sequence of as many rationals or complex
rationals as their product, the index of the last factor changing fastest. A
vector of another length, or with another kind of number, signals
[`hyperlattice-error`](conditions.md).

### `encode-product` *encoding factors vectors*

The one vector that is the tensor product of *vectors*, one for each of
*factors*. It never lists the entries of the product, so it works for any number
of factors.

### `decode-basis` *basis*

The list of the vectors, each a list of all its entries.

```lisp
(decode-basis *pair*)              ; => ((1 0 0 1) (0 1 1 0) (1 1 1 1))
```

### `basis-size` *basis*

The number of vectors.

### `factor-dimensions` *object*

The list of the dimensions of the factors, of a train, a [linear map](linear-map.md), a
projection or a [projection hyperlattice](projection-hyperlattice.md).

```lisp
(basis-size *pair*)                ; => 3
(factor-dimensions *pair*)         ; => (2 2)
```

### `cut-sizes` *basis*

The size of the cut after each factor but the last. In canonical form it is the
least that any train of the span can have.

```lisp
(cut-sizes (encode-basis 'tensor-train '(2 2 2) '((1 0 0 0 0 0 0 1))))  ; => (2 2)
```

### `write-basis` *basis sink*

Send the train to the function *sink*, one octet at a call: a format number, the
factors, the number of vectors and the cuts, and then the matrices from left to
right. Numbers take seven bits an octet, so small ones take one octet.

### `read-basis` *encoding source*

The train that `write-basis` sent, from the function *source*, which returns
the next octet at each call. A stream of another format signals
`hyperlattice-error`.

```lisp
(defparameter *octets* '())
(write-basis *ones* (lambda (octet) (push octet *octets*)))
(length *octets*)                  ; => 402
(let ((octets (reverse *octets*)))
  (basis-equal-p *ones* (read-basis 'tensor-train (lambda () (pop octets)))))
;; => T
```

## Operations

### `canonical-form` *basis*

The train that depends on the span of *basis* alone. Vectors that depend on
others are dropped.

```lisp
(canonical-form *pair*)            ; => #<TENSOR-TRAIN 2 vectors in 2^2, cuts up to 2>
(decode-basis (canonical-form *pair*))  ; => ((1 0 0 1) (0 1 1 0))
```

### `basis-equal-p` *first second*

True when two trains in canonical form have the same span.

### `append-bases` *first second*

The vectors of *first* followed by those of *second*.

### `combine-basis` *weights basis*

One vector for each row of the matrix *weights*: the sum of the vectors of
*basis* with that row as their weights.

### `inner-products` *first second*

The matrix of the inner products of the vectors of *first*, one for each row,
with those of *second*, conjugate linear in the first.

```lisp
(defparameter *both* (append-bases *zeros* *ones*))
(defparameter *ghz* (canonical-form (combine-basis #2A((1 1)) *both*)))
*ghz*                              ; => #<TENSOR-TRAIN 1 vector in 2^40, cuts up to 2>
(inner-products *both* *ghz*)      ; => #2A((1) (1))
(inner-products *ghz* *ghz*)       ; => #2A((2))
```

### `tensor-basis` *first second*

The tensor product of each vector of *first* with each of *second*. The factors
of *first* come before those of *second*.

```lisp
(decode-basis (tensor-basis (encode-basis 'tensor-train '(2) '((1 2)))
                            (encode-basis 'tensor-train '(3) '((1 0 0) (0 1 1)))))
;; => ((1 0 0 2 0 0) (0 1 1 0 2 2))
```

### `split-basis` *basis count*

Two trains: one for the factors before *count*, and one for the others. With *r*
vectors in the second, vector *i* of *basis* is the sum over *k* of the tensor
product of vector *i r* + *k* of the first and vector *k* of the second.

```lisp
(mapcar #'decode-basis
        (multiple-value-list (split-basis (encode-basis 'tensor-train '(2 2) '((1 2 1 2))) 1)))
;; => (((1 1)) ((1 2)))
(mapcar #'decode-basis
        (multiple-value-list (split-basis (encode-basis 'tensor-train '(2 2) '((1 0 0 1))) 1)))
;; => (((1 0) (0 1)) ((1 0) (0 1)))
```

### `transform-basis` *map basis*

The images of the vectors of *basis* under a linear map. See
[linear maps](linear-map.md).

## An encoding of your own

Define a class, and methods for it on `encode-basis`, `encode-product` and
`read-basis` (on `(eql 'name)` for its name) and on the other functions of this
page. `cut-sizes` is for trains, and a flat basis makes one to answer it. Then
`(make-projection-hyperlattice factors :encoding 'name)` uses it for every
operation. [`transform`](linear-map.md) and [`draw-values`](projection-hyperlattice.md#draw-values-structure-positions-number-split)
need a method on `transform-basis` as well, and go through the whole basis with it. The
two encodings of the library have faster ways of their own. Two
trains of one span must be told apart from every other by
`basis-equal-p` after `canonical-form`, and by the octets of `write-basis`.
