# Hyperlattices

Package: `hyperlattices/hyperlattice`, also exported from `hyperlattices`.

If you know algebraic data types, think of a lattice as an abstract type
*L* with two binary operations and a few laws, much as a monoid is a type
with one operation and its laws: join (∨) gives the least element above
both arguments, and meet (∧) the greatest element below both. A
**hyperlattice** keeps the meet, but lets the join return a non-empty
*set* of elements instead of one:

```
join : L × L → NonEmptySet(L)    ; a hyperoperation
meet : L × L → L
```

Formally, a **join hyperlattice** (Konstantinidou and Mittas, 1977) is a
set with a hyperoperation ∨ into the non-empty subsets and an ordinary
operation ∧ such that, for all *x*, *y*, *z*:

1. *x* ∈ *x* ∨ *x* and *x* ∧ *x* = *x*
2. (*x* ∨ *y*) ∨ *z* = *x* ∨ (*y* ∨ *z*) and (*x* ∧ *y*) ∧ *z* = *x* ∧ (*y* ∧ *z*)
3. *x* ∨ *y* = *y* ∨ *x* and *x* ∧ *y* = *y* ∧ *x*
4. *x* ∈ *x* ∧ (*x* ∨ *y*) and *x* ∈ *x* ∨ (*x* ∧ *y*)

The meet orders it: *x* ≤ *y* when *x* ∧ *y* = *x*. These are the four axioms as Soltani Lashkenari and Davvaz (2017)
restate them. Konstantinidou and Mittas add a fifth, *x* ∈ *x* ∨ *y*
implies *x* ∧ *y* = *y*; Kehayopulu (2019) argues that it is better
treated as an additional property, and the library does so (see
[`konstantinidou-mittas-p`](finite-hyperstructure.md#axioms)). With a commutative
join and meet it says the same as *strong*: *y* ∈ *x* ∨ *y* only when *x* ≤ *y*.

The class `hyperlattice` is a subclass of
[`superlattice`](superlattice.md) and of [`poset`](poset.md). Under it are
[`strong-hyperlattice`](strong-hyperlattice.md), which `make-hyperlattice` makes
unless told otherwise, and with it [`lattice`](lattice.md). The package exports the
class, its constructor and one example.

## The class

### `hyperlattice`

A join hyperlattice: a superlattice whose meet is single-valued. Its
required axioms are a superlattice's and `:meet-single-valued`. Its join need not
agree with its order.

### `make-hyperlattice` *elements join meet* `&key` *test check strong extra-axioms*

Make a [`strong-hyperlattice`](strong-hyperlattice.md) on *elements*, or with
*strong* `nil` a `hyperlattice`, whose join need not agree with its order. *join*
returns a list of elements, *meet* returns one element. *extra-axioms* may name more
conditions to require. *test* and *check* are as for
[`make-superlattice`](superlattice.md).

On 0, 1 and 2, with the meet `min` and the join of *x* and *y* every
element at or above `max(x, y)`:

```lisp
(defparameter *u*
  (make-hyperlattice '(0 1 2)
                     (lambda (a b) (loop for x from (max a b) to 2 collect x))
                     #'min))

(join-set *u* 0 1)                 ; => (1 2)
(join-set *u* 1 1)                 ; => (1 2)
(meet *u* 1 2)                     ; => 1
(type-of *u*)                      ; => STRONG-HYPERLATTICE
```

1 ∨ 1 = {1, 2}, which contains 1, as idempotence asks. This structure is
the [upset hyperlattice](lattice.md) of the chain 0 < 1 < 2.

With the join {0, 1} for every pair of 0 and 1, the four axioms hold. But
0 ∈ 1 ∨ 0, and 1 ≤ 0 doesn't hold, so it has to be asked for:

```lisp
(make-hyperlattice '(0 1) (constantly '(0 1)) #'min)
;; signals AXIOM-VIOLATION: Axiom :STRONG (if y is in x join y, then x meet y = x) fails for 1, 0.
(type-of (make-hyperlattice '(0 1) (constantly '(0 1)) #'min :strong nil))
;; => HYPERLATTICE
```

### `lashkenari-davvaz-hyperlattice`

The three-element join hyperlattice of Example 3 in Soltani Lashkenari
and Davvaz (2017), on `:a`, `:b` and `:c`, with *b* ∨ *c* = {*a*, *b*,
*c*}. It satisfies the four axioms, but it is neither strong nor
Konstantinidou–Mittas, so it is of class `hyperlattice`. The extracted text of the paper prints
*c* ∧ *b* = *b*, which contradicts *b* ∧ *c* = *a* and commutativity; the
library uses *c* ∧ *b* = *a*.

```lisp
(defparameter *h* (lashkenari-davvaz-hyperlattice))

(join-set *h* :b :c)               ; => (:A :B :C)
(meet *h* :c :b)                   ; => :A
(valid-p *h*)                      ; => T
(valid-p *h* :axioms '(:konstantinidou-mittas))  ; => NIL
```

## Methods

### `direct-product` *first second* `&key` *check*

The method on `hyperlattice` × `hyperlattice`: the direct product as for
[superlattices](superlattice.md), made a hyperlattice. It runs for a
hyperlattice that isn't strong and a lattice too, since a lattice is a hyperlattice.
Two strong ones have a [method of their own](strong-hyperlattice.md).

```lisp
(type-of (direct-product *h* (chain-lattice 2)))   ; => HYPERLATTICE
(join-set (direct-product *h* (chain-lattice 2)) '(:b . 0) '(:c . 1))
;; => ((:A . 1) (:B . 1) (:C . 1))
```

## Sources

As listed in the README's references:

- M. Konstantinidou and J. Mittas, "An introduction to the theory of
  hyperlattices", *Math. Balkanica* 7 (1977) 187–193.
- A. Soltani Lashkenari and B. Davvaz, *An. Şt. Univ. Ovidius Constanţa*
  25(2) (2017).
- N. Kehayopulu, "Correction to the article 'An introduction to the
  theory of hyperlattices'", *Eur. J. Pure Appl. Math.* 12(2) (2019)
  252–269.
- S. Rasouli and B. Davvaz, "Lattices derived from hyperlattices", *Comm.
  Algebra* 38 (2010) 2720–2737: strong hyperlattices.
