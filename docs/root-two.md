# Exact numbers with √2

Package: `hyperlattices/root-two`, also exported from `hyperlattices`.

Every number in this library is exact. Rationals and complex rationals go a long way with
quantum states, since a projection doesn't show how long a vector is. But some gates need more. The
gate T multiplies |1⟩ by e^(iπ/4) = (1 + i)/√2, and no multiple of T has only complex rationals.

So there is one more kind of number here: *p* + *q*√2, for complex rationals *p* and *q*. Such numbers
can be added, multiplied and divided, and stay of that form. They are in the entries of a
[linear map](linear-map.md#root-two-map), in those of a
[density matrix](projection-hyperlattice.md#states-with-the-root-of-2), and in the
probabilities that follow from it.

**A number without √2 is an ordinary one.** The functions below take rationals, complex
rationals and the new numbers alike, and return a new one only where the result needs √2, as
Common Lisp returns a rational for `(* #C(0 1) #C(0 1))`.

```lisp
(defparameter *x* (make-root-two-number 1/2 1/4))
*x*                                ; => #<1/2+1/4*sqrt(2)>
(exact-product *x* *x*)            ; => #<3/8+1/4*sqrt(2)>
(exact-product (make-root-two-number 1 1) (make-root-two-number -1 1))  ; => 1
(exact-float *x*)                  ; => 0.8535533905932737d0
```

**`+` and `=` don't take them.** Common Lisp's own functions are closed to new kinds of numbers, and
signal a `type-error`. `equalp` tells two equal ones apart, so compare with `exact-equal-p`.

## The class

### `root-two-number`

*p* + *q*√2 with *q* other than 0. It prints as above, and can't be read back.

### `make-root-two-number` *rational-part root-part*

The number *rational-part* + *root-part* √2, for two rationals or complex rationals. It is
*rational-part* itself when *root-part* is 0. A float is a `type-error`, here and in every function
on this page.

```lisp
(make-root-two-number 3 0)         ; => 3
(make-root-two-number 0 #C(1/2 1/2))  ; => #<#C(1/2 1/2)*sqrt(2)>
```

The second is e^(iπ/4).

### `exact-rational-part` *number*

*p*. That of an ordinary number is the number.

### `exact-root-part` *number*

*q*, which is 0 for an ordinary number.

## Arithmetic

### `exact-sum` *x y*

### `exact-difference` *x y*

### `exact-product` *x y*

### `exact-quotient` *x y*

*y* may be anything but 0, which signals `division-by-zero`.

### `exact-conjugate` *x*

The complex conjugate. √2 is real.

```lisp
(exact-quotient 1 (make-root-two-number 1 1))  ; => #<-1+1*sqrt(2)>
(exact-sum *x* (exact-difference 1 *x*))       ; => 1
(exact-conjugate (make-root-two-number 0 #C(1/2 1/2)))  ; => #<#C(1/2 -1/2)*sqrt(2)>
```

## Comparing

### `exact-equal-p` *x y*

True when both numbers are the same.

### `exact-sign` *x*

−1, 0 or 1 for a real number. It is found in integers, so it is right however near to 0 the number
is.

### `exact-less-p` *x y*

True when *x* < *y*, for two real numbers.

### `exact-floor` *x*

The greatest integer that is at most the real number *x*, and what is left.

```lisp
(exact-equal-p *x* (exact-quotient (make-root-two-number 2 1) 4))  ; => T
(exact-sign (make-root-two-number 665857 -470832))  ; => 1
(exact-float (make-root-two-number 665857 -470832))  ; => 7.509119826032946d-7
(exact-less-p *x* 17/20)           ; => NIL
(values (exact-floor (exact-product 1000 *x*)))  ; => 853
```

## Showing

### `exact-float` *x* `&optional` *prototype*

A float near *x*, or a complex number of two floats, in the format of *prototype*, a double float
unless it is given. The two parts may nearly cancel, and it still has all its digits. The library
computes nothing with floats, so this is for a reader or a plot.

```lisp
(exact-float *x* 1f0)              ; => 0.8535534
```
