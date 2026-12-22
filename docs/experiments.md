# Experiments

Things to try at the REPL: small explorations that show what the library
can tell you, and a few places where the mathematics is more interesting
than it first looks. Each one runs in a second or two. Every result below
was run against the library on SBCL by `tests/tools/examples.lisp`, like
the examples on the other pages.

The code runs in a package that uses `common-lisp` and `hyperlattices`:

```
(defpackage #:demo (:use #:common-lisp #:hyperlattices))
(in-package #:demo)
```

## Divisors, and when they are Boolean

The divisors of *n*, ordered by divisibility, form a lattice with the
least common multiple as join and the greatest common divisor as meet. It
is always distributive. When is it Boolean?

```lisp
(defun divisors (n)
  (make-lattice (loop for d from 1 to n when (zerop (mod n d)) collect d) #'lcm #'gcd))

(every #'distributive-p (mapcar #'divisors '(12 30 36 60)))  ; => T

(loop for n from 1 to 30 when (boolean-p (divisors n)) collect n)
;; => (1 2 3 5 6 7 10 11 13 14 15 17 19 21 22 23 26 29 30)
```

Those are the square-free numbers. A divisor lattice is the product of
one chain for each prime, as long as its prime's exponent plus one, and a
chain longer than two elements has an element with no complement:

```lisp
(complements (divisors 12) 2)      ; => NIL
(isomorphic-p (divisors 12) (direct-product (chain-lattice 3) (chain-lattice 2)))
;; => T
```

## Three ways to draw the diamond

M₃, the diamond, turns up in places that look unrelated. The subspaces
of the plane over the field with two elements are the zero space, three
lines and the whole plane. With the vectors as the integers 0 to 3 and
addition as `logxor`, a subspace is a set of vectors closed under
`logxor`:

```lisp
(defun subspace-p (set)
  (and (member 0 set)
       (every (lambda (u) (every (lambda (v) (member (logxor u v) set)) set)) set)))

(defparameter *subspaces*
  (remove-if-not #'subspace-p
                 (loop for mask below 16
                       collect (loop for v below 4 when (logbitp v mask) collect v))))

*subspaces*                        ; => ((0) (0 1) (0 2) (0 3) (0 1 2 3))

(isomorphic-p (lattice-from-order *subspaces* #'subsetp) (diamond-lattice))
;; => T
```

So do the partitions of a three-element set, ordered by refinement:

```lisp
(defun partitions (set)
  (if (null set)
      (list '())
      (loop for p in (partitions (rest set))
            append (cons (cons (list (first set)) p)
                         (loop for i below (length p)
                               collect (loop for block in p for j from 0
                                             collect (if (= i j) (cons (first set) block) block)))))))

(defun refines-p (p q)
  (every (lambda (block) (some (lambda (other) (subsetp block other)) q)) p))

(isomorphic-p (lattice-from-order (partitions '(1 2 3)) #'refines-p) (diamond-lattice))
;; => T
```

M₃ is modular but not distributive. The partitions of a four-element set
are not even modular. The witness is a triple (*x* *y* *z*) with
*x* ≤ *z* on which modularity fails, and those three elements generate a
copy of N₅:

```lisp
(defparameter *pi4* (lattice-from-order (partitions '(1 2 3 4)) #'refines-p))

(cardinality *pi4*)                ; => 15
(modular-p *pi4*)
;; => NIL, (((1 2) (3) (4)) ((2 3) (1 4)) ((1 2) (3 4)))
```

## Sperner, by counting

The width of a lattice is the size of its largest antichain. For the
Boolean lattice of subsets of *n* atoms, Sperner's theorem says it is the
middle binomial coefficient:

```lisp
(loop for n from 1 to 6 collect (width (boolean-lattice n)))
;; => (1 2 3 6 10 20)
(defun choose (n k)
  (if (zerop k) 1 (/ (* n (choose (1- n) (1- k))) k)))

(loop for n from 1 to 6 collect (choose n (floor n 2)))
;; => (1 2 3 6 10 20)
(mapcar #'logcount (maximum-antichain (boolean-lattice 4)))
;; => (2 2 2 2 2 2)
```

The largest antichain the library finds in 2⁴ is the middle layer: the
six subsets of two atoms.

## Congruences: simple and not so simple

A congruence is a partition that the operations respect. Every partition
of a chain into intervals is one, so a chain of four elements has eight:

```lisp
(defun congruences (lattice)
  (remove-if-not (lambda (p) (congruence-p lattice p))
                 (partitions (elements lattice))))

(length (congruences (chain-lattice 4)))   ; => 8
```

M₃ has only the two trivial ones, which makes it a *simple* lattice. N₅
has five, though it has the same number of elements:

```lisp
(congruences (diamond-lattice))
;; => (((:BOTTOM) (:A) (:B) (:C) (:TOP)) ((:BOTTOM :A :B :C :TOP)))
(length (congruences (pentagon-lattice)))  ; => 5
```

## Bending a chain

The constructors check every axiom; with `:check nil` they don't, and
`axiom-violations` then lists everything that fails. Take the chain
0 < 1 < 2, with `max` as join and `min` as meet, and change one join to a
set. `:strong nil` asks for the axioms of a hyperlattice alone:

```lisp
(defun bend (pair set)
  "The chain 0 < 1 < 2, except that the join of the two elements of PAIR is SET."
  (make-hyperlattice '(0 1 2)
                     (lambda (a b) (if (equal (sort (list a b) #'<) pair) set (list (max a b))))
                     #'min
                     :strong nil :check nil))

(axiom-violations (bend '(0 0) '(0 1)))   ; => NIL
(axiom-violations (bend '(0 1) '(0 1)))   ; => NIL
(axiom-violations (bend '(0 2) '(0 2)))   ; => ((:JOIN-ASSOCIATIVE 0 1 2))
(axiom-violations (bend '(0 1) '(2)))     ; => ((:ABSORPTION 1 0))
(axiom-violations (bend '(0 0) '(1)))     ; => ((:JOIN-IDEMPOTENT 0) (:ABSORPTION 0 0))
```

Adding elements to a join keeps the four axioms of a hyperlattice more
often than you might expect. Adding one above, as in 0 ∨ 0 = {0, 1}, even
keeps it strong; adding one below, as in 0 ∨ 1 = {0, 1}, keeps the axioms
but not the strong condition:

```lisp
(strong-p (bend '(0 0) '(0 1)))           ; => T
(strong-p (bend '(0 1) '(0 1)))           ; => NIL
```

The witness for 0 ∨ 2 = {0, 2} is the triple 0, 1, 2, and you can follow
it: (0 ∨ 1) ∨ 2 is {2}, but 0 ∨ (1 ∨ 2) is {0, 2}.

```lisp
(let ((h (bend '(0 2) '(0 2))))
  (list (join-sets h (join-set h 0 1) '(2))
        (join-sets h '(0) (join-set h 1 2))))
;; => ((2) (0 2))
```

## From a poset to a lattice

Two elements of a [poset](poset.md) may have several nearest upper bounds and no least
one. Here `a` and `b` are both below `c` and `d`:

![Hasse diagram of the poset with a and b both below c and d, between a zero and a unit](assets/images/hasse/crown.svg)

```lisp
(defparameter *crown*
  (make-poset '(0 a b c d 1)
              (lambda (x y)
                (or (eql x y) (eql x 0) (eql y 1)
                    (and (member x '(a b)) (member y '(c d)) t)))))
```

What is the smallest lattice that this order fits into? Take the *cuts*: the sets that
hold every lower bound of all their upper bounds.

```lisp
(defun bounds (set below)
  "The elements of the crown that are above all of SET, or with BELOW those below it."
  (remove-if-not (lambda (x)
                   (every (lambda (y) (if below (leq *crown* x y) (leq *crown* y x))) set))
                 (elements *crown*)))

(defun cuts ()
  "Every cut of the crown, the smaller ones first."
  (let ((cuts '()))
    (dotimes (mask 64 (sort cuts #'< :key #'length))
      (let ((set (loop for x in (elements *crown*)
                       for i from 0
                       when (logbitp i mask) collect x)))
        (when (equal set (bounds (bounds set nil) t))
          (push set cuts))))))

(defparameter *completion* (lattice-from-order (cuts) #'subsetp))

(cardinality *completion*)                ; => 7
(join *completion* '(0 a) '(0 b))         ; => (0 A B)
(meet *completion* '(0 a b c) '(0 a b d)) ; => (0 A B)
(distributive-p *completion*)             ; => T, NIL
```

One element was missing, between the two pairs. This is the Dedekind–MacNeille
completion. The library's bits are close to it: they keep each element as the irreducible
elements below it.

## Probabilities on a cube

The height probability of the Boolean lattice 2³ gives each subset its
size divided by 3, the uniform measure on the three atoms. Any weights on
the atoms that are positive and add up to 1 give an L-probability too,
by additivity:

```lisp
(defparameter *weights* '(1/2 1/3 1/6))

(defun measure (subset)
  (loop for i below 3 when (logbitp i subset) sum (nth i *weights*)))

(defparameter *cube* (make-probabilistic-lattice (boolean-lattice 3) #'measure))

(probabilities *cube*)
;; => ((0 . 0) (1 . 1/2) (2 . 1/3) (3 . 5/6) (4 . 1/6) (5 . 2/3) (6 . 1/2) (7 . 1))
```

A weight of 0 is a valuation, but not an L-probability: strict
monotonicity fails between the empty set and that atom.

```lisp
(let ((*weights* '(1/2 1/2 0)))
  (list (probability-valuation-p (boolean-lattice 3) #'measure)
        (handler-case (make-probabilistic-lattice (boolean-lattice 3) #'measure)
          (axiom-violation (c) (axiom-violation-witnesses c)))))
;; => (T (0 4))
```

M₃ can't take arbitrary weights on its atoms: the valuation law on two
atoms *a* and *b* says P(*a*) + P(*b*) = P(1) + P(0) = 1, for every pair,
so every atom has probability 1/2.

```lisp
(probability-valuation-p (diamond-lattice)
                         '((:bottom . 0) (:a . 1/3) (:b . 2/3) (:c . 1/2) (:top . 1)))
;; => NIL, (:PROBABILITY-VALUATION :A :C)
```

![Hasse diagram of M3 with the probability of each element](assets/images/hasse/m3-probability.svg)

## The upset hyperlattice, read both ways

On a hyperlattice the order can be read from the meet (`leq`) or from the
join (`join-leq`). On the upset hyperlattice of a chain they agree, as
they must on a strong hyperlattice, but the joins are sets that grow
toward the top:

```lisp
(defparameter *up* (upset-hyperlattice (chain-lattice 4)))

(loop for a below 4 collect (join-set *up* a a))
;; => ((0 1 2 3) (1 2 3) (2 3) (3))
(loop for a below 4 always (loop for b below 4 always (eq (leq *up* a b) (join-leq *up* a b))))
;; => T
(strong-p *up*)                    ; => T
```

On Example 3 of Soltani Lashkenari and Davvaz they don't agree, which is
what it means for that hyperlattice not to be strong:

```lisp
(let ((h (lashkenari-davvaz-hyperlattice)))
  (list (join-leq h :b :c) (leq h :b :c)))
;; => (T NIL)
```

## Three readings of one law

A [probabilistic hyperlattice](probabilistic-hyperlattice.md) needs a law
for P on a join that is a set, and the library offers three readings of
it. Try every probability in twelfths on the atoms of the upset
hyperlattice of the subsets of {*a*, *b*} and count how many each reading
accepts:

```lisp
(defparameter *square* (upset-hyperlattice (boolean-lattice 2)))

(defun twelfths ()
  (loop for a from 1 to 11
        append (loop for b from 1 to 11
                     collect (list (cons 0 0) (cons 1 (/ a 12)) (cons 2 (/ b 12)) (cons 3 1)))))

(loop for reading in '(:least :every :bound)
      collect (count-if (lambda (p) (hyper-valuation-p *square* p :reading reading)) (twelfths)))
;; => (11 0 66)
```

Reading (A) is the valuation law of the square, so it asks
P(*a*) + P(*b*) = 1, which 11 of the 121 pairs meet. Reading (B) fails
on every one: *a* ∨ *a* = {*a*, *ab*} would need P(*a*) = P(*ab*) = 1.
Reading (C) asks only P(*a*) + P(*b*) ≤ 1, and every pair that (A)
accepts is among its 66:

```lisp
(loop for p in (twelfths)
      always (or (not (hyper-valuation-p *square* p))
                 (hyper-valuation-p *square* p :reading :bound)))
;; => T
```

## Interference forced on the diamond

A [quantum measure](quantum-measure.md) asks only the third sum rule, so
on most small lattices it allows interference between two disjoint
elements. On the diamond M₃ it does more than allow it. Each pair of atoms
joins to the top, so with every atom at *t*,
I₃(*a*, *b*, *c*) = 1 − 3 + 3*t*, and the rule holds only at *t* = 2/3:

```lisp
(loop for k from 0 to 6
      when (quantum-measure-p (diamond-lattice)
                              (list (cons :bottom 0) (cons :a (/ k 6)) (cons :b (/ k 6))
                                    (cons :c (/ k 6)) (cons :top 1)))
        collect (/ k 6))
;; => (2/3)
```

There the two atoms of any pair interfere destructively: together they
measure 1, less than the 4/3 they measure apart. The probability 1/2 of
each atom, which a probabilistic lattice asks, is ruled out:

```lisp
(interference (make-quantum-measure-hyperlattice
               (diamond-lattice)
               '((:bottom . 0) (:a . 2/3) (:b . 2/3) (:c . 2/3) (:top . 1)))
              :a :b)
;; => -1/3, (-1/3)
```

## A phase you can only see later

The histories of a qubit on [quantum measures](quantum-measure.md#histories-of-a-qubit)
start in the state 3/5 |0⟩ + 4/5 |1⟩. Turn the phase of the second
amplitude through quarter turns, 4/5, 4*i*/5, −4/5 and −4*i*/5, and
measure two sets: *ac*, the histories that start in |0⟩, and *ab*, the
histories that end in |+⟩:

```lisp
(defun qubit-measure (phase)
  (lambda (set)
    (let ((sum (list 0 0)))
      (loop for vector in (list (list 3/10 3/10) (list (* 2/5 phase) (* 2/5 phase))
                                (list 3/10 -3/10) (list (* -2/5 phase) (* 2/5 phase)))
            for k from 0
            when (logbitp k set) do (setf sum (mapcar #'+ sum vector)))
      (realpart (loop for z in sum sum (* z (conjugate z)))))))

(loop for phase in (list 1 #C(0 1) -1 #C(0 -1))
      collect (let ((q (make-quantum-measure-hyperlattice (boolean-lattice 4)
                                                          (qubit-measure phase))))
                (list (quantum-measure q 5) (quantum-measure q 3))))
;; => ((9/25 49/50) (9/25 1/2) (9/25 1/50) (9/25 1/2))
```

The probability of starting in |0⟩ is 9/25 whatever the phase, so no
probability of the first time tells the four states apart. The measure of
ending in |+⟩ does, except that a quarter turn either way gives the same
1/2: to tell *i* from −*i*, look at the decoherence functional itself.

## A lattice with no state

Every measurement on its own has probabilities, so it is tempting to think
that some assignment always fits them all together. It doesn't. Take the
affine plane of order 3: 9 points and 12 lines, with 3 points on each line
and 4 lines through each point. Let the atoms be the 36 pairs of a point and
a line through it. Each point gives a [block](ortholattice.md) of its 4
pairs, and each line a block of its 3:

```lisp
(defun plane-lines ()
  (loop for (a b) in '((1 0) (0 1) (1 1) (1 2))
        nconc (loop for c below 3 collect (list a b c))))

(defun incidences ()
  (loop for (a b c) in (plane-lines)
        nconc (loop for x below 3
                    nconc (loop for y below 3
                                when (= c (mod (+ (* a x) (* b y)) 3))
                                  collect (list (list x y) (list a b c))))))

(defun blocks-by (key)
  "Group the numbers of the incidences by their point or their line."
  (let ((groups '()))
    (loop for incidence in (incidences)
          for k from 0
          for group = (assoc (funcall key incidence) groups :test #'equal)
          do (if group
                 (push k (cdr group))
                 (push (list (funcall key incidence) k) groups)))
    (mapcar #'rest groups)))

(length (blocks-by #'first))       ; => 9
(length (blocks-by #'second))      ; => 12

(defparameter *stateless*
  (pasted-lattice (append (blocks-by #'first) (blocks-by #'second)) :check nil))
(cardinality *stateless*)          ; => 128
(nth-value 0 (find-state *stateless*))  ; => NIL
```

A state would add up to 1 on each block. Each atom is in one block of each
kind, so the 36 atoms would add up to 9 over the points and to 12 over the
lines. `find-state` returns exactly that argument, +1 for each point and −1
for each line, or the same with a larger factor:

```lisp
(let ((proof (nth-value 1 (find-state *stateless*))))
  (sort (mapcar (lambda (weight) (count weight proof :key #'cdr))
                (remove-duplicates (mapcar #'cdr proof)))
        #'<))
;; => (9 12)
```

## States that no qubit has

On MO₂ any two probabilities *p* and *q* for the atoms 1 and 2 make a
[state](quantum-lattice.md). A qubit measured along two axes at right angles
allows only those with (2*p* − 1)² + (2*q* − 1)² ≤ 1, a disc inside the
square. Ask the library, not the formula, one row for each *q* from 1 down to
0:

```lisp
(defparameter *axes*
  (flet ((matrix (&rest rows) (make-array '(2 2) :initial-contents rows)))
    (list (cons 1 (matrix '(1 0) '(0 0)))
          (cons -1 (matrix '(0 0) '(0 1)))
          (cons 2 (matrix '(1/2 1/2) '(1/2 1/2)))
          (cons -2 (matrix '(1/2 -1/2) '(-1/2 1/2))))))

(defun quantum-p (p q)
  (and (representing-density-matrix
        (make-quantum-lattice (horizontal-lattice 2)
                              (list (cons :bottom 0) (cons 1 p) (cons -1 (- 1 p))
                                    (cons 2 q) (cons -2 (- 1 q)) (cons :top 1)))
        *axes*)
       t))

(loop for j from 10 downto 0
      collect (coerce (loop for i from 0 to 10
                            collect (if (quantum-p (/ i 10) (/ j 10)) #\o #\.))
                      'string))
;; => (".....o....." "..ooooooo.." ".ooooooooo." ".ooooooooo." ".ooooooooo." "ooooooooooo" ".ooooooooo." ".ooooooooo." ".ooooooooo." "..ooooooo.." ".....o.....")
```

The corners are certain of both answers. The lattice allows that, and no
qubit does.

## Which measurements clash, read off the joins

On the [superposition join](orthomodular-hyperlattice.md) two orthogonal
elements join to more than one element exactly where some event is a
superposition of them. Two experiments share the outcome *c*, and each has two
more:

```lisp
(defparameter *shared*
  (superposition-hyperlattice (pasted-lattice '((a b c) (c d e)))))

(defun clashes (h)
  "The pairs of orthogonal elements whose join is a set, each once."
  (loop for (x . others) on (elements h)
        nconc (loop for y in others
                    when (and (orthogonal-p h x y) (rest (join-set h x y)))
                      collect (list x y (join-set h x y)))))

(length (clashes *shared*))        ; => 6
(first (clashes *shared*))         ; => (A B ((:NOT C) D E))
```

*a* and *b* span the same plane as *d* and *e*, so *d* is a superposition of
*a* and *b*. The outcome *c* never appears as one:

```lisp
(some (lambda (clash) (member 'c (third clash))) (clashes *shared*))  ; => NIL
(clashes (superposition-hyperlattice
          (make-orthomodular-lattice (boolean-lattice 3) (lambda (x) (logxor x 7)))))
;; => NIL
```

The last line is one measurement with three outcomes, a Boolean lattice, where
nothing clashes. Try MO₃, or a product of two lattices.

## Interference in one number

Turn the phase of a qubit and watch the probability of a superposition. *z* is
the outcome |+⟩, and the two parts are |0⟩ and |1⟩. Their probabilities stay
9/25 and 16/25; the two terms that add up to *s*(|+⟩) don't:

```lisp
(defun turned (phase)
  "The qubit 3/5 |0> + 4/5 PHASE |1>, on the superposition join."
  (flet ((matrix (&rest rows) (make-array '(2 2) :initial-contents rows)))
    (superposition-hyperlattice
     (born-lattice (horizontal-lattice 2)
                   (list (cons 1 (matrix '(1 0) '(0 0)))
                         (cons -1 (matrix '(0 0) '(0 1)))
                         (cons 2 (matrix '(1/2 1/2) '(1/2 1/2)))
                         (cons -2 (matrix '(1/2 -1/2) '(-1/2 1/2))))
                   (matrix (list 9/25 (* 12/25 (conjugate phase)))
                           (list (* 12/25 phase) 16/25))))))

(loop for phase in (list 1 #C(0 1) -1 #C(0 -1))
      for h = (turned phase)
      collect (list (decoherence h 2 1) (decoherence h 2 -1) (probability h 2)))
;; => ((21/50 14/25 49/50) (#C(9/50 6/25) #C(8/25 -6/25) 1/2) (-3/50 2/25 1/50) (#C(9/50 -6/25) #C(8/25 6/25) 1/2))
```

At phase −1 the first term is negative. No probability can be, and it is how
the two parts cancel.

## How much of a state sits across a cut

A [projection hyperlattice](projection-hyperlattice.md) keeps a pure state as a
tensor train, whose cuts are the Schmidt ranks. Put four Bell pairs in a row,
with partners side by side, and then with the partner of each qubit four places
on:

```lisp
(defparameter *eight* (make-projection-hyperlattice (make-list 8 :initial-element 2)))

(defun pairs (partner)
  "The state of eight qubits in which qubit K equals qubit PARTNER of K."
  (projection-onto *eight*
                   (list (loop for bits below 256
                               collect (if (loop for k below 8
                                                 always (eq (logbitp k bits) (logbitp (funcall partner k) bits)))
                                           1 0)))))

(schmidt-ranks (pairs (lambda (k) (logxor k 1))))        ; => (2 1 2 1 2 1 2)
(schmidt-ranks (pairs (lambda (k) (mod (+ k 4) 8))))     ; => (2 4 8 16 8 4 2)
(mapcar (lambda (x) (integer-length (element-key *eight* x)))
        (list (pairs (lambda (k) (logxor k 1))) (pairs (lambda (k) (mod (+ k 4) 8)))))
;; => (1177 21913)
```

The states are the same but for the order of the qubits, and one key is 19 times
as long. Try a random order, or a GHZ state, which doesn't care.

## Looking half way

Hadamard twice brings |0⟩ back, though it is as likely 0 as 1 half way. Look half way,
keep both outcomes, and the way back is gone. The [linear maps](linear-map.md) for 0
and 1 are the outcomes, and `transform` gives the weight of each:

```lisp
(defparameter *one-qubit* (make-projection-hyperlattice 2))
(defparameter *is-0* (projection-onto *one-qubit* '((1 0))))
(defparameter *h* (make-linear-map 2 (list (list (cons 0 #2A((1 1) (1 -1)))))))
(defparameter *half-way* (transform *h* (make-projection-quantum-hyperlattice *one-qubit* '((1 1 0)))))
(probability *half-way* *is-0*)                  ; => 1/2
(probability (transform *h* *half-way*) *is-0*)  ; => 1
(loop for look in '(#2A((1 0) (0 0)) #2A((0 0) (0 1)))
      sum (multiple-value-bind (state weight)
              (transform (make-linear-map 2 (list (list (cons 0 look)))) *half-way*)
            (* weight (probability (transform *h* state) *is-0*))))
;; => 1/2
```

Try to look along another axis, with the matrix of its projection. Along one of them
nothing is lost.

## A superposition or a mixture

The Bell state and an even mixture of |00⟩ and |11⟩ give the same results when
both qubits are measured along *z*. Measure both along *x*:

```lisp
(defparameter *q* (make-projection-hyperlattice 2))
(defparameter *qq* (tensor-product *q* *q*))
(defparameter *plus-plus* (projection-onto *qq* '((1 1 1 1))))
(mapcar (lambda (state)
          (let ((s (make-projection-quantum-hyperlattice *qq* state)))
            (list (probability s (projection-onto *qq* '((1 0 0 0))))
                  (probability s *plus-plus*)
                  (decoherence s (projection-onto *qq* '((1 0 0 0))) *plus-plus*))))
        '(((1 1 0 0 1)) ((1/2 1 0 0 0) (1/2 0 0 0 1))))
;; => ((1/2 1/2 1/4) (1/2 1/4 1/8))
```

The hyperjoin of |00⟩ and |11⟩ is the same for both, since it describes the
events and not the state. D is what tells them apart.
