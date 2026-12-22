;;;; ortholattice.lisp -- lattices with an orthocomplement, and orthomodular lattices

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; Sources:
;;;;   L. Narens, Probabilistic Lattices: With Applications to Psychology,
;;;;     World Scientific (2015), section 2.9: ortholattices, the
;;;;     orthomodular law (Eq. 2.55), commutation (Def. 2.26) and Thm. 2.25,
;;;;     after G. Kalmbach, Orthomodular Lattices, Academic Press (1983).
;;;;     Page references are in ROADMAP.md. Narens' definition leaves out the
;;;;     involution x'' = x, which his proofs use; it is an axiom here.
;;;;   B. D. McKay, N. D. Megill, M. Pavicic, "Algorithms for Greechie
;;;;     Diagrams", Int. J. Theor. Phys. 39 (2000) 2381-2406, arXiv
;;;;     quant-ph/0009039v3, Def. 2.2 and Thm. 2.3 (p. 4): when a pasting of
;;;;     blocks is an orthomodular lattice.
;;;;
;;;; The orthocomplement of x is written x' here. A finite lattice always has
;;;; a zero and a unit, so an ortholattice needs no separate bounds.

(in-package #:hyperlattices/ortholattice)

;;; Classes

(defclass ortholattice (lattice)
  ((orthocomplements :initarg :orthocomplements :reader orthocomplement-vector
                     :documentation "Simple vector of indices; entry I is the index of the orthocomplement of element I."))
  (:documentation "A finite lattice with an orthocomplement: an order-reversing involution
that sends each element to one of its complements. Make instances with
MAKE-ORTHOLATTICE."))

(defclass orthomodular-lattice (ortholattice orthomodular-hyperlattice)
  ()
  (:documentation "An ortholattice in which x <= y implies y = x join (x' meet y). It is also an
ORTHOMODULAR-HYPERLATTICE, whose join is single-valued. Make instances with MAKE-ORTHOMODULAR-LATTICE, HORIZONTAL-LATTICE or
PASTED-LATTICE."))

(defmethod required-axioms append ((structure ortholattice))
  "An ortholattice adds the involution, order reversal and the complement
laws to a lattice's axioms."
  '(:orthocomplement-involution :orthocomplement-order-reversing :orthocomplement-complement))

(defmethod required-axioms append ((structure orthomodular-lattice))
  "An orthomodular lattice adds the orthomodular law to an ortholattice's axioms."
  '(:orthomodular))

;;; Index-level helpers. %PERP and %ORTHOGONAL are in
;;; orthomodular-hyperlattice.lisp, which is loaded first.

(defun %commutes (structure i j)
  "True when i = (i meet j) join (i meet j')."
  (= i (%join structure
              (%meet structure i j)
              (%meet structure i (%perp structure j)))))

(defun %pair-witness (structure predicate)
  "The first pair (i j) of indices of STRUCTURE for which PREDICATE is false,
or NIL."
  (let ((n (%cardinality structure)))
    (dotimes (i n nil)
      (dotimes (j n)
        (unless (funcall predicate i j)
          (return-from %pair-witness (list i j)))))))

;;; Axioms. An orthomodular hyperlattice has them too, so the joins here are
;;; those of the lattice of the meet: in a lattice, its own.

(defun %involution-witness (s)
  "An element x with x'' /= x, as a one-element list, or NIL."
  (dotimes (i (%cardinality s) nil)
    (unless (= i (%perp s (%perp s i)))
      (return (list i)))))

(defun %order-reversing-witness (s)
  "A pair x <= y without y' <= x', or NIL."
  (%pair-witness s (lambda (i j)
                     (or (not (%leq s i j))
                         (%leq s (%perp s j) (%perp s i))))))

(defun %complement-witness (s)
  "An element x with x meet x' not the zero or x join x' not the unit, as a
one-element list, or NIL."
  (let ((zero (%zero s))
        (unit (%unit s)))
    (dotimes (i (%cardinality s) nil)
      (unless (and (= zero (%meet s i (%perp s i)))
                   (= unit (%lattice-join s i (%perp s i))))
        (return (list i))))))

(defun %orthomodular-witness (s)
  "A pair x <= y with y /= x join (x' meet y), or NIL."
  (%pair-witness s (lambda (i j)
                     (or (not (%leq s i j))
                         (= j (%lattice-join s i (%meet s (%perp s i) j)))))))

(setf (gethash :orthocomplement-involution *axioms*)
      (cons "x'' = x" #'%involution-witness)
      (gethash :orthocomplement-order-reversing *axioms*)
      (cons "x <= y implies y' <= x'" #'%order-reversing-witness)
      (gethash :orthocomplement-complement *axioms*)
      (cons "x meet x' = 0 and x join x' = 1" #'%complement-witness)
      (gethash :orthomodular *axioms*)
      (cons "x <= y implies y = x join (x' meet y)" #'%orthomodular-witness))

;;; Construction

(defun %refine (class lattice &rest initargs)
  "An instance of CLASS on the tables of LATTICE, with INITARGS."
  (apply #'make-instance class
         :elements (elements-vector lattice)
         :index (index-table lattice)
         :test (carrier-test lattice)
         :join-table (join-table lattice)
         :meet-table (meet-table lattice)
         :extra-axioms (extra-axioms lattice)
         initargs))

(defun %orthocomplement-vector (lattice orthocomplement)
  "The index of the orthocomplement of each element of LATTICE, in index
order. ORTHOCOMPLEMENT is a function of an element or an alist from elements
to elements."
  (check-type orthocomplement (or function list))
  (map 'simple-vector
       (lambda (x) (element-index lattice x))
       (%element-values lattice orthocomplement :element "orthocomplement")))

(defmethod make-ortholattice ((lattice lattice) orthocomplement &key (check t))
  "Read ORTHOCOMPLEMENT, then make the ortholattice."
  (%refine 'ortholattice lattice
           :orthocomplements (%orthocomplement-vector lattice orthocomplement)
           :check check))

(defmethod make-orthomodular-lattice ((lattice lattice) orthocomplement &key (check t))
  "Read ORTHOCOMPLEMENT, then make the orthomodular lattice."
  (%refine 'orthomodular-lattice lattice
           :orthocomplements (%orthocomplement-vector lattice orthocomplement)
           :check check))

;;; Hyperjoins on an orthomodular lattice

(defmethod %with-joins ((lattice orthomodular-lattice) joins &key extra-axioms check)
  "With no state, an ORTHOMODULAR-HYPERLATTICE."
  (%rejoin 'orthomodular-hyperlattice lattice joins :extra-axioms extra-axioms :check check))

(defmethod meet-lattice ((structure orthomodular-lattice))
  "A lattice is the lattice of its own meet, with its state when it has one."
  structure)

(defmethod upset-hyperlattice ((lattice orthomodular-lattice) &key (check t))
  "The hyperlattice keeps the orthocomplement, and the state or the
decoherence functional of a quantum lattice."
  (%with-joins lattice (join-table (call-next-method lattice :check nil))
               :extra-axioms '(:strong :konstantinidou-mittas)
               :check check))

(defmethod superposition-hyperlattice ((lattice orthomodular-lattice) &key (check t))
  "The hyperlattice keeps the orthocomplement, and the state or the
decoherence functional of a quantum lattice."
  (%check-modular lattice)
  (%with-joins lattice (%superposition-joins lattice) :check check))

;;; Operations

(defmethod orthocomplement ((structure ortholattice) x)
  "X', from the orthocomplement vector."
  (index-element structure (%perp structure (element-index structure x))))

(defmethod orthogonal-p ((structure ortholattice) x y)
  "Check X <= Y' on the tables."
  (%orthogonal structure (element-index structure x) (element-index structure y)))

(defmethod commutes-p ((structure ortholattice) x y)
  "Check X = (X meet Y) join (X meet Y') on the tables."
  (%commutes structure (element-index structure x) (element-index structure y)))

(defmethod orthomodular-p ((structure ortholattice))
  "Check the orthomodular law on every pair x <= y."
  (let ((witness (%orthomodular-witness structure)))
    (if witness
        (values nil (apply #'%index-elements structure witness))
        (values t nil))))

;;; Atoms and blocks

(defun %atoms (structure)
  "The indices of the elements that cover the zero, in increasing order."
  (let ((zero (%zero structure))
        (n (%cardinality structure)))
    (loop for i below n
          when (and (%lt structure zero i)
                    (loop for j below n
                          never (and (%lt structure zero j) (%lt structure j i))))
            collect i)))

(defun %maximal-orthogonal-sets (structure)
  "Every maximal set of pairwise orthogonal atoms of STRUCTURE, as sorted
lists of indices, in lexicographic order. These are the maximal cliques of
the graph of orthogonal atoms, listed by the Bron-Kerbosch search without
pivoting."
  (let* ((atoms (%atoms structure))
         (neighbours (make-hash-table))
         (found '()))
    (dolist (a atoms)
      (setf (gethash a neighbours)
            (loop for b in atoms
                  when (and (/= a b) (%orthogonal structure a b))
                    sum (bit-singleton b))))
    (labels ((extend (clique candidates excluded)
               (if (and (zerop candidates) (zerop excluded))
                   (push (reverse clique) found)
                   (dolist (a (bitset-indices candidates))
                     (let ((around (gethash a neighbours)))
                       (extend (cons a clique)
                               (logand candidates around)
                               (logand excluded around))
                       (setf candidates (logandc2 candidates (bit-singleton a))
                             excluded (logior excluded (bit-singleton a))))))))
      (extend '()
              (loop for a in atoms sum (bit-singleton a))
              0))
    (nreverse found)))

(defun %join-of (structure indices)
  "Index of the join of the elements with INDICES; the zero for none."
  (reduce (lambda (i j) (%join structure i j)) indices
          :initial-value (%zero structure)))

(defmethod blocks ((structure orthomodular-lattice))
  "Each block is generated by a maximal set of pairwise orthogonal atoms, and
its elements are the joins of the subsets of that set."
  (loop for atoms in (%maximal-orthogonal-sets structure)
        collect (loop for i below (%cardinality structure)
                      when (= i (%join-of structure
                                          (remove-if-not (lambda (a) (%leq structure a i)) atoms)))
                        collect (index-element structure i))))

;;; Every orthocomplement of a lattice

(defmethod orthocomplementations ((lattice lattice))
  "Search by pairs: the first element without an orthocomplement is matched
with each free complement that keeps the order reversed so far."
  (let* ((n (%cardinality lattice))
         (zero (%zero lattice))
         (unit (%unit lattice))
         (image (make-array n :initial-element nil))
         (found '()))
    (labels ((fits-p (i)
               (loop for j below n
                     for k = (svref image j)
                     always (or (null k)
                                (and (eq (%leq lattice i j) (%leq lattice k (svref image i)))
                                     (eq (%leq lattice j i) (%leq lattice (svref image i) k))))))
             (choose ()
               (let ((i (position nil image)))
                 (if (null i)
                     (push (loop for x across (elements-vector lattice)
                                 for k across image
                                 collect (cons x (index-element lattice k)))
                           found)
                     (loop for j from i below n
                           when (and (null (svref image j))
                                     (= zero (%meet lattice i j))
                                     (= unit (%join lattice i j)))
                             do (setf (svref image i) j
                                      (svref image j) i)
                                (when (and (fits-p i) (fits-p j))
                                  (choose))
                                (setf (svref image i) nil
                                      (svref image j) nil))))))
      (choose))
    (nreverse found)))

;;; Products

(defmethod direct-product ((first ortholattice) (second ortholattice) &key (check t))
  "The product of the lattices, with (x . y)' = (x' . y')."
  (%orthocomplemented-product 'ortholattice first second check))

(defmethod direct-product ((first orthomodular-lattice) (second orthomodular-lattice)
                           &key (check t))
  "The orthomodular law holds in a product when it holds in both factors."
  (%orthocomplemented-product 'orthomodular-lattice first second check))

(defun %orthocomplemented-product (class first second check)
  "The direct product of the ortholattices FIRST and SECOND as an instance of
CLASS."
  (let ((product (%direct-product 'lattice first second nil)))
    (%refine class product
             :orthocomplements
             (%orthocomplement-vector product
                                      (lambda (pair)
                                        (cons (orthocomplement first (car pair))
                                              (orthocomplement second (cdr pair)))))
             :check check)))

;;; Examples and Greechie's pasting

(defun horizontal-lattice (n)
  "MO_N, the horizontal sum of N copies of the Boolean lattice of 4 elements:
N pairs of atoms K and -K, for K from 1 to N, between :BOTTOM and :TOP, with
-K the orthocomplement of K. Each pair is a block, and models one two-valued
measurement. Boolean only for N = 1."
  (check-type n (integer 1))
  (make-orthomodular-lattice
   (lattice-from-order (append '(:bottom)
                               (loop for k from 1 to n collect k collect (- k))
                               '(:top))
                       (lambda (x y) (or (eql x y) (eq x :bottom) (eq y :top)))
                       :test 'eql)
   (lambda (x)
     (case x
       (:bottom :top)
       (:top :bottom)
       (t (- x))))))

(defun %check-blocks (blocks)
  "Signal HYPERLATTICE-ERROR unless BLOCKS is a non-empty list of blocks of
distinct atoms that can be pasted: at least two atoms in a block, at least
three in one that meets another, and at most one atom in two blocks."
  (unless (and (consp blocks) (proper-list-p blocks)
               (every (lambda (block) (and (consp block) (proper-list-p block))) blocks))
    (hl-error "The blocks must be a non-empty list of lists of atoms, not ~S." blocks))
  (loop for (block . others) on blocks
        do (unless (rest block)
             (hl-error "The block ~S needs at least two atoms." block))
           (dolist (atom block)
             (when (or (member atom '(:bottom :top)) (consp atom))
               (hl-error "~S can't name an atom: :BOTTOM, :TOP and lists name other elements." atom)))
           (unless (= (length block) (length (remove-duplicates block :test #'equal)))
             (hl-error "The block ~S repeats an atom." block))
           (dolist (other others)
             (let ((shared (intersection block other :test #'equal)))
               (when shared
                 (when (rest shared)
                   (hl-error "The blocks ~S and ~S share more than one atom." block other))
                 (unless (and (cddr block) (cddr other))
                   (hl-error "The blocks ~S and ~S share an atom, so each needs at least three." block other)))))))

(defun %subsets (list)
  "Every subset of LIST, each in the order of LIST, the empty one first."
  (loop for mask below (ash 1 (length list))
        collect (loop for x in list
                      for k from 0
                      when (logbitp k mask) collect x)))

(defun %without (list removed)
  "The members of LIST that are not in REMOVED, in the order of LIST."
  (remove-if (lambda (x) (member x removed :test #'equal)) list))

(defun %block-element (block subset)
  "The name in PASTED-LATTICE of the join of SUBSET, a subset of BLOCK in the
order of BLOCK."
  (let ((rest (%without block subset)))
    (cond ((null subset) :bottom)
          ((null rest) :top)
          ((null (rest subset)) (first subset))
          ((null (rest rest)) (list :not (first rest)))
          (t (cons :join subset)))))

(defun pasted-lattice (blocks &key (check t))
  "The orthomodular lattice pasted from BLOCKS, a list of lists of atoms, as in
a Greechie diagram: each block gives the Boolean lattice of its subsets, and
two blocks share their zero, their unit, and any common atom with its
orthocomplement. Its elements are :BOTTOM, :TOP, the atoms, (:NOT A) for the
orthocomplement of an atom A, and (:JOIN A B ...) for the other subsets. An
atom may be anything but :BOTTOM, :TOP or a list, compared with EQUAL.

Two blocks may share at most one atom, and blocks that share one need at
least three each. The result is a lattice exactly when no three or four
blocks form a loop (McKay, Megill and Pavicic, Thm. 2.3); otherwise a
HYPERLATTICE-ERROR is signalled."
  (%check-blocks blocks)
  (let ((above (make-hash-table :test 'equal))
        (perp (make-hash-table :test 'equal))
        (names '()))
    (dolist (block blocks)
      (let ((subsets (%subsets block)))
        (dolist (subset subsets)
          (let ((name (%block-element block subset)))
            (unless (nth-value 1 (gethash name perp))
              (push name names)
              (setf (gethash name perp)
                    (%block-element block (%without block subset))))
            (dolist (larger subsets)
              (when (subsetp subset larger :test #'equal)
                (pushnew (%block-element block larger) (gethash name above) :test #'equal)))))))
    (make-orthomodular-lattice
     (lattice-from-order (nreverse names)
                         (lambda (x y) (member y (gethash x above) :test #'equal))
                         :check check)
     (lambda (x) (gethash x perp))
     :check check)))
