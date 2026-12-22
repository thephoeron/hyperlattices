;;;; projection-hyperlattice/structure.lisp -- all projections on a space, as a hyperlattice

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; The structure has infinitely many elements, so it holds no table. An
;;;; operation computes its result when it is asked. That the axioms hold is
;;;; Theorem 1 of the 1.6.0 milestone in ROADMAP.md; no constructor checks them.

(in-package #:hyperlattices/projection-hyperlattice)

(defclass projection-hyperlattice ()
  ((factors :initarg :factors :reader factor-dimensions
            :documentation "List of the dimensions of the factors, from left to right.")
   (encoding :initarg :encoding :reader %structure-encoding
             :documentation "Name of the class that keeps the bases of its projections."))
  (:documentation "The projections on a tensor product of finite-dimensional complex spaces,
ordered by their ranges, with the intersection for the meet and the
superposition join: Z is in X join Y when any two of the three span the same
subspace. Make instances with MAKE-PROJECTION-HYPERLATTICE."))

(defclass projection-lattice (projection-hyperlattice) ()
  (:documentation "The same projections with the span for a single-valued join: a modular
ortholattice. Make instances with MAKE-PROJECTION-LATTICE."))

(defmethod print-object ((structure projection-hyperlattice) stream)
  "Print the factors."
  (print-unreadable-object (structure stream :type t)
    (format stream "on ~A" (%factors-name (factor-dimensions structure)))))

;;; Construction

(defun %make-structure (class factors encoding)
  "An instance of CLASS for the list FACTORS."
  (unless (and factors
               (proper-list-p factors)
               (every (lambda (d) (typep d '(integer 1))) factors))
    (hl-error "~S is no list of one or more positive integers." factors))
  (unless (and encoding (symbolp encoding) (find-class encoding nil))
    (hl-error "~S names no encoding." encoding))
  (make-instance class :factors (copy-list factors) :encoding encoding))

(defmethod make-projection-hyperlattice ((factors list) &key (encoding 'tensor-train))
  "One factor for each member of FACTORS."
  (%make-structure 'projection-hyperlattice factors encoding))

(defmethod make-projection-hyperlattice ((factors integer) &key (encoding 'tensor-train))
  "A single factor."
  (%make-structure 'projection-hyperlattice (list factors) encoding))

(defmethod make-projection-lattice ((factors list) &key (encoding 'tensor-train))
  "One factor for each member of FACTORS."
  (%make-structure 'projection-lattice factors encoding))

(defmethod make-projection-lattice ((factors integer) &key (encoding 'tensor-train))
  "A single factor."
  (%make-structure 'projection-lattice (list factors) encoding))

(defmethod meet-lattice ((structure projection-hyperlattice))
  "The same projections with the span for the join."
  (%make-structure 'projection-lattice (factor-dimensions structure)
                   (%structure-encoding structure)))

(defmethod meet-lattice ((structure projection-lattice))
  "A lattice is the lattice of its own meet."
  structure)

(defmethod superposition-hyperlattice ((lattice projection-lattice) &key (check t))
  "The same projections with the superposition join. There is nothing to check,
since the lattice is modular."
  (declare (ignore check))
  (%make-structure 'projection-hyperlattice (factor-dimensions lattice)
                   (%structure-encoding lattice)))

;;; Vectors and projections

(defun %check-basis (structure basis)
  "Signal an error unless BASIS is encoded for the space of STRUCTURE."
  (unless (and (typep basis (%structure-encoding structure))
               (equal (factor-dimensions basis) (factor-dimensions structure)))
    (hl-error "~S holds no vectors of ~S." basis structure))
  basis)

(defun %encoded (structure vectors)
  "One basis with all of VECTORS, each a sequence of numbers or already encoded."
  (let ((plain (remove-if-not (lambda (vector) (typep vector 'sequence)) vectors)))
    (if (= (length plain) (length vectors))
        (encode-basis (%structure-encoding structure) (factor-dimensions structure) vectors)
        (reduce #'append-bases
                (mapcar (lambda (vector)
                          (if (typep vector 'sequence)
                              (encode-basis (%structure-encoding structure)
                                            (factor-dimensions structure) (list vector))
                              (%check-basis structure vector)))
                        vectors)))))

(defmethod product-vector ((structure projection-hyperlattice) vectors)
  "Encode one vector for each factor."
  (unless (= (length vectors) (length (factor-dimensions structure)))
    (hl-error "~D vectors for the ~D factors of ~S."
              (length vectors) (length (factor-dimensions structure)) structure))
  (encode-product (%structure-encoding structure) (factor-dimensions structure) vectors))

(defmethod superpose ((structure projection-hyperlattice) weights vectors)
  "Combine the vectors in one step."
  (let* ((basis (%encoded structure vectors))
         (weights (coerce weights 'simple-vector)))
    (unless (= (length weights) (basis-size basis))
      (hl-error "~D weights for ~D vectors." (length weights) (basis-size basis)))
    (%check-numbers weights)
    (combine-basis (%matrix 1 (length weights)
                            (lambda (i j) (declare (ignore i)) (svref weights j)))
                   basis)))

(defmethod projection-onto ((structure projection-hyperlattice) vectors)
  "The canonical form drops vectors that depend on others."
  (%projection (canonical-form
                (if (listp vectors)
                    (%encoded structure vectors)
                    (%check-basis structure vectors)))))

(defmethod element-p ((structure projection-hyperlattice) object)
  "A projection on the same factors, in the same encoding."
  (and (typep object 'projection)
       (equal (factor-dimensions object) (factor-dimensions structure))
       (typep (%basis object) (%structure-encoding structure))))

(defun %check-elements (structure &rest objects)
  "Signal NOT-AN-ELEMENT for the first of OBJECTS that is no element."
  (dolist (object objects)
    (unless (element-p structure object)
      (error 'not-an-element :object object :structure structure))))

;;; Order and bounds

(defmethod equal-elements-p ((structure projection-hyperlattice) x y)
  "Compare the canonical bases."
  (%check-elements structure x y)
  (%same-p x y))

(defmethod leq ((structure projection-hyperlattice) a b)
  "True when the range of A is inside that of B."
  (%check-elements structure a b)
  (%below-p a b))

(defmethod lt ((structure projection-hyperlattice) a b)
  "Compare the ranges and the ranks."
  (%check-elements structure a b)
  (and (%below-p a b)
       (/= (projection-rank a) (projection-rank b))))

(defmethod bottom ((structure projection-hyperlattice))
  "The projection onto 0."
  (projection-onto structure '()))

(defmethod top ((structure projection-hyperlattice))
  "The identity."
  (%perp-of (bottom structure)))

(defmethod bounded-p ((structure projection-hyperlattice))
  "True: 0 and 1 are projections."
  t)

(defmethod height ((structure projection-hyperlattice))
  "The dimension of the space."
  (%dimension structure))

;;; Operations

(defmethod meet ((structure projection-hyperlattice) a b)
  "The projection onto the intersection of the ranges."
  (%check-elements structure a b)
  (%meet-of a b))

(defmethod meet-set ((structure projection-hyperlattice) a b)
  "The meet is single-valued."
  (list (meet structure a b)))

(defmethod orthocomplement ((structure projection-hyperlattice) x)
  "1 - X."
  (%check-elements structure x)
  (%perp-of x))

(defmethod orthogonal-p ((structure projection-hyperlattice) x y)
  "True when X <= Y'."
  (%check-elements structure x y)
  (%below-p x (%perp-of y)))

(defmethod commutes-p ((structure projection-hyperlattice) x y)
  "True when the operators commute, which is when X is the span of X meet Y and
X meet Y'."
  (%check-elements structure x y)
  (= (projection-rank x)
     (+ (projection-rank (%meet-of x y))
        (projection-rank (%meet-of x (%perp-of y))))))

(defmethod in-join-p ((structure projection-hyperlattice) z x y)
  "True when any two of X, Y and Z have the same span."
  (%check-elements structure z x y)
  (let ((span (%span-of x y)))
    (and (%same-p span (%span-of x z))
         (%same-p span (%span-of y z)))))

(defun %finite-join (structure x y)
  "The elements of the superposition join of X and Y, or NIL when they are
infinitely many. With 0 the join holds only the other one, and a ray joined
with itself holds itself and 0. In any other case the span of both has
infinitely many subspaces of one dimension less that hold neither, and all of
them are in the join."
  (cond ((zerop (projection-rank x)) (list y))
        ((zerop (projection-rank y)) (list x))
        ((and (= 1 (projection-rank x)) (%same-p x y)) (list (bottom structure) x))
        (t nil)))

(defmethod join-set ((structure projection-hyperlattice) a b)
  "List the join when it is finite."
  (%check-elements structure a b)
  (or (%finite-join structure a b)
      (error 'infinite-join :operation "join" :arguments (list a b) :result :infinite)))

(defmethod join ((structure projection-hyperlattice) a b)
  "The only element of the join, which there is when A or B is 0."
  (let ((set (join-set structure a b)))
    (if (rest set)
        (error 'not-single-valued :operation "join" :arguments (list a b) :result set)
        (first set))))

(defmethod in-join-p ((structure projection-lattice) z x y)
  "True when Z is the span."
  (%check-elements structure z x y)
  (%same-p z (%span-of x y)))

(defmethod join-set ((structure projection-lattice) a b)
  "The join is single-valued."
  (list (join structure a b)))

(defmethod join ((structure projection-lattice) a b)
  "The projection onto the span of the ranges."
  (%check-elements structure a b)
  (%span-of a b))

(defmethod associativity-witness ((structure projection-hyperlattice) x y w z)
  "The V of the proof of Theorem 1: (Y + W) meet (X + Z)."
  (%check-elements structure x y w z)
  (%meet-of (%span-of y w) (%span-of x z)))

;;; Laws, which hold by theorem

(defmethod strong-p ((structure projection-hyperlattice))
  "True: Y in X join Y says that Y + X = Y."
  t)

(defmethod konstantinidou-mittas-p ((structure projection-hyperlattice))
  "True, as STRONG-P is, since the join is commutative."
  t)

(defmethod modular-p ((lattice projection-lattice))
  "True: the subspaces of a finite-dimensional space form a modular lattice."
  (values t nil))

(defmethod orthomodular-p ((structure projection-lattice))
  "True, since the lattice is modular."
  (values t nil))

(defmethod boolean-p ((lattice projection-lattice))
  "True in dimension 1 only."
  (= 1 (%dimension lattice)))

(defmethod distributive-p ((structure projection-lattice))
  "True in dimension 1 only. Elsewhere the witness is the ray of a sum of two
orthogonal vectors, with the rays of both."
  (if (= 1 (%dimension structure))
      (values t nil)
      (flet ((unit (d) (loop for j below d collect (if (zerop j) 1 0)))
             (other (d) (loop for j below d collect (if (= j (1- d)) 1 0))))
        ;; The first factor of dimension above 1 holds the difference.
        (let* ((factors (factor-dimensions structure))
               (at (position 1 factors :test #'<))
               (first (product-vector structure (mapcar #'unit factors)))
               (second (product-vector structure
                                       (loop for d in factors
                                             for i from 0
                                             collect (if (= i at) (other d) (unit d))))))
          (values nil
                  (list (projection-onto structure
                                         (list (superpose structure '(1 1) (list first second))))
                        (projection-onto structure (list first))
                        (projection-onto structure (list second))))))))

;;; Keys and streams

(defmethod write-element ((structure projection-hyperlattice) element sink)
  "One octet for which subspace the basis spans, and then the basis."
  (%check-elements structure element)
  (funcall sink (if (%complement-p element) 1 0))
  (write-basis (%basis element) sink)
  element)

(defmethod read-element ((structure projection-hyperlattice) source)
  "Read what WRITE-ELEMENT sent, and bring it into canonical form."
  (let* ((complement (funcall source))
         (basis (%check-basis structure (read-basis (%structure-encoding structure) source))))
    (%projection (canonical-form basis) (= 1 complement))))

(defmethod element-key ((structure projection-hyperlattice) element)
  "The octets of WRITE-ELEMENT as the digits of one integer in base 256, with a 1
in front, since the first may be 0."
  (let ((octets (make-array 64 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (write-element structure element (lambda (octet) (vector-push-extend octet octets)))
    ;; Halves, so that the time grows little faster than the length.
    (labels ((digits (start end)
               (if (< (- end start) 8)
                   (let ((sum 0))
                     (loop for k from start below end
                           do (setf sum (+ (* 256 sum) (aref octets k))))
                     sum)
                   (let ((middle (ash (+ start end) -1)))
                     (+ (ash (digits start middle) (* 8 (- end middle)))
                        (digits middle end))))))
      (+ (ash 1 (* 8 (length octets))) (digits 0 (length octets))))))
