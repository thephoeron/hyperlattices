;;;; projection-hyperlattice/composites.lisp -- systems made of parts

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; The composite of two systems is the projection hyperlattice of the tensor
;;;; product of their spaces, with the factors of the first before those of the
;;;; second. Most of its events and states are no products: they are entangled.

(in-package #:hyperlattices/projection-hyperlattice)

;;; Structures

(defun %check-same-join (first second)
  "Signal an error unless FIRST and SECOND have one kind of join and one encoding."
  (unless (and (eq (typep first 'projection-lattice) (typep second 'projection-lattice))
               (eq (%structure-encoding first) (%structure-encoding second)))
    (hl-error "~S and ~S differ in their join or their encoding, so they have no composite."
              first second)))

(defmethod tensor-product ((first projection-structure) (second projection-structure))
  "The projections on the tensor product of both spaces, with no state."
  (%check-same-join first second)
  (when (or (typep first 'projection-quantum-structure)
            (typep second 'projection-quantum-structure))
    (hl-error "Only one of ~S and ~S has a state, so their composite has none." first second))
  (%make-structure (class-name (class-of first))
                   (append (factor-dimensions first) (factor-dimensions second))
                   (%structure-encoding first)))

(defun %kronecker (a b)
  "The matrix with A[i, j] B[k, l] in row (i, k) and column (j, l)."
  (let ((rows (array-dimension b 0))
        (columns (array-dimension b 1)))
    (%matrix (* rows (array-dimension a 0)) (* columns (array-dimension a 1))
             (lambda (row column)
               (multiple-value-bind (i k) (floor row rows)
                 (multiple-value-bind (j l) (floor column columns)
                   (* (aref a i j) (aref b k l))))))))

(defmethod tensor-product ((first projection-quantum-structure)
                           (second projection-quantum-structure))
  "The composite in the product of both states: two independent systems."
  (%check-same-join first second)
  (%with-state (%make-structure (if (typep first 'projection-lattice)
                                    'projection-lattice
                                    'projection-hyperlattice)
                                (append (factor-dimensions first) (factor-dimensions second))
                                (%structure-encoding first))
               (tensor-basis (%support first) (%support second))
               (%kronecker (%weights first) (%weights second))))

;;; Events

(defun %whole-basis (projection)
  "A basis of the whole space of PROJECTION."
  (let ((basis (%basis projection)))
    (%whole-complement (encode-basis (%encoding basis) (factor-dimensions basis) '()))))

(defmethod tensor-product ((first projection) (second projection))
  "The range is spanned by the products of vectors of both ranges. When both
projections are kept by their complements, so is the result: a vector is
orthogonal to the range exactly when it is a sum of vectors with one part in a
complement."
  (let ((a (%basis first))
        (b (%basis second)))
    (unless (eq (%encoding a) (%encoding b))
      (hl-error "~S and ~S have different encodings." first second))
    (cond ((and (%complement-p first) (%complement-p second))
           ;; A complement of 0 needs no basis of the other space.
           (let ((parts (append (unless (zerop (basis-size a))
                                  (list (tensor-basis a (%whole-basis second))))
                                (unless (zerop (basis-size b))
                                  (list (tensor-basis (%whole-basis first) b))))))
             (%projection (canonical-form
                           (if parts (reduce #'append-bases parts) (tensor-basis a b)))
                          t)))
          ((or (zerop (projection-rank first)) (zerop (projection-rank second)))
           (%projection (encode-basis (%encoding a)
                                      (append (factor-dimensions a) (factor-dimensions b))
                                      '())))
          (t
           (%projection (canonical-form
                         (tensor-basis (%range-basis first) (%range-basis second))))))))

;;; Parts

(defun %trace-out (basis weights start end)
  "The partial trace of the operator with the matrix WEIGHTS on BASIS over its
factors from START to before END: vectors in the other factors and a matrix on
them. Vector i of BASIS is the sum over s and t of L_(i,s) M_(s,t) R_t, for the
parts to the left, in the middle and to the right, and the parts M leave their
inner products."
  (let ((left nil)
        (middle basis)
        (right nil))
    (when (plusp start)
      (multiple-value-setq (left middle) (split-basis middle start)))
    (when (< end (length (factor-dimensions basis)))
      (multiple-value-setq (middle right) (split-basis middle (- end start))))
    (let ((products (inner-products middle middle)))
      (if left
          ;; The coefficient of |L_(i,s) R_t><L_(j,u) R_v| is
          ;; WEIGHTS[i, j] <M_(u,v), M_(s,t)>.
          (values (if right (tensor-basis left right) left)
                  (%kronecker weights
                              (%matrix (array-dimension products 0) (array-dimension products 1)
                                       (lambda (i j) (aref products j i)))))
          ;; With no part to the left, M is numbered (i, t).
          (let ((size (array-dimension weights 0))
                (count (basis-size right)))
            (values right
                    (%matrix count count
                             (lambda (u v)
                               (let ((sum 0))
                                 (dotimes (i size sum)
                                   (dotimes (j size)
                                     (incf sum (* (aref weights i j)
                                                  (aref products (+ v (* j count))
                                                        (+ u (* i count))))))))))))))))

(defun %blocks-left-out (positions count)
  "The ranges (START . END) of the numbers below COUNT that are not in the
increasing list POSITIONS, the last range first."
  (let ((blocks '())
        (next 0))
    (dolist (position (append positions (list count)) blocks)
      (when (< next position)
        (push (cons next position) blocks))
      (setf next (1+ position)))))

(defun %check-increasing (positions structure)
  "Signal an error unless POSITIONS is an increasing list of one or more factors of STRUCTURE."
  (let ((count (length (factor-dimensions structure))))
    (unless (and (consp positions)
                 (proper-list-p positions)
                 (every (lambda (k) (and (integerp k) (< -1 k count))) positions)
                 (loop for (a b) on positions always (or (null b) (< a b))))
      (hl-error "~S is no increasing list of factors of ~S, counted from 0." positions structure))))

(defmethod %traced-out (basis weights positions)
  "Trace out each run of factors that is left out, from the right."
  (loop for (start . end) in (%blocks-left-out positions (length (factor-dimensions basis)))
        do (multiple-value-setq (basis weights)
             (multiple-value-call #'%canonical-state (%trace-out basis weights start end)))
        finally (return (values basis weights))))

(defmethod reduced-state ((structure projection-quantum-structure) positions)
  "The encoding of the support may know a short way."
  (%check-increasing positions structure)
  (let ((factors (factor-dimensions structure)))
    (multiple-value-bind (support weights)
        (%traced-out (%support structure) (%weights structure) positions)
      (%with-state (%make-structure (if (typep structure 'projection-lattice)
                                        'projection-lattice
                                        'projection-hyperlattice)
                                    (mapcar (lambda (k) (nth k factors)) positions)
                                    (%structure-encoding structure))
                   support weights))))

(defmethod draw-values ((structure projection-quantum-structure) positions number split)
  "The encoding of the support does the work."
  (%check-increasing positions structure)
  (check-type number (integer 0))
  (if (zerop number)
      '()
      (%draw-values (%support structure) (%weights structure) positions number split)))

(defmethod schmidt-ranks ((object projection))
  "The cuts of the canonical basis of a ray. The rank is checked first, since a
basis of a large range may not fit in memory."
  (unless (= 1 (projection-rank object))
    (hl-error "~S has rank ~D, and only a pure state or a ray has Schmidt ranks."
              object (projection-rank object)))
  (cut-sizes (%range-basis object)))

(defmethod schmidt-ranks ((object projection-quantum-structure))
  "The cuts of the canonical basis of the support."
  (schmidt-ranks (state-support object)))
