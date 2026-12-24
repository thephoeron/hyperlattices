;;;; tensor-train.lisp -- exact tensor trains, an encoding of subspaces

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; A basis of a subspace of a tensor product of m factors is kept as m
;;;; matrices, its cores. A core has one row for each value of its left index
;;;; and d r columns, for a factor of dimension d and a right index of size r:
;;;; column b r + k is for the value b of the factor and k of the right index.
;;;; The left index of the first core numbers the vectors of the basis, and the
;;;; right index of the last has one value. Physicists call this a matrix
;;;; product state.
;;;;
;;;; The usual normal form of a train needs square roots. The one here is the
;;;; reduced row echelon form at each cut, which is exact. The rows at a cut
;;;; span a space that depends only on the subspace, and a space has one such
;;;; form, so two trains in canonical form are equal exactly when their
;;;; subspaces are. With one factor a train is an echelon matrix.

(in-package #:hyperlattices/tensor-train)

(defclass tensor-train ()
  ((factors :initarg :factors :reader factor-dimensions
            :documentation "List of the dimensions of the factors, from left to right.")
   (cores :initarg :cores :reader tensor-train-cores
          :documentation "List of the cores, one matrix for each factor."))
  (:documentation "A list of vectors in a tensor product of finite-dimensional spaces, kept as
one matrix for each factor, with rational and complex rational entries. Make
instances with ENCODE-BASIS, ENCODE-PRODUCT or READ-BASIS."))

(defun %factors-name (factors)
  "A string such as 2^3x3 for the list FACTORS (2 2 2 3)."
  (let ((runs '()))
    (dolist (d factors)
      (if (eql d (car (first runs)))
          (incf (cdr (first runs)))
          (push (cons d 1) runs)))
    (format nil "~{~A~^x~}"
            (loop for (d . count) in (reverse runs)
                  collect (if (= 1 count) d (format nil "~D^~D" d count))))))

(defmethod print-object ((train tensor-train) stream)
  "Print the number of vectors, the factors and the largest cut."
  (print-unreadable-object (train stream :type t)
    (format stream "~D vector~:P in ~A, cuts up to ~D"
            (basis-size train) (%factors-name (factor-dimensions train))
            (reduce #'max (cut-sizes train) :initial-value 1))))

(defun %train (factors cores)
  "The train of CORES for FACTORS."
  (make-instance 'tensor-train :factors factors :cores cores))

;;; Checks of numbers and vectors

(defun %exact-number-p (x)
  "True for a rational or a complex rational."
  (or (rationalp x)
      (and (complexp x) (rationalp (realpart x)))))

(defun %check-numbers (vector)
  "Signal an error for an entry of the sequence VECTOR that is no exact number."
  (unless (every #'%exact-number-p vector)
    (hl-error "~S has the entry ~S, which is no rational or complex rational."
              vector (find-if-not #'%exact-number-p vector))))

(defun %check-factors (factors)
  "Signal an error unless FACTORS is a list of dimensions of factors."
  (unless (and factors
               (proper-list-p factors)
               (every (lambda (d) (typep d '(integer 1))) factors))
    (hl-error "~S is no list of one or more positive integers." factors)))

(defun %check-vector (vector dimension)
  "Signal an error unless VECTOR is a sequence of DIMENSION exact numbers."
  (check-type vector sequence)
  (unless (= dimension (length vector))
    (hl-error "~S has ~D entries, not ~D." vector (length vector) dimension))
  (%check-numbers vector))

;;; Moving the value of the factor between the rows and the columns of a core

(defun %tall (core d)
  "CORE with the value of its factor, of dimension D, moved to the rows."
  (declare (type exact-matrix core) (type matrix-size d))
  (let* ((left (array-dimension core 0))
         (right (floor (array-dimension core 1) d))
         (tall (make-array (list (* d left) right))))
    (declare (type matrix-size left right))
    (dotimes (i left tall)
      (dotimes (value d)
        (let ((row (+ (* d i) value))
              (from (* right value)))
          (declare (type matrix-size row from))
          (dotimes (k right)
            (setf (aref tall row k) (aref core i (+ from k)))))))))

(defun %wide (matrix d)
  "The inverse of %TALL."
  (declare (type exact-matrix matrix) (type matrix-size d))
  (let* ((left (floor (array-dimension matrix 0) d))
         (right (array-dimension matrix 1))
         (wide (make-array (list left (* d right)))))
    (declare (type matrix-size left right))
    (dotimes (i left wide)
      (dotimes (value d)
        (let ((row (+ (* d i) value))
              (to (* right value)))
          (declare (type matrix-size row to))
          (dotimes (k right)
            (setf (aref wide i (+ to k)) (aref matrix row k))))))))

;;; Making trains

(defmethod encode-basis ((encoding (eql 'tensor-train)) factors vectors)
  "Split off one factor at a time from the right. The echelon form of the rows
at a cut is the core, and its pivot columns hold what goes to the left of it."
  (let ((dimension (reduce #'* factors))
        (count (length vectors)))
    (dolist (vector vectors)
      (%check-vector vector dimension))
    (let ((values (make-array (* count dimension)))
          (left (* count dimension))
          (right 1)
          (cores '()))
      (loop for vector in vectors
            for start from 0 by dimension
            do (replace values vector :start1 start))
      (dolist (d (reverse factors))
        (let ((width (* d right)))
          (setf left (floor left d))
          (multiple-value-bind (echelon pivots)
              (%echelon (%matrix left width (lambda (i j) (svref values (+ (* i width) j)))))
            (let ((next (make-array (* left (length pivots)))))
              (dotimes (i left)
                (loop for p in pivots
                      for k from (* i (length pivots))
                      do (setf (svref next k) (svref values (+ (* i width) p)))))
              (push echelon cores)
              (setf values next
                    right (length pivots))))))
      ;; What is left has one row for each vector: put it into the first core.
      (%train factors
              (cons (%product (%matrix count right (lambda (i j) (svref values (+ (* i right) j))))
                              (first cores))
                    (rest cores))))))

(defmethod encode-product ((encoding (eql 'tensor-train)) factors vectors)
  "Every cut has size 1."
  (loop for vector in vectors
        for d in factors
        do (%check-vector vector d))
  (%train factors
          (mapcar (lambda (vector)
                    (let ((row (coerce vector 'simple-vector)))
                      (%matrix 1 (length row) (lambda (i j) (declare (ignore i)) (svref row j)))))
                  vectors)))

(defmethod decode-basis ((basis tensor-train))
  "Multiply the cores together from the right."
  (let ((product (%matrix 1 1 (constantly 1))))
    (loop for core in (reverse (tensor-train-cores basis))
          for d in (reverse (factor-dimensions basis))
          do (let ((inner (array-dimension product 0))
                   (width (array-dimension product 1)))
               (setf product
                     (%matrix (array-dimension core 0) (* d width)
                              (lambda (i j)
                                (multiple-value-bind (value column) (floor j width)
                                  (loop for k below inner
                                        sum (* (aref core i (+ k (* inner value)))
                                               (aref product k column)))))))))
    (loop for i below (array-dimension product 0)
          collect (loop for j below (array-dimension product 1)
                        collect (aref product i j)))))

;;; The operations

(defmethod basis-size ((basis tensor-train))
  "The size of the left index of the first core."
  (array-dimension (first (tensor-train-cores basis)) 0))

(defmethod cut-sizes ((basis tensor-train))
  "The sizes of the left indices of all cores but the first."
  (mapcar (lambda (core) (array-dimension core 0)) (rest (tensor-train-cores basis))))

(defmethod canonical-form ((basis tensor-train))
  "From the left, keep independent columns at each cut and hand the rest on.
Then, from the right, put each core in reduced row echelon form."
  (let ((cores '())
        (carry nil)
        (factors (factor-dimensions basis)))
    (loop for (core . more) on (tensor-train-cores basis)
          for d in factors
          do (let ((core (if carry (%product carry core) core)))
               (if more
                   (let ((tall (%tall core d)))
                     (multiple-value-bind (rest pivots) (%echelon tall)
                       (push (%wide (%columns tall pivots) d) cores)
                       (setf carry rest)))
                   (push core cores))))
    (setf carry nil)
    (let ((result '()))
      (loop for core in cores
            for d in (reverse factors)
            do (let ((core (if carry (%product core carry d) core)))
                 (multiple-value-bind (echelon pivots) (%echelon core)
                   (setf carry (%columns core pivots))
                   (push echelon result))))
      (%train factors result))))

(defmethod basis-equal-p ((first tensor-train) (second tensor-train))
  "Compare the factors and the cores."
  (and (equal (factor-dimensions first) (factor-dimensions second))
       (equalp (tensor-train-cores first) (tensor-train-cores second))))

(defmethod append-bases ((first tensor-train) (second tensor-train))
  "Every cut has the size of both cuts together."
  (let ((last (1- (length (factor-dimensions first)))))
    (%train
     (factor-dimensions first)
     (loop for a in (tensor-train-cores first)
           for b in (tensor-train-cores second)
           for d in (factor-dimensions first)
           for position from 0
           collect
           (let* ((rows-a (array-dimension a 0))
                  (right-a (floor (array-dimension a 1) d))
                  (right-b (floor (array-dimension b 1) d))
                  ;; The first cores share no left index, the last share the right one.
                  (width (if (= position last) 1 (+ right-a right-b)))
                  (shift (if (= position last) 0 right-a)))
             (%matrix (+ rows-a (array-dimension b 0)) (* d width)
                      (lambda (i j)
                        (multiple-value-bind (value k) (floor j width)
                          (cond ((and (< i rows-a) (< k right-a))
                                 (aref a i (+ k (* value right-a))))
                                ((and (>= i rows-a) (<= shift k))
                                 (aref b (- i rows-a) (+ (- k shift) (* value right-b))))
                                (t 0))))))))))

(defmethod combine-basis (weights (basis tensor-train))
  "Only the first core changes."
  (let ((cores (tensor-train-cores basis)))
    (%train (factor-dimensions basis)
            (cons (%product weights (first cores)) (rest cores)))))

(defun %core-image (core matrix)
  "CORE with MATRIX applied to the value of its factor."
  (declare (type exact-matrix core matrix))
  (let* ((d (array-dimension matrix 0))
         (left (array-dimension core 0))
         (right (floor (array-dimension core 1) d))
         (image (make-array (list left (* d right)) :initial-element 0)))
    (declare (type matrix-size d left right))
    (dotimes (value d image)
      (dotimes (b d)
        (let ((x (aref matrix value b))
              (from (* b right))
              (to (* value right)))
          (declare (type matrix-size from to))
          (unless (eql x 0)
            (dotimes (i left)
              (dotimes (k right)
                (setf (aref image i (+ to k))
                      (%plus-product (aref image i (+ to k)) x (aref core i (+ from k))))))))))))

(defun %term-image (term train)
  "The images of the vectors of TRAIN under one TERM of a linear map. No cut
changes."
  (%train (factor-dimensions train)
          (loop for core in (tensor-train-cores train)
                for position from 0
                for part = (assoc position term)
                collect (if part (%core-image core (cdr part)) core))))

(defun %check-same-space (map basis)
  "Signal an error unless the linear MAP acts on the space of BASIS."
  (unless (equal (factor-dimensions map) (factor-dimensions basis))
    (hl-error "~S does not act on the space of ~S." map basis)))

(defmethod transform-basis ((map linear-map) (basis tensor-train))
  "Each term acts on the cores of its factors. The sum over the terms has every cut
as often as there are terms."
  (%check-same-space map basis)
  (let ((images (mapcar (lambda (term) (%term-image term basis)) (linear-map-terms map)))
        (size (basis-size basis)))
    (cond ((null images) (combine-basis (%matrix size size (constantly 0)) basis))
          ((null (rest images)) (first images))
          (t (combine-basis (%matrix size (* size (length images))
                                     (lambda (i j) (if (= i (mod j size)) 1 0)))
                            (reduce #'append-bases images))))))

;;; Images in canonical form, made where a map acts
;;;
;;; Let a map act on the factors from A to B only, and let the train be canonical. Then
;;; ROADMAP.md, milestone 2.2.0, shows that the cores that follow B stay unless the rank
;;; at the cut after B falls, and that the cores before A stay as soon as the pass from
;;; the right has nothing to hand on.

(defun %touch (touched terms)
  "Put the matrices of TERMS into TOUCHED, a vector of NIL for each factor: at each factor that
a term touches, a list with the matrix or NIL of each term. Returns the first and the last
such place, or 0 twice when there is none."
  (declare (type simple-vector touched))
  (let ((count (length terms))
        (first nil)
        (last 0))
    (loop for term in terms
          for k from 0
          do (loop for (q . matrix) in term
                   do (unless (svref touched q)
                        (setf (svref touched q) (make-list count :initial-element nil)))
                      (setf (nth k (svref touched q)) matrix
                            first (if first (min first q) q)
                            last (max last q))))
    (values (or first 0) last)))

(defun %same (new old)
  "OLD when it is a matrix with the entries of the matrix NEW, and NEW otherwise."
  (declare (type exact-matrix new) (type (or null exact-matrix) old))
  (if (and old
           (= (array-dimension new 0) (array-dimension old 0))
           (= (array-dimension new 1) (array-dimension old 1))
           (dotimes (k (array-total-size new) t)
             (unless (eql (row-major-aref new k) (row-major-aref old k))
               (return nil))))
      old
      new))

(defun %column-block (matrix from width)
  "The WIDTH columns of MATRIX from the one numbered FROM."
  (declare (type exact-matrix matrix) (type matrix-size from width))
  (let* ((rows (array-dimension matrix 0))
         (part (make-array (list rows width))))
    (dotimes (i rows part)
      (dotimes (j width)
        (setf (aref part i j) (aref matrix i (+ from j)))))))

(defun %handed-to (carry images)
  "The products of CARRY, one block of columns for each of the list IMAGES of cores, with
these. Without CARRY, the IMAGES."
  (if carry
      (let ((left (array-dimension (first images) 0)))
        (loop for image in images
              for from = 0 then (+ from left)
              collect (%product (%column-block carry from left) image)))
      images))

(defun %sum-of-parts (parts)
  "The sum of PARTS, a list of matrices of one size."
  (let ((sum (make-array (array-dimensions (first parts)) :initial-element 0)))
    (dolist (part parts sum)
      (declare (type exact-matrix part))
      (dotimes (k (array-total-size sum))
        (setf (row-major-aref sum k)
              (%plus-product (row-major-aref sum k) 1 (row-major-aref part k)))))))

(defun %side-by-side (parts d)
  "The cores PARTS, for a factor of dimension D, as %TALL gives them, next to each other. The
right index of the result is the number of a part and the right index in it."
  (declare (type matrix-size d))
  (let* ((first (first parts))
         (left (array-dimension first 0))
         (right (floor (array-dimension first 1) d))
         (tall (make-array (list (* d left) (* (length parts) right)))))
    (declare (type exact-matrix first) (type matrix-size left right))
    (loop for part of-type exact-matrix in parts
          for to of-type matrix-size = 0 then (+ to right)
          do (dotimes (i left)
               (dotimes (value d)
                 (let ((row (+ (* d i) value))
                       (from (* right value)))
                   (declare (type matrix-size row from))
                   (dotimes (k right)
                     (setf (aref tall row (+ to k)) (aref part i (+ from k))))))))
    tall))

(defun %core-images (core matrices count)
  "The images of CORE under COUNT terms with the MATRICES for its factor, a list with NIL for a
term that has none, or NIL when no term has one."
  (if matrices
      (loop for matrix in matrices
            collect (if matrix (%core-image core matrix) core))
      (make-list count :initial-element core)))

(defun %same-objects-p (first second)
  "True when the lists FIRST and SECOND have the same objects. They are of one length, unless one
of them is empty."
  (and (eq (null first) (null second))
       (loop for a in first
             for b in second
             always (eq a b))))

(defun %from-left (cores factors touched count first last)
  "Put the images under COUNT terms, whose matrices are in TOUCHED from FIRST to LAST as %TOUCH
puts them there, into the simple vector CORES of a canonical train for the vector FACTORS, and
keep independent columns at each cut, up to one from LAST on that keeps them all. Returns the
place where that is."
  (declare (type simple-vector cores factors touched) (type matrix-size count first last))
  (let ((final (1- (length cores)))
        (carry nil)
        ;; The step before: its core, the dimension of its factor, what was handed to it, its
        ;; result, and the matrices.
        (old-core nil) (old-d nil) (old-carry nil) (old-result nil) (old-matrices nil))
    (loop for q of-type matrix-size from first
          for d = (svref factors q)
          for core = (svref cores q)
          for matrices = (and (<= q last) (svref touched q))
          do (if (and (eq core old-core) (eql d old-d) (eq carry old-carry) (< q last)
                      (or (eq matrices old-matrices) (%same-objects-p matrices old-matrices)))
                 ;; The same step again, which hands on the same matrix.
                 (setf (svref cores q) old-result)
                 (let ((before carry)
                       (parts (if (> q last)
                                  (list (%product carry core))
                                  (%handed-to carry (%core-images core matrices count)))))
                   (if (< q last)
                       (let ((tall (%side-by-side parts d)))
                         (multiple-value-bind (rest pivots) (%echelon tall)
                           (setf (svref cores q) (%same (%wide (%columns tall pivots) d) old-result)
                                 carry (%same rest carry))))
                       ;; From LAST on, the terms share the right index.
                       (let ((sum (if (rest parts) (%sum-of-parts parts) (first parts))))
                         (setf (svref cores q) sum)
                         (when (= q final)
                           (return q))
                         (let ((tall (%tall sum d)))
                           (multiple-value-bind (rest pivots) (%echelon tall)
                             (when (= (length pivots) (array-dimension tall 1))
                               (return q))
                             (setf (svref cores q) (%wide (%columns tall pivots) d)
                                   carry rest)))))
                   (setf old-core core
                         old-d d
                         old-carry before
                         old-result (svref cores q)
                         old-matrices matrices))))))

(defun %core-by-core (cores touched first last)
  "Put the image under one product of invertible matrices, which are in TOUCHED from FIRST to
LAST, into the simple vector CORES. The columns at each cut stay independent."
  (declare (type simple-vector cores touched))
  (loop for q from first to last
        for matrices = (svref touched q)
        when matrices
          do (setf (svref cores q)
                   (%same (%core-image (svref cores q) (first matrices))
                          (and (< first q) (svref cores (1- q)))))))

(defun %from-right (cores factors first end)
  "Put the simple vector CORES, for the vector FACTORS, in echelon form from the place END
down to a cut up to FIRST that hands nothing on. Returns what the first core hands on, or
NIL for nothing."
  (declare (type simple-vector cores factors) (type matrix-size first end))
  (let ((carry nil)
        ;; The step before: its core, the dimension of its factor, what was handed to it, its
        ;; result and what it handed on.
        (old-core nil) (old-d nil) (old-carry nil) (old-result nil) (old-next nil))
    (loop for q from end downto 0
          for core = (svref cores q)
          for d = (svref factors q)
          do (if (and (eq core old-core) (eql d old-d) (eq carry old-carry))
                 (setf (svref cores q) old-result
                       carry old-next)
                 (let ((before carry)
                       (product (if carry (%product core carry d) core)))
                   (multiple-value-bind (echelon pivots) (%echelon product)
                     (setf (svref cores q) (%same echelon (and (< (1+ q) (length cores))
                                                               (svref cores (1+ q))))
                           ;; A product in echelon form hands on the matrix 1.
                           carry (if (eq echelon product)
                                     nil
                                     (%same (%columns product pivots) before))))
                   (setf old-core core
                         old-d d
                         old-carry before
                         old-result (svref cores q)
                         old-next carry)))
             (when (and (null carry) (<= q first))
               (return nil))
          finally (return carry))))

(defun %change-of (carry size)
  "The matrix X of %CANONICAL-IMAGE for SIZE vectors, when the pass from the right hands on
CARRY at the end, or NIL for nothing."
  (if carry
      (%matrix (array-dimension carry 1) size (lambda (i j) (aref carry j i)))
      (%matrix size size (lambda (i j) (if (= i j) 1 0)))))

(defun %invertible-diagonal-p (matrix)
  "True when the square MATRIX has no 0 on its diagonal and nothing else elsewhere."
  (let ((d (array-dimension matrix 0)))
    (dotimes (i d t)
      (unless (dotimes (j d t)
                (when (eq (= i j) (zerop (aref matrix i j)))
                  (return nil)))
        (return nil)))))

(defun %scaled-core (core d diagonal leads)
  "CORE, for a factor of dimension D, with column b r + k times the entry of the matrix
DIAGONAL for the value b of the factor and times entry k of the vector LEADS. Either may
be NIL."
  (let ((right (floor (array-dimension core 1) d)))
    (%matrix (array-dimension core 0) (* d right)
             (lambda (i j)
               (let ((x (aref core i j)))
                 (if (eql x 0)
                     0
                     (multiple-value-bind (value k) (floor j right)
                       (* x
                          (if diagonal (aref diagonal value value) 1)
                          (if leads (svref leads k) 1)))))))))

(defun %leads (core)
  "The vector of the first entry of each row of CORE that is not 0."
  (coerce (loop for i below (array-dimension core 0)
                collect (loop for j from 0
                              for x = (aref core i j)
                              unless (eql x 0) return x))
          'simple-vector))

(defun %scale-cores (cores factors touched first last)
  "What %CANONICAL-CORES does for one term whose matrices, in TOUCHED from FIRST to LAST, are all
diagonal and invertible. An echelon form with its columns scaled is one with its rows
scaled, so nothing is eliminated."
  (declare (type simple-vector cores factors touched))
  (let ((leads nil))
    (loop for q from last downto 0
          for d = (svref factors q)
          for diagonal = (first (svref touched q))
          do (when (or diagonal leads)
               (let ((core (%scaled-core (svref cores q) d diagonal leads)))
                 (setf leads (%leads core)
                       (svref cores q)
                       ;; Often a phase that is handed on leaves the core as it was.
                       (%same (%matrix (array-dimension core 0) (array-dimension core 1)
                                       (lambda (i j)
                                         (let ((x (aref core i j)))
                                           (if (eql x 0) 0 (/ x (svref leads i))))))
                              (svref cores q)))
                 (when (every (lambda (lead) (eql lead 1)) leads)
                   (setf leads nil))))
             (when (and (null leads) (<= q first))
               (return)))
    (and leads
         (%matrix (length leads) (length leads)
                  (lambda (i j) (if (= i j) (svref leads i) 0))))))

(defun %canonical-cores (cores factors touched terms invertible-p)
  "Put the images under TERMS into the simple vector CORES of a canonical train for the vector
FACTORS, in canonical form. TOUCHED is a vector of NIL for each factor, and is one again
afterwards. INVERTIBLE-P is true when the sum of TERMS is known to be invertible. Returns what
the pass from the right hands on at the end, or NIL for nothing."
  (multiple-value-bind (first last) (%touch touched terms)
    (prog1 (cond ((rest terms)
                  (%from-right cores factors first
                               (%from-left cores factors touched (length terms) first last)))
                 ((every (lambda (part) (%invertible-diagonal-p (cdr part))) (first terms))
                  (%scale-cores cores factors touched first last))
                 (invertible-p
                  (%core-by-core cores touched first last)
                  (%from-right cores factors first last))
                 (t (%from-right cores factors first
                                 (%from-left cores factors touched 1 first last))))
      (fill touched nil :start first :end (1+ last)))))

(defun %terms-or-zero (terms factors)
  "TERMS, or one term with the matrix 0 for the first of the vector FACTORS when there are
none, which is the map to 0 as well."
  (or terms
      (let ((d (svref factors 0)))
        (list (list (cons 0 (%matrix d d (constantly 0))))))))

(defmethod %canonical-image-in-turn ((maps list) (basis tensor-train))
  "Change the cores that each map touches, in one vector, and make the canonical form again
only as far to each side as it can have changed."
  (let* ((factors (coerce (factor-dimensions basis) 'simple-vector))
         (cores (coerce (tensor-train-cores basis) 'simple-vector))
         (touched (make-array (length cores) :initial-element nil))
         (changes (loop for map in maps
                        for terms = (%terms-or-zero (linear-map-terms map) factors)
                        for size = (array-dimension (svref cores 0) 0)
                        collect (let ((carry (%canonical-cores cores factors touched terms
                                                               (and (null (rest terms))
                                                                    (unitary-factor map)))))
                                  (and carry (%change-of carry size))))))
    (values (%train (factor-dimensions basis) (coerce cores 'list)) changes)))

(defmethod %canonical-image ((map linear-map) (basis tensor-train))
  "One map in turn."
  (%check-same-space map basis)
  (multiple-value-bind (canonical changes) (%canonical-image-in-turn (list map) basis)
    (values canonical
            (or (first changes) (%change-of nil (basis-size canonical))))))

(defmethod inner-products ((first tensor-train) (second tensor-train))
  "Contract both trains together, from the right."
  (let ((products (%matrix 1 1 (constantly 1))) ; <a_j, b_i> in row i and column j.
        (last-a nil) (last-b nil) (last-d nil) (last-products nil))
    (loop for a in (reverse (tensor-train-cores first))
          for b in (reverse (tensor-train-cores second))
          for d in (reverse (factor-dimensions first))
          do ;; The same cores, for factors of one dimension, and the same products give the same
             ;; again.
             (unless (and (eq a last-a) (eq b last-b) (eql d last-d) (eq products last-products))
               (setf last-a a
                     last-b b
                     last-d d
                     last-products products
                     products (%same (%product (%product b products d) (%adjoint a)) products))))
    (%matrix (array-dimension products 1) (array-dimension products 0)
             (lambda (i j) (aref products j i)))))

;;; Drawn values
;;;
;;; The measurements go through the cores from the left. Those that found the same values so far
;;; have some vectors on the present cut, in the rows of a matrix M, and an operator on them, W.
;;; What stands right of the cut only counts by the inner products of its vectors.

(defun %unit-matrix (size)
  "The SIZE by SIZE matrix 1."
  (%matrix size size (lambda (i j) (if (= i j) 1 0))))

(defun %same-with-root (new old)
  "%SAME for two matrices that may have the root of 2 in them."
  (let ((q (%root-part new))
        (old-q (%root-part old)))
    (if (and (eq (null q) (null old-q))
             (eq (%rational-part old) (%same (%rational-part new) (%rational-part old)))
             (or (null q) (eq old-q (%same q old-q))))
        old
        new)))

(defun %products-to-the-right (cores factors &optional (last (%unit-matrix 1)))
  "For each of CORES, the inner products <r_j, r_i>, in row i and column j, of the vectors that
the cores after it make, times a positive number. LAST has them for the last of CORES."
  (let ((products last)
        (all '())
        (last-core nil)
        (last-d nil)
        (last-products nil))
    (loop for core in (reverse cores)
          for d in (reverse factors)
          do (push products all)
             ;; The same core, for a factor of the same dimension, and the same products give the
             ;; same again.
             (unless (and (eq core last-core) (eql d last-d) (eq products last-products))
               (setf last-core core
                     last-d d
                     last-products products
                     products (%same-with-root
                               (%jointly-primitive
                                (%with-each-part (lambda (products)
                                                   (%product (%product core products d)
                                                             (%adjoint core)))
                                                 products))
                               products))))
    all))

(defun %on-both-values (weights d)
  "The operator WEIGHTS on vectors, for the D times as many rows that %TALL makes of them when
nobody looks at the value of the factor."
  (%with-each-part (lambda (weights)
                     (let ((size (* d (array-dimension weights 0))))
                       (%matrix size size
                                (lambda (i j)
                                  (multiple-value-bind (i value) (floor i d)
                                    (multiple-value-bind (j other) (floor j d)
                                      (if (= value other) (aref weights i j) 0)))))))
                   weights))

(defun %fewest-rows (rows weights)
  "The operator WEIGHTS on the vectors ROWS, on no more vectors than the cut has places, and
those."
  (let ((width (array-dimension rows 1)))
    (if (<= (array-dimension rows 0) width)
        (values rows weights)
        (let ((across (%matrix width (array-dimension rows 0) (lambda (i j) (aref rows j i)))))
          (values (%unit-matrix width)
                  (%jointly-primitive (%root-two-conjugated across weights)))))))

(defun %draw-from-the-left (cores factors products rows weights positions number split)
  "What %DRAW-VALUES returns, for CORES with FACTORS and their PRODUCTS-TO-THE-RIGHT, and the matrix
WEIGHTS on the vectors ROWS on the cut before them. Go through the cores once for each list of
values that comes out, and no further than the last of POSITIONS."
  (let ((found '())
        ;; What is left to do: the cores, factors and products from a place on, the number of that
        ;; place, the positions from there on, the rows, the operator on them, the values so far,
        ;; the last first, and how many measurements found them.
        (left (list (list cores factors products 0 positions rows weights '() number))))
    (loop while left
          do (destructuring-bind (cores factors products place positions rows weights values number)
                 (pop left)
               (if (null positions)
                   (push (cons (reverse values) number) found)
                   (let* ((d (first factors))
                          (moved (%product rows (first cores)))
                          (width (floor (array-dimension moved 1) d)))
                     (flet ((later (positions rows weights values number)
                              (push (list (rest cores) (rest factors) (rest products) (1+ place)
                                          positions rows weights values number)
                                    left)))
                       (if (< place (first positions))
                           (multiple-value-bind (rows weights)
                               (%fewest-rows (%tall moved d) (%on-both-values weights d))
                             (later positions rows weights values number))
                           (let* ((parts (loop for value below d
                                               collect (%column-block moved (* value width) width)))
                                  (counts (%split-number
                                           number
                                           (loop for part in parts
                                                 collect (%weight-on
                                                          weights
                                                          (%with-each-part
                                                           (lambda (products)
                                                             (%product (%product part products)
                                                                       (%adjoint part)))
                                                           (first products))))
                                           split)))
                             ;; The first value is taken from LEFT first, so it is put there last.
                             (loop for value from (1- d) downto 0
                                   for part in (reverse parts)
                                   for count in (reverse counts)
                                   unless (zerop count)
                                     do (later (rest positions) (%primitive part) weights
                                               (cons value values) count)))))))))
    (nreverse found)))

(defmethod %draw-values ((basis tensor-train) weights positions number split)
  "Go through the cores from the left."
  (let ((cores (tensor-train-cores basis))
        (factors (factor-dimensions basis)))
    (%draw-from-the-left cores factors (%products-to-the-right cores factors)
                         (%unit-matrix (basis-size basis)) weights positions number split)))

(defmethod %draw-root-two-values ((basis tensor-train) weights positions number split)
  "The same without the core of the added factor, which nobody looks at. The inner products of the
vectors V r_i that it makes are the last ones to the right."
  (let* ((cores (tensor-train-cores basis))
         (factors (factor-dimensions basis))
         (added (first (last cores)))
         (products (%root-two-matrix
                    (%product added (%adjoint added))
                    (%product (%product added (%transposed *products-with-the-root*))
                              (%adjoint added)))))
    (%draw-from-the-left (butlast cores) (butlast factors)
                         (%products-to-the-right (butlast cores) (butlast factors) products)
                         (%unit-matrix (basis-size basis)) weights positions number split)))

;;; Parts

(defparameter *most-values-kept* 16
  "The most lists of values of the factors that stay for which %TRACED-OUT writes their matrix.")

(defun %slices-of-core (core d)
  "For each value of the factor of dimension D, the transpose of its part of CORE."
  (let ((width (floor (array-dimension core 1) d)))
    (loop for value below d
          collect (%transposed (%column-block core (* value width) width)))))

(defmethod %traced-out ((basis tensor-train) weights positions)
  "For few values that stay, go through the cores from the left with the operator that is left on
the cut for each two lists of them. At the end it is a number, the entry of the matrix."
  (let* ((dimensions (factor-dimensions basis))
         (kept (loop for position in positions collect (nth position dimensions)))
         (size (reduce #'* kept)))
    (if (> size *most-values-kept*)
        (call-next-method)
        ;; ON-CUT[i, j] is the matrix E with the sum over l and m of E[l, m] |r_l><r_m| for what is
        ;; to the right, after the values of i and j were kept on both sides.
        (let ((on-cut (make-array '(1 1) :initial-element weights))
              (count 1))
          (loop for core in (tensor-train-cores basis)
                for d in dimensions
                for place from 0
                for slices = (coerce (%slices-of-core core d) 'simple-vector)
                do (flet ((moved (e value other)
                            (%product (svref slices value)
                                      (%product e (%adjoint (svref slices other))))))
                     (setf on-cut
                           (if (member place positions)
                               (%matrix (* d count) (* d count)
                                        (lambda (row column)
                                          (multiple-value-bind (i value) (floor row d)
                                            (multiple-value-bind (j other) (floor column d)
                                              (moved (aref on-cut i j) value other)))))
                               (%matrix count count
                                        (lambda (i j)
                                          (%sum-of-parts
                                           (loop for value below d
                                                 collect (moved (aref on-cut i j) value value))))))
                           count (array-dimension on-cut 0))))
          (values (encode-basis 'tensor-train kept
                                (loop for k below size
                                      collect (loop for j below size collect (if (= j k) 1 0))))
                  (%matrix size size (lambda (i j) (aref (aref on-cut i j) 0 0))))))))

(defmethod tensor-basis ((first tensor-train) (second tensor-train))
  "One train after the other. The right index of FIRST becomes the number of
the vector of SECOND, which each core of FIRST then has to carry along."
  (let ((carried (basis-size second)))
    (%train
     (append (factor-dimensions first) (factor-dimensions second))
     (append
      (loop for core in (tensor-train-cores first)
            for d in (factor-dimensions first)
            collect (let ((right (floor (array-dimension core 1) d))
                          (carried carried))
                      ;; left index (i, n), right index (k, n)
                      (%matrix (* carried (array-dimension core 0)) (* d right carried)
                               (lambda (row column)
                                 (multiple-value-bind (i n) (floor row carried)
                                   (multiple-value-bind (value rest) (floor column (* right carried))
                                     (multiple-value-bind (k m) (floor rest carried)
                                       (if (= n m)
                                           (aref core i (+ k (* value right)))
                                           0))))))))
      (tensor-train-cores second)))))

(defmethod split-basis ((basis tensor-train) count)
  "Cut the train. The right part is the cores after the cut, whose left index now
numbers its vectors. Each core of the left part has to carry that number along
until the last one, where it chooses the right index."
  (let* ((factors (factor-dimensions basis))
         (cores (tensor-train-cores basis))
         (last (1- count))
         (carried (array-dimension (nth count cores) 0)))
    (values
     (%train
      (subseq factors 0 count)
      (loop for core in cores
            for d in factors
            for position from 0 to last
            for right = (floor (array-dimension core 1) d)
            collect
            (let ((core core) (right right) (last-p (= position last)))
              ;; left index (i, n); right index (k, n), or none for the last
              (%matrix (* carried (array-dimension core 0)) (if last-p d (* d right carried))
                       (lambda (row column)
                         (multiple-value-bind (i n) (floor row carried)
                           (if last-p
                               (aref core i (+ n (* column right)))
                               (multiple-value-bind (value rest) (floor column (* right carried))
                                 (multiple-value-bind (k m) (floor rest carried)
                                   (if (= n m)
                                       (aref core i (+ k (* value right)))
                                       0))))))))))
     (%train (nthcdr count factors) (nthcdr count cores)))))

;;; A stream of octets

(defun %write-natural (n sink)
  "Send the octets of N to SINK, seven bits each, the lowest first."
  (loop
    (multiple-value-bind (rest low) (floor n 128)
      (when (zerop rest)
        (funcall sink low)
        (return))
      (funcall sink (+ 128 low))
      (setf n rest))))

(defun %read-natural (source)
  "The number that %WRITE-NATURAL sent, from SOURCE."
  (loop for shift from 0 by 7
        for octet = (funcall source)
        sum (ash (logand octet 127) shift)
        while (> octet 127)))

(defun %write-integer (n sink)
  "Send the integer N, its sign in the lowest bit."
  (%write-natural (if (minusp n) (1- (* -2 n)) (* 2 n)) sink))

(defun %read-integer (source)
  "The integer that %WRITE-INTEGER sent, from SOURCE."
  (let ((n (%read-natural source)))
    (if (oddp n) (- (/ (1+ n) 2)) (/ n 2))))

(defun %write-rational (x sink)
  "Send the numerator of X and the denominator."
  (%write-integer (numerator x) sink)
  (%write-natural (denominator x) sink))

(defun %read-rational (source)
  "The rational that %WRITE-RATIONAL sent, from SOURCE."
  (let ((numerator (%read-integer source))
        (denominator (%read-natural source)))
    (when (zerop denominator)
      (hl-error "The stream of a basis has a denominator of 0."))
    (/ numerator denominator)))

(defparameter *tensor-train-format* 1
  "The number of the stream format of tensor trains, sent first.")

(defmethod write-basis ((basis tensor-train) sink)
  "Send the format, the factors, the number of vectors and the cuts, and then
the entries of each core, row by row, from left to right."
  (check-type sink function)
  (%write-natural *tensor-train-format* sink)
  (%write-natural (length (factor-dimensions basis)) sink)
  (dolist (n (append (factor-dimensions basis) (list (basis-size basis)) (cut-sizes basis)))
    (%write-natural n sink))
  (dolist (core (tensor-train-cores basis) basis)
    (dotimes (k (array-total-size core))
      (let ((x (row-major-aref core k)))
        (%write-rational (realpart x) sink)
        (%write-rational (imagpart x) sink)))))

(defmethod read-basis ((encoding (eql 'tensor-train)) source)
  "Read what WRITE-BASIS sent."
  (check-type source function)
  (let ((format (%read-natural source)))
    (unless (= format *tensor-train-format*)
      (hl-error "~D is no known format of a tensor train." format)))
  (flet ((naturals (count)
           (loop repeat count collect (%read-natural source))))
    (let* ((count (%read-natural source))
           (factors (naturals count))
           (lefts (naturals count)))
      (when (or (zerop count) (some #'zerop factors))
        (hl-error "The stream of a tensor train has no factor, or one of dimension 0."))
      (%train factors
              (loop for (left right) on lefts
                    for d in factors
                    collect (%matrix left (* d (or right 1))
                                     (lambda (i j)
                                       (declare (ignore i j))
                                       (let ((real (%read-rational source)))
                                         (complex real (%read-rational source))))))))))
