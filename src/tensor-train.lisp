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
  (let ((right (floor (array-dimension core 1) d)))
    (%matrix (* d (array-dimension core 0)) right
             (lambda (i j)
               (multiple-value-bind (left value) (floor i d)
                 (aref core left (+ j (* right value))))))))

(defun %wide (matrix d)
  "The inverse of %TALL."
  (let ((right (array-dimension matrix 1)))
    (%matrix (floor (array-dimension matrix 0) d) (* d right)
             (lambda (i j)
               (multiple-value-bind (value k) (floor j right)
                 (aref matrix (+ (* d i) value) k))))))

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
            do (let ((core (if carry (%wide (%product (%tall core d) carry) d) core)))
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
  (let* ((d (array-dimension matrix 0))
         (right (floor (array-dimension core 1) d)))
    (%matrix (array-dimension core 0) (* d right)
             (lambda (i j)
               (multiple-value-bind (value k) (floor j right)
                 (let ((sum 0))
                   (dotimes (b d sum)
                     (let ((x (aref matrix value b)))
                       (unless (eql x 0)
                         (incf sum (* x (aref core i (+ k (* b right))))))))))))))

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

(defun %touched-range (terms)
  "The first and the last position that TERMS have a matrix for, or 0 twice when there is
none."
  (let ((positions (loop for term in terms append (mapcar #'car term))))
    (if positions
        (values (reduce #'min positions) (reduce #'max positions))
        (values 0 0))))

(defun %sum-core (images d first-p last-p)
  "The core for a factor of dimension D of a sum of trains that have the cores IMAGES
there. All of them share the left index if FIRST-P and the right index if LAST-P."
  (let* ((images (coerce images 'simple-vector))
         (count (length images))
         (left (array-dimension (svref images 0) 0))
         (right (floor (array-dimension (svref images 0) 1) d))
         (width (if last-p right (* count right))))
    (%matrix (if first-p left (* count left)) (* d width)
             (lambda (i j)
               (multiple-value-bind (value rest) (floor j width)
                 (multiple-value-bind (row-term row) (floor i left)
                   (multiple-value-bind (column-term k) (floor rest right)
                     (let ((column (+ k (* value right))))
                       (cond ((and first-p last-p)
                              (loop for image across images sum (aref image row column)))
                             (first-p (aref (svref images column-term) row column))
                             ((or last-p (= row-term column-term))
                              (aref (svref images row-term) row column))
                             (t 0))))))))))

(defun %identity-p (matrix)
  "True for a square matrix with 1 on its diagonal and 0 elsewhere."
  (destructuring-bind (rows columns) (array-dimensions matrix)
    (and (= rows columns)
         (dotimes (i rows t)
           (unless (dotimes (j columns t)
                     (unless (eql (aref matrix i j) (if (= i j) 1 0))
                       (return nil)))
             (return nil))))))

(defun %canonical-cores (cores factors first last)
  "Put the simple vector CORES of a train for the vector FACTORS in canonical form, when
only those from FIRST to LAST have changed since it was in that form. Returns the
matrix X of %CANONICAL-IMAGE."
  (let ((size (array-dimension (svref cores 0) 0))
        (final (1- (length cores)))
        (carry nil)
        (end first))
    ;; From the left: keep independent columns, up to a cut after LAST that keeps them all.
    (loop for q from first
          for d = (svref factors q)
          for core = (if carry (%product carry (svref cores q)) (svref cores q))
          do (setf (svref cores q) core
                   end q)
             (when (= q final)
               (return))
             (let ((tall (%tall core d)))
               (multiple-value-bind (rest pivots) (%echelon tall)
                 (cond ((< (length pivots) (array-dimension tall 1))
                        (setf (svref cores q) (%wide (%columns tall pivots) d)
                              carry rest))
                       ((>= q last) (return))
                       (t (setf carry nil))))))
    ;; From the right: echelon forms, down to a cut up to FIRST that hands on nothing.
    (setf carry nil)
    (loop for q from end downto 0
          for d = (svref factors q)
          for core = (if carry
                         (%wide (%product (%tall (svref cores q) d) carry) d)
                         (svref cores q))
          do (multiple-value-bind (echelon pivots) (%echelon core)
               (setf (svref cores q) echelon
                     carry (%columns core pivots)))
             (when (%identity-p carry)
               (setf carry nil)
               (when (<= q first)
                 (return))))
    (if carry
        (%matrix (array-dimension carry 1) size (lambda (i j) (aref carry j i)))
        (%matrix size size (lambda (i j) (if (= i j) 1 0))))))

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

(defun %scale-cores (cores factors term first last)
  "What %CANONICAL-CORES does, and the images themselves, for a TERM whose matrices are all
diagonal and invertible. An echelon form with its columns scaled is one with its rows
scaled, so nothing is eliminated."
  (let ((size (array-dimension (svref cores 0) 0))
        (leads nil))
    (loop for q from last downto 0
          for d = (svref factors q)
          for diagonal = (cdr (assoc q term))
          do (when (or diagonal leads)
               (let ((core (%scaled-core (svref cores q) d diagonal leads)))
                 (setf leads (%leads core)
                       (svref cores q)
                       (%matrix (array-dimension core 0) (array-dimension core 1)
                                (lambda (i j)
                                  (let ((x (aref core i j)))
                                    (if (eql x 0) 0 (/ x (svref leads i)))))))
                 (when (every (lambda (lead) (eql lead 1)) leads)
                   (setf leads nil))))
             (when (and (null leads) (<= q first))
               (return)))
    (%matrix size size
             (lambda (i j)
               (cond ((/= i j) 0)
                     (leads (svref leads i))
                     (t 1))))))

(defmethod %canonical-image ((map linear-map) (basis tensor-train))
  "Change the cores that the map touches, and make the canonical form again only as far
to each side as it can have changed."
  (%check-same-space map basis)
  (let* ((factors (coerce (factor-dimensions basis) 'simple-vector))
         (cores (coerce (tensor-train-cores basis) 'simple-vector))
         (terms (or (linear-map-terms map)
                    ;; No terms are the map to 0.
                    (let ((d (svref factors 0)))
                      (list (list (cons 0 (%matrix d d (constantly 0)))))))))
    (multiple-value-bind (first last) (%touched-range terms)
      (let ((change
              (if (and (null (rest terms))
                       (every (lambda (part) (%invertible-diagonal-p (cdr part))) (first terms)))
                  (%scale-cores cores factors (first terms) first last)
                  (loop for q from first to last
                        for core = (svref cores q)
                        do (setf (svref cores q)
                                 (%sum-core (loop for term in terms
                                                  for part = (assoc q term)
                                                  collect (if part
                                                              (%core-image core (cdr part))
                                                              core))
                                            (svref factors q) (= q first) (= q last)))
                        finally (return (%canonical-cores cores factors first last))))))
        (values (%train (factor-dimensions basis) (coerce cores 'list)) change)))))

(defmethod inner-products ((first tensor-train) (second tensor-train))
  "Contract both trains together, from the right."
  (let ((contraction (%matrix 1 1 (constantly 1))))
    (loop for a in (reverse (tensor-train-cores first))
          for b in (reverse (tensor-train-cores second))
          for d in (reverse (factor-dimensions first))
          do (let* ((right-a (array-dimension contraction 0))
                    (right-b (array-dimension contraction 1))
                    (sum (%matrix (array-dimension a 0) (array-dimension b 0) (constantly 0))))
               (dotimes (value d)
                 (let ((half (%matrix right-a (array-dimension b 0)
                                      (lambda (k j)
                                        (loop for l below right-b
                                              sum (* (aref contraction k l)
                                                     (aref b j (+ l (* value right-b)))))))))
                   (dotimes (i (array-dimension a 0))
                     (dotimes (k right-a)
                       (let ((x (conjugate (aref a i (+ k (* value right-a))))))
                         (unless (eql x 0)
                           (dotimes (j (array-dimension b 0))
                             (incf (aref sum i j) (* x (aref half k j))))))))))
               (setf contraction sum)))
    contraction))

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

(defun %write-rational (x sink)
  "Send the numerator of X, its sign in the lowest bit, and the denominator."
  (let ((n (numerator x)))
    (%write-natural (if (minusp n) (1- (* -2 n)) (* 2 n)) sink)
    (%write-natural (denominator x) sink)))

(defun %read-rational (source)
  "The rational that %WRITE-RATIONAL sent, from SOURCE."
  (let ((n (%read-natural source))
        (denominator (%read-natural source)))
    (when (zerop denominator)
      (hl-error "The stream of a tensor train has a denominator of 0."))
    (/ (if (oddp n) (- (/ (1+ n) 2)) (/ n 2)) denominator)))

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
