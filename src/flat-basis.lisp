;;;; flat-basis.lisp -- lists of vectors with every entry, an encoding of subspaces

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; A tensor train is small when the parts of a system depend little on each other, and grows
;;;; without limit otherwise. A flat basis has every entry of every vector, so its size is that
;;;; of the space and nothing else matters: it can't grow, and a linear map on two factors goes
;;;; through the entries once. It serves for up to about 25 factors of dimension 2.
;;;;
;;;; The canonical form is the reduced row echelon form of all the vectors, which is that of a
;;;; tensor train as well. So both encodings keep one basis for one space.

(in-package #:hyperlattices/flat-basis)

(defclass flat-basis ()
  ((factors :initarg :factors :reader factor-dimensions
            :documentation "List of the dimensions of the factors, from left to right.")
   (rows :initarg :rows :reader flat-basis-rows
         :documentation "List of the vectors, each a FLAT-ROW."))
  (:documentation "A list of vectors in a tensor product of finite-dimensional spaces, kept with all
their entries, which are rationals and complex rationals. Make instances with ENCODE-BASIS,
ENCODE-PRODUCT or READ-BASIS."))

(defparameter *largest-dimension* (expt 2 30)
  "The largest dimension of a space whose vectors are listed.")

(defun %checked-dimension (factors)
  "The product of FACTORS. Signals an error when a vector would have too many entries."
  (let ((dimension (reduce #'* factors)))
    (when (> dimension *largest-dimension*)
      (hl-error "A vector in ~A has too many entries to list. A tensor train lists none."
                (%factors-name factors)))
    dimension))

(defun %flat (factors rows)
  "The flat basis of ROWS for FACTORS."
  (make-instance 'flat-basis :factors factors :rows rows))

(defun %size (basis)
  "The number of entries of a vector of BASIS."
  (reduce #'* (factor-dimensions basis)))

(defmethod print-object ((basis flat-basis) stream)
  "Print the number of vectors and the factors."
  (print-unreadable-object (basis stream :type t)
    (format stream "~D vector~:P in ~A"
            (basis-size basis) (%factors-name (factor-dimensions basis)))))

;;; Making and reading them

(defun %encoded-row (vector)
  "The sequence VECTOR of complex rationals as a row."
  (let* ((common (reduce #'lcm vector :key #'%common-denominator :initial-value 1))
         (bound (* common (reduce #'max vector
                                  :key (lambda (x) (max (abs (realpart x)) (abs (imagpart x))))
                                  :initial-value 0)))
         (row (%new-row (length vector) bound (/ common)))
         (place 0))
    (map nil (lambda (x)
               (let ((whole (* common x)))
                 (setf (aref (row-real-parts row) place) (realpart whole)
                       (aref (row-imaginary-parts row) place) (imagpart whole))
                 (incf place)))
         vector)
    (%settled row)))

(defmethod encode-basis ((encoding (eql 'flat-basis)) factors vectors)
  "One row for each vector."
  (let ((dimension (%checked-dimension factors)))
    (dolist (vector vectors)
      (%check-vector vector dimension))
    (%flat factors (mapcar #'%encoded-row vectors))))

(defmethod encode-product ((encoding (eql 'flat-basis)) factors vectors)
  "Multiply the rows together from the right."
  (%checked-dimension factors)
  (loop for vector in vectors
        for d in factors
        do (%check-vector vector d))
  (%flat factors (list (reduce #'%product-row (mapcar #'%encoded-row vectors) :from-end t))))

(defun %row-entry (row place)
  "The entry of ROW at PLACE."
  (* (row-scale row)
     (complex (aref (row-real-parts row) place) (aref (row-imaginary-parts row) place))))

(defmethod decode-basis ((basis flat-basis))
  "List the entries."
  (loop for row in (flat-basis-rows basis)
        collect (loop for place below (%row-length row) collect (%row-entry row place))))

(defmethod basis-size ((basis flat-basis))
  "Count the rows."
  (length (flat-basis-rows basis)))

(defmethod cut-sizes ((basis flat-basis))
  "Those of the tensor train of the same span."
  (cut-sizes (canonical-form (encode-basis 'tensor-train (factor-dimensions basis)
                                           (decode-basis basis)))))

;;; Canonical form

(defun %lead (row)
  "The place of the first entry of ROW that is not 0, or NIL."
  (let ((re (row-real-parts row))
        (im (row-imaginary-parts row)))
    (%with-typed-parts (re im) (row-bound row)
      (dotimes (place (length re))
        (unless (and (eql 0 (part re place)) (eql 0 (part im place)))
          (return place))))))

(defun %unit-row (row lead)
  "ROW divided by its entry at LEAD, which is not 0. The integers have no common divisor, and the one
at LEAD is positive, so equal vectors have equal rows."
  (let* ((x (complex (aref (row-real-parts row) lead) (aref (row-imaginary-parts row) lead)))
         (turned (if (and (rationalp x) (plusp x))
                     (%settled (%copied-row row))
                     (%sum-of-rows (list (conjugate x)) (list row) (%row-length row)))))
    (setf (row-scale turned) (/ (aref (row-real-parts turned) lead)))
    turned))

(defun %echelon-rows (rows)
  "The reduced row echelon form of the list ROWS, without rows of 0, and the list of the places of
their leading entries."
  (let ((done '()))                     ; Conses (LEAD . ROW).
    (flet ((without (row lead pivot)
             "ROW less the multiple of PIVOT that makes the entry at LEAD 0."
             (let ((x (%row-entry row lead)))
               (if (eql x 0)
                   row
                   (%sum-of-rows (list 1 (- x)) (list row pivot) (%row-length row))))))
      (dolist (row rows)
        (loop for (lead . pivot) in done
              do (setf row (without row lead pivot)))
        (let ((lead (%lead row)))
          (when lead
            (let ((pivot (%unit-row row lead)))
              (setf done (acons lead pivot
                                (loop for (other . row) in done
                                      collect (cons other (without row lead pivot)))))))))
      (let ((sorted (sort done #'< :key #'car)))
        (values (loop for (lead . row) in sorted collect (%unit-row row lead))
                (mapcar #'car sorted))))))

(defmethod canonical-form ((basis flat-basis))
  "The reduced row echelon form."
  (%flat (factor-dimensions basis) (values (%echelon-rows (flat-basis-rows basis)))))

(defun %same-row-p (first second)
  "True when two rows have the same entries, as canonical rows have for one vector."
  (and (= (row-scale first) (row-scale second))
       (every #'= (row-real-parts first) (row-real-parts second))
       (every #'= (row-imaginary-parts first) (row-imaginary-parts second))))

(defmethod basis-equal-p ((first flat-basis) (second flat-basis))
  "Compare the factors and the rows."
  (and (equal (factor-dimensions first) (factor-dimensions second))
       (= (basis-size first) (basis-size second))
       (every #'%same-row-p (flat-basis-rows first) (flat-basis-rows second))))

;;; The operations

(defmethod append-bases ((first flat-basis) (second flat-basis))
  "Share the rows."
  (%flat (factor-dimensions first)
         (append (flat-basis-rows first) (flat-basis-rows second))))

(defmethod combine-basis (weights (basis flat-basis))
  "One sum of rows for each row of WEIGHTS."
  (%flat (factor-dimensions basis)
         (loop for i below (array-dimension weights 0)
               collect (%sum-of-rows (loop for j below (array-dimension weights 1)
                                           collect (aref weights i j))
                                     (flat-basis-rows basis)
                                     (%size basis)))))

(defmethod inner-products ((first flat-basis) (second flat-basis))
  "One for each two rows."
  (let ((rows (coerce (flat-basis-rows first) 'simple-vector))
        (columns (coerce (flat-basis-rows second) 'simple-vector)))
    (if (eq first second)
        ;; The other half is the conjugate of this one.
        (let ((products (make-array (list (length rows) (length rows)))))
          (dotimes (i (length rows) products)
            (loop for j from i below (length rows)
                  for product = (%inner-product (svref rows i) (svref rows j))
                  do (setf (aref products i j) product
                           (aref products j i) (conjugate product)))))
        (%matrix (length rows) (length columns)
                 (lambda (i j) (%inner-product (svref rows i) (svref columns j)))))))

(defun %product-row (first second)
  "The tensor product of two rows."
  (let* ((size (%row-length second))
         (new (%new-row (* size (%row-length first))
                        (* 2 (row-bound first) (row-bound second))
                        (* (row-scale first) (row-scale second)))))
    (dotimes (i (%row-length first) (%settled new))
      (let ((a (aref (row-real-parts first) i))
            (b (aref (row-imaginary-parts first) i)))
        (unless (and (eql a 0) (eql b 0))
          (dotimes (j size)
            (let ((c (aref (row-real-parts second) j))
                  (d (aref (row-imaginary-parts second) j))
                  (place (+ j (* i size))))
              (setf (aref (row-real-parts new) place) (- (* a c) (* b d))
                    (aref (row-imaginary-parts new) place) (+ (* a d) (* b c))))))))))

(defmethod tensor-basis ((first flat-basis) (second flat-basis))
  "One row for each two rows."
  (let ((factors (append (factor-dimensions first) (factor-dimensions second))))
    (%checked-dimension factors)
    (%flat factors
           (loop for a in (flat-basis-rows first)
                 append (loop for b in (flat-basis-rows second) collect (%product-row a b))))))

(defun %slices (row size)
  "ROW cut into rows of SIZE entries."
  (loop for start from 0 below (%row-length row) by size
        collect (let ((slice (%new-row size (row-bound row) (row-scale row))))
                  (replace (row-real-parts slice) (row-real-parts row) :start2 start)
                  (replace (row-imaginary-parts slice) (row-imaginary-parts row) :start2 start)
                  slice)))

(defmethod split-basis ((basis flat-basis) count)
  "The slices for the values of the factors before COUNT span the second basis. Its leading
entries tell how much of each vector of it a slice holds."
  (let* ((factors (factor-dimensions basis))
         (left (subseq factors 0 count))
         (right (nthcdr count factors))
         (size (reduce #'* right))
         (slices (loop for row in (flat-basis-rows basis) collect (%slices row size))))
    (multiple-value-bind (rows leads) (%echelon-rows (reduce #'append slices :from-end t))
      (values (%flat left
                     (loop for cut in slices
                           append (loop for lead in leads
                                        collect (%encoded-row (loop for slice in cut
                                                                    collect (%row-entry slice lead))))))
              (%flat right rows)))))

;;; Linear maps

(defparameter *largest-matrix* 32
  "The most rows of a matrix that a linear map is made into. One on more values acts term by term.")

(defun %touched-positions (terms)
  "The increasing list of the factors that a term of TERMS has a matrix for."
  (sort (remove-duplicates (loop for term in terms append (mapcar #'car term))) #'<))

(defun %terms-as-matrix (terms positions dimensions)
  "The matrix of the linear map with TERMS on the factors at POSITIONS among DIMENSIONS."
  (let* ((sizes (loop for position in positions collect (nth position dimensions)))
         (size (reduce #'* sizes))
         (parts (loop for term in terms
                      collect (loop for position in positions collect (cdr (assoc position term))))))
    (%matrix size size
             (lambda (row column)
               (loop for term in parts
                     sum (let ((product 1) (i row) (j column))
                           (loop for matrix in (reverse term)
                                 for d in (reverse sizes)
                                 until (eql product 0)
                                 do (multiple-value-bind (next-i value-i) (floor i d)
                                      (multiple-value-bind (next-j value-j) (floor j d)
                                        (setf product (* product
                                                         (cond (matrix (aref matrix value-i value-j))
                                                               ((= value-i value-j) 1)
                                                               (t 0)))
                                              i next-i
                                              j next-j))))
                           product))))))

(defun %nmoved-row (row terms dimensions)
  "ROW after the linear map with TERMS. ROW may be changed, and must not be used again."
  (let* ((positions (%touched-positions terms))
         (size (reduce #'* positions :key (lambda (position) (nth position dimensions)))))
    (cond ((and positions (<= size *largest-matrix*))
           (%nact row (%terms-as-matrix terms positions dimensions) positions dimensions))
          (t
           (%sum-of-rows (loop repeat (length terms) collect 1)
                         (loop for term in terms
                               collect (let ((image (%copied-row row)))
                                         (loop for (position . matrix) in term
                                               do (setf image (%nact image matrix (list position)
                                                                     dimensions)))
                                         image))
                         (%row-length row))))))

(defmethod transform-basis ((map linear-map) (basis flat-basis))
  "Change a copy of each row."
  (%check-same-space map basis)
  (let ((dimensions (factor-dimensions basis)))
    (%flat dimensions
           (loop for row in (flat-basis-rows basis)
                 collect (%settled (%nmoved-row (%copied-row row) (linear-map-terms map)
                                                dimensions))))))

(defmethod %joined-for ((basis flat-basis) maps)
  "One after another. A joined map on many factors would have to go term by term."
  (let ((factors (factor-dimensions basis)))
    (loop for map in maps
          collect (if (consp map) (place-linear-map (first map) (rest map) factors) map))))

(defmethod %canonical-image-in-turn ((maps list) (basis flat-basis))
  "Move each row by all of MAPS, and then make one canonical form. All of the change is that of the
last map."
  (if (null maps)
      (values basis '())
      (let* ((dimensions (factor-dimensions basis))
             (rows (loop for old in (flat-basis-rows basis)
                         collect (let ((row (%copied-row old)))
                                   (dolist (map maps row)
                                     (setf row (%nmoved-row row (linear-map-terms map) dimensions)))))))
        (multiple-value-bind (echelon leads) (%echelon-rows rows)
          (values (%flat dimensions echelon)
                  (append (make-list (1- (length maps)) :initial-element nil)
                          (list (%matrix (length leads) (length rows)
                                         (lambda (i j)
                                           (%row-entry (nth j rows) (nth i leads)))))))))))

(defmethod %canonical-image ((map linear-map) (basis flat-basis))
  "One map in turn."
  (%check-same-space map basis)
  (multiple-value-bind (canonical changes) (%canonical-image-in-turn (list map) basis)
    (values canonical (first changes))))

;;; Drawn values and parts

(defun %weight-at (rows weights)
  "A function of a place. It returns the entry there on the diagonal of the operator that has the
matrix WEIGHTS on the vector ROWS, times a positive number that is the same for all places."
  (if (= 1 (length rows))
      (let ((re (row-real-parts (svref rows 0)))
            (im (row-imaginary-parts (svref rows 0))))
        (lambda (place)
          (let ((x (aref re place))
                (y (aref im place)))
            (+ (* x x) (* y y)))))
      (lambda (place)
        (let ((sum 0))
          (dotimes (i (length rows) (realpart sum))
            (let ((x (%row-entry (svref rows i) place)))
              (unless (eql x 0)
                (dotimes (j (length rows))
                  (incf sum (* (aref weights i j) x
                               (conjugate (%row-entry (svref rows j) place))))))))))))

(defun %sums-by-values (basis weights positions)
  "The vector of the sums of the weights of all places whose factors at POSITIONS have the same
values, by these values, the last of them changing fastest."
  (let* ((dimensions (factor-dimensions basis))
         (distances (%distances dimensions positions))
         (weight (%weight-at (coerce (flat-basis-rows basis) 'simple-vector) weights))
         (sums (make-array (length distances) :initial-element 0)))
    (%for-each-start (lambda (start count step)
                       (loop repeat count
                             for place from start by step
                             do (dotimes (k (length distances))
                                  (incf (svref sums k)
                                        (funcall weight (+ place (svref distances k)))))))
                     (%start-groups dimensions positions))
    sums))

(defun %draw-from-table (table dimensions number split)
  "What %DRAW-VALUES returns, for factors with DIMENSIONS and the vector TABLE of the weights of
their lists of values. Those of shorter lists are sums of these."
  (let ((tables (list table)))
    (loop for d in (reverse (rest dimensions))
          do (let* ((longer (first tables))
                    (sums (make-array (floor (length longer) d) :initial-element 0)))
               (dotimes (k (length longer))
                 (setf (svref sums (floor k d))
                       (exact-sum (svref sums (floor k d)) (svref longer k))))
               (push sums tables)))
    (labels ((go-on (tables dimensions place values number)
               (if (null tables)
                   (list (cons (reverse values) number))
                   (loop with d = (first dimensions)
                         for value from 0
                         for count in (%split-number number
                                                     (loop for value below d
                                                           collect (svref (first tables)
                                                                          (+ value (* d place))))
                                                     split)
                         unless (zerop count)
                           append (go-on (rest tables) (rest dimensions) (+ value (* d place))
                                         (cons value values) count)))))
      (go-on tables dimensions 0 '() number))))

(defmethod %draw-values ((basis flat-basis) weights positions number split)
  "Go through the vectors once for the weight of each list of values."
  (%draw-from-table (%sums-by-values basis weights positions)
                    (loop for position in positions
                          collect (nth position (factor-dimensions basis)))
                    number split))

(defun %root-two-weight-at (rows weights)
  "A function of the places of a and b, the entries for both values of the added factor. It returns
the numbers A and B with A + B r the entry on the diagonal of the operator that has the matrix
WEIGHTS on the vectors V v = a + b w for the vector ROWS, times a positive number that is the same
for all places."
  (if (= 1 (length rows))
      (let ((re (row-real-parts (svref rows 0)))
            (im (row-imaginary-parts (svref rows 0))))
        ;; |a + b w|^2 = |a|^2 + |b|^2 + 2 Re(w b a*)
        (lambda (a b)
          (let ((x (aref re a)) (y (aref im a))
                (u (aref re b)) (v (aref im b)))
            (values (+ (* x x) (* y y) (* u u) (* v v))
                    (+ (* u (+ x y)) (* v (- y x)))))))
      (let ((p (%rational-part weights))
            (q (%root-part weights)))
        (lambda (a b)
          (let ((plain 0)
                (root 0))
            (dotimes (i (length rows) (values (realpart plain) (realpart root)))
              (let ((x (%row-entry (svref rows i) a))
                    (y (%row-entry (svref rows i) b)))
                (dotimes (j (length rows))
                  (let* ((u (conjugate (%row-entry (svref rows j) a)))
                         (v (conjugate (%row-entry (svref rows j) b)))
                         ;; (x + y w) (u + v w*) = s + e r
                         (s (+ (* x u) (* y v)))
                         (e (+ (* #C(1/2 1/2) y u) (* #C(1/2 -1/2) x v))))
                    (incf plain (* (aref p i j) s))
                    (incf root (* (aref p i j) e))
                    (when q
                      (incf plain (* 2 (aref q i j) e))
                      (incf root (* (aref q i j) s))))))))))))

(defmethod %draw-root-two-values ((basis flat-basis) weights positions number split)
  "The same for both places of the added factor together."
  (let* ((dimensions (factor-dimensions basis))
         (both (append positions (list (1- (length dimensions)))))
         (distances (%distances dimensions both))
         (size (floor (length distances) 2))
         (weight (%root-two-weight-at (coerce (flat-basis-rows basis) 'simple-vector) weights))
         (plain (make-array size :initial-element 0))
         (root (make-array size :initial-element 0)))
    (%for-each-start (lambda (start count step)
                       (loop repeat count
                             for place from start by step
                             do (dotimes (k size)
                                  (multiple-value-bind (a b)
                                      (funcall weight
                                               (+ place (svref distances (* 2 k)))
                                               (+ place (svref distances (1+ (* 2 k)))))
                                    (incf (svref plain k) a)
                                    (incf (svref root k) b)))))
                     (%start-groups dimensions both))
    (%draw-from-table (map 'simple-vector #'make-root-two-number plain root)
                      (loop for position in positions collect (nth position dimensions))
                      number split)))

(defmethod %traced-out ((basis flat-basis) weights positions)
  "When fewer values stay than go, the matrix on those that stay is one of inner products."
  (let* ((dimensions (factor-dimensions basis))
         (others (loop for position below (length dimensions)
                       unless (member position positions) collect position))
         (stay (%distances dimensions positions))
         (go (%distances dimensions others))
         (size (length stay)))
    (if (> (* size (basis-size basis)) (length go))
        (call-next-method)
        (flet ((gathered (row distance)
                 "The entries of ROW for one list of values that stays."
                 (let ((new (%new-row (length go) (row-bound row) (row-scale row))))
                   (dotimes (k (length go) new)
                     (let ((place (+ distance (svref go k))))
                       (setf (aref (row-real-parts new) k) (aref (row-real-parts row) place)
                             (aref (row-imaginary-parts new) k)
                             (aref (row-imaginary-parts row) place)))))))
          (let* ((parts (%flat (loop for position in others collect (nth position dimensions))
                               (loop for row in (flat-basis-rows basis)
                                     append (loop for distance across stay
                                                  collect (gathered row distance)))))
                 (products (inner-products parts parts))
                 (kept (loop for position in positions collect (nth position dimensions))))
            (values (encode-basis 'flat-basis kept
                                  (loop for k below size
                                        collect (loop for j below size collect (if (= j k) 1 0))))
                    (%matrix size size
                             (lambda (a b)
                               (let ((sum 0))
                                 (dotimes (i (array-dimension weights 0) sum)
                                   (dotimes (j (array-dimension weights 1))
                                     (incf sum (* (aref weights i j)
                                                  (aref products (+ b (* j size)) (+ a (* i size))))))))))))))))

;;; A stream of octets

(defparameter *flat-basis-format* 1
  "The number of the stream format of flat bases, sent first.")

(defmethod write-basis ((basis flat-basis) sink)
  "Send the format, the factors, the number of vectors, and for each vector the number that
multiplies it and its integers."
  (check-type sink function)
  (%write-natural *flat-basis-format* sink)
  (%write-natural (length (factor-dimensions basis)) sink)
  (dolist (n (append (factor-dimensions basis) (list (basis-size basis))))
    (%write-natural n sink))
  (dolist (row (flat-basis-rows basis) basis)
    (%write-rational (row-scale row) sink)
    (dotimes (place (%row-length row))
      (%write-integer (aref (row-real-parts row) place) sink)
      (%write-integer (aref (row-imaginary-parts row) place) sink))))

(defmethod read-basis ((encoding (eql 'flat-basis)) source)
  "Read what WRITE-BASIS sent."
  (check-type source function)
  (let ((format (%read-natural source)))
    (unless (= format *flat-basis-format*)
      (hl-error "~D is no known format of a flat basis." format)))
  (let* ((count (%read-natural source))
         (factors (loop repeat count collect (%read-natural source)))
         (size (%read-natural source)))
    (when (or (zerop count) (some #'zerop factors))
      (hl-error "The stream of a flat basis has no factor, or one of dimension 0."))
    (let ((dimension (%checked-dimension factors)))
      (%flat factors
             (loop repeat size
                   collect (let ((scale (%read-rational source)))
                             (%encoded-row
                              (loop repeat dimension
                                    collect (let ((real (%read-integer source)))
                                              (* scale (complex real (%read-integer source))))))))))))
