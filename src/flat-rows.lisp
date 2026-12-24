;;;; flat-rows.lisp -- vectors of Gaussian integers in machine words

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; A row is one vector of complex rationals, with every entry: Gaussian integers, in one array
;;;; for the real parts and one for the imaginary parts, and one positive rational that
;;;; multiplies all of them. The integers of most states are small. So a row keeps a bound on their
;;;; absolute values, and while it is not above +LARGEST-WORD+ the arrays hold machine words, and
;;;; the bound shows before each operation that nothing overflows. Above it the arrays hold
;;;; integers of any size. Every result is exact either way.

(in-package #:hyperlattices/flat-basis)

(defconstant +largest-word+ (expt 2 44)
  "The largest absolute value of an entry in a machine word.")

(defconstant +largest-weight+ (expt 2 14)
  "The largest absolute value of a number that words are multiplied by.")

(deftype word ()
  "An entry that fits the arrays of machine words. Its product with a WEIGHT is not above 2^60, so
the sum of a WORD-SUM and a product fits in 64 bits."
  '(signed-byte 46))

(deftype weight ()
  "A whole number that words are multiplied by."
  '(signed-byte 16))

(deftype half-word ()
  "An entry whose product with another of its kind is not above 2^60."
  '(signed-byte 31))

(deftype word-sum ()
  "A sum of products of words."
  '(signed-byte 62))

(deftype words ()
  "An array of machine words."
  '(simple-array (signed-byte 64) (*)))

(deftype row-size ()
  "A number of entries, or a place in a row."
  '(unsigned-byte 32))

(defclass flat-row ()
  ((real-parts :initarg :real-parts :reader row-real-parts
               :documentation "The vector of the real parts: WORDS, or integers of any size.")
   (imaginary-parts :initarg :imaginary-parts :reader row-imaginary-parts
                    :documentation "The vector of the imaginary parts, of the same type.")
   (bound :initarg :bound :accessor row-bound
          :documentation "An integer that no part of an entry exceeds in absolute value.")
   (scale :initarg :scale :accessor row-scale
          :documentation "The positive rational that multiplies every entry."))
  (:documentation "One vector with all its entries."))

(defun %row-length (row)
  "The number of entries of ROW."
  (length (row-real-parts row)))

(defun %in-words-p (bound)
  "True when entries up to BOUND are kept in machine words."
  (<= bound +largest-word+))

(defun %parts (size bound)
  "A new array for SIZE parts of entries up to BOUND, all 0."
  (if (%in-words-p bound)
      (make-array size :element-type '(signed-byte 64) :initial-element 0)
      (make-array size :initial-element 0)))

(defun %new-row (size bound &optional (scale 1))
  "A row of SIZE entries, all 0, with room for entries up to BOUND."
  (make-instance 'flat-row :real-parts (%parts size bound) :imaginary-parts (%parts size bound)
                           :bound bound :scale scale))

(defun %copied-row (row &optional (bound (row-bound row)))
  "A row like ROW, with room for entries up to BOUND."
  (let ((new (%new-row (%row-length row) bound (row-scale row))))
    (replace (row-real-parts new) (row-real-parts row))
    (replace (row-imaginary-parts new) (row-imaginary-parts row))
    new))

(defmacro %with-typed-parts ((&rest arrays) bound &body body)
  "BODY, compiled once for ARRAYS, variables, that hold machine words, as they do when BOUND says
so, and once for integers of any size. In BODY (PART ARRAY PLACE) is an entry of one, (PRODUCT
WEIGHT PART) a product, (SUM X Y ...) a sum of these, and (TOTAL X Y) one that goes on."
  `(if (%in-words-p ,bound)
       (macrolet ((part (array place) `(the word (aref ,array ,place)))
                  (product (weight part) `(* (the weight ,weight) ,part))
                  (sum (x y &rest more)
                    (reduce (lambda (x y) `(+ (the word-sum ,x) ,y)) more :initial-value `(+ ,x ,y)))
                  (total (x y) `(the word-sum (+ ,x ,y))))
         (locally (declare (type words ,@arrays))
           ,@body))
       (macrolet ((part (array place) `(aref ,array ,place))
                  (product (weight part) `(* ,weight ,part))
                  (sum (&rest numbers) `(+ ,@numbers))
                  (total (x y) `(+ ,x ,y)))
         (locally (declare (type simple-vector ,@arrays))
           ,@body))))

;;; The size of the entries

(defun %largest-part (row)
  "The largest absolute value of a part of an entry of ROW."
  (let ((largest 0))
    (dolist (parts (list (row-real-parts row) (row-imaginary-parts row)) largest)
      (setf largest
            (max largest
                 (%with-typed-parts (parts) (row-bound row)
                   (let ((low 0) (high 0))
                     (dotimes (place (length parts))
                       (let ((x (part parts place)))
                         (when (< x low) (setf low x))
                         (when (> x high) (setf high x))))
                     (max high (- low)))))))))

(defun %row-content (row)
  "The greatest integer that divides every part of every entry of ROW, or 0 when all are 0."
  (let ((content 0))
    (dolist (parts (list (row-real-parts row) (row-imaginary-parts row)) content)
      (%with-typed-parts (parts) (row-bound row)
        (dotimes (place (length parts))
          (let ((x (part parts place)))
            (unless (eql x 0)
              (setf content (gcd content x))
              (when (eql content 1)
                (return-from %row-content 1)))))))))

(defun %settled (row)
  "ROW with its entries divided by their content, in machine words if they fit, and with the least
bound. ROW may be changed, and must not be used again."
  (let ((largest (%largest-part row))
        (content (%row-content row)))
    (unless (<= content 1)
      (let ((largest (floor largest content)))
        (dolist (parts (list (row-real-parts row) (row-imaginary-parts row)))
          (%with-typed-parts (parts) (row-bound row)
            (dotimes (place (length parts))
              (let ((x (part parts place)))
                (unless (eql x 0)
                  (setf (aref parts place) (values (truncate x content))))))))
        (setf (row-scale row) (* content (row-scale row)))
        (return-from %settled (%with-least-bound row largest))))
    (%with-least-bound row largest)))

(defun %with-least-bound (row largest)
  "ROW, whose LARGEST part is known, in the arrays that are right for that."
  (cond ((eq (%in-words-p largest) (%in-words-p (row-bound row)))
         (setf (row-bound row) largest)
         row)
        (t (%copied-row row largest))))

(defun %with-room (row growth)
  "ROW, ready for an operation that makes its entries at most GROWTH times larger, and the bound
after it. The row may have other entries with another scale, and must be taken in place of ROW."
  (flet ((next (row) (* growth (row-bound row))))
    (cond ((not (%in-words-p (row-bound row))) (values row (max (row-bound row) (next row))))
          ((%in-words-p (next row)) (values row (next row)))
          (t (let ((row (%settled row)))
               (if (%in-words-p (next row))
                   (values row (next row))
                   (values (%widened row) (next row))))))))

(defun %widened (row)
  "A row like ROW with integers of any size."
  (%copied-row row (max (row-bound row) (1+ +largest-word+))))

;;; Sums of rows

(defun %whole-weights (weights)
  "The list WEIGHTS of complex rationals as Gaussian integers without a common divisor, and the
positive rational that gives WEIGHTS back."
  (let* ((common (reduce #'lcm weights :key #'%common-denominator :initial-value 1))
         (whole (loop for weight in weights collect (* common weight)))
         (content (reduce (lambda (content x) (gcd content (realpart x) (imagpart x)))
                          whole :initial-value 0)))
    (if (zerop content)
        (values whole 1)
        (values (loop for x in whole collect (/ x content)) (/ content common)))))

(defun %size-of (number)
  "The sum of the absolute values of the parts of NUMBER. A part of NUMBER X is at most that many
times the largest part of X."
  (+ (abs (realpart number)) (abs (imagpart number))))

(defun %nadd-multiple (sum weight row)
  "Add the Gaussian integer WEIGHT times the entries of ROW to those of the row SUM, which has the
room. Return SUM."
  (let ((bound (max (row-bound sum) (row-bound row)))
        (p (realpart weight))
        (q (imagpart weight))
        (re (row-real-parts row))
        (im (row-imaginary-parts row))
        (sum-re (row-real-parts sum))
        (sum-im (row-imaginary-parts sum)))
    (%with-typed-parts (re im sum-re sum-im) bound
      (dotimes (place (length sum-re) sum)
        (let ((x (part re place))
              (y (part im place)))
          (setf (aref sum-re place)
                (sum (part sum-re place) (product p x) (product (- q) y))
                (aref sum-im place)
                (sum (part sum-im place) (product p y) (product q x))))))))

(defun %sum-of-rows (weights rows size)
  "The sum of the list ROWS, of SIZE entries each, with the list WEIGHTS of complex rationals."
  (let ((parts (loop for weight in weights
                     for row in rows
                     unless (zerop weight) collect (cons weight row))))
    (if (and parts (null (rest parts)) (eql 1 (car (first parts))))
        (cdr (first parts))
        (multiple-value-bind (weights scale)
            (%whole-weights (loop for (weight . row) in parts
                                  collect (* weight (row-scale row))))
          (let* ((bound (loop for weight in weights
                              for (nil . row) in parts
                              sum (* (%size-of weight) (row-bound row))))
                 (words-p (and (%in-words-p bound)
                               (loop for weight in weights
                                     always (<= (%size-of weight) +largest-weight+))))
                 (bound (if words-p bound (max bound (1+ +largest-word+))))
                 (sum (%new-row size bound scale)))
            (loop for weight in weights
                  for (nil . row) in parts
                  do (%nadd-multiple sum weight
                                     (if (or words-p (not (%in-words-p (row-bound row))))
                                         row
                                         (%widened row))))
            (%settled sum))))))

(defun %inner-product (first second)
  "The inner product of two rows, conjugate linear in FIRST."
  (let ((a (row-real-parts first))
        (b (row-imaginary-parts first))
        (c (row-real-parts second))
        (d (row-imaginary-parts second))
        (size (%row-length first))
        (real 0)
        (imaginary 0))
    (if (<= (max (row-bound first) (row-bound second)) (expt 2 29))
        ;; So many entries at a time that their sum is a WORD-SUM.
        (let ((chunk (floor (expt 2 60) (* 2 (max 1 (row-bound first)) (max 1 (row-bound second))))))
          (declare (type words a b c d) (type row-size size))
          (loop for start of-type row-size from 0 below size by (min chunk size)
                do (let ((x 0) (y 0))
                     (declare (type word-sum x y))
                     (loop for place of-type row-size from start below (min size (+ start chunk))
                           for p of-type half-word = (aref a place)
                           for q of-type half-word = (aref b place)
                           for r of-type half-word = (aref c place)
                           for s of-type half-word = (aref d place)
                           do (setf x (+ x (the word-sum (+ (* p r) (* q s))))
                                    y (+ y (the word-sum (- (* p s) (* q r))))))
                     (incf real x)
                     (incf imaginary y))))
        (dotimes (place size)
          (let ((p (aref a place)) (q (aref b place)) (r (aref c place)) (s (aref d place)))
            (incf real (+ (* p r) (* q s)))
            (incf imaginary (- (* p s) (* q r))))))
    (* (complex real imaginary) (row-scale first) (row-scale second))))

;;; A matrix on some of the factors
;;;
;;; The entries that differ only in the values of these factors belong together. They stand at
;;; fixed distances from the first of them, in an order that depends on the matrix alone. A
;;; matrix that keeps some values apart from the others is done part by part, and a part that
;;; changes nothing is not done at all, such as half of a controlled gate.

(defclass matrix-part ()
  ((distances :initarg :distances :reader part-distances
              :documentation "The vector of the distances of the entries that belong together.")
   (real-weights :initarg :real-weights :reader part-real-weights
                 :documentation "The matrix of the real parts of the integers on them.")
   (imaginary-weights :initarg :imaginary-weights :reader part-imaginary-weights
                      :documentation "The matrix of the imaginary parts."))
  (:documentation "A square matrix of Gaussian integers on entries of a row that belong together."))

(defun %linked-indices (matrix)
  "The indices of the square MATRIX as lists, such that no entry that is not 0 is outside of the
squares of these lists."
  (let ((left (loop for i below (array-dimension matrix 0) collect i))
        (lists '()))
    (loop while left
          do (let ((found '())
                   (waiting (list (pop left))))
               (loop while waiting
                     do (let ((i (pop waiting)))
                          (push i found)
                          (dolist (j (copy-list left))
                            (unless (and (eql 0 (aref matrix i j)) (eql 0 (aref matrix j i)))
                              (setf left (remove j left))
                              (push j waiting)))))
               (push (sort found #'<) lists)))
    lists))

(defun %matrix-parts (matrix distances)
  "The MATRIX-PARTs of MATRIX, of Gaussian integers, whose indices are for the entries at the vector
DISTANCES, without those that change nothing."
  (loop for indices in (%linked-indices matrix)
        for size = (length indices)
        for i = (first indices)
        unless (and (= 1 size) (eql 1 (aref matrix i i)))
          collect (flet ((parts (function)
                           (%matrix size size
                                    (lambda (row column)
                                      (funcall function
                                               (aref matrix (nth row indices) (nth column indices)))))))
                    (make-instance 'matrix-part
                                   :distances (coerce (loop for i in indices
                                                            collect (svref distances i))
                                                      'simple-vector)
                                   :real-weights (parts #'realpart)
                                   :imaginary-weights (parts #'imagpart)))))

(defun %one-by-one (row part)
  "A function of a place, a count and a step that multiplies so many entries of ROW, from the
place on, by the one number of PART."
  (let ((re (row-real-parts row))
        (im (row-imaginary-parts row))
        (distance (svref (part-distances part) 0))
        (p (aref (part-real-weights part) 0 0))
        (q (aref (part-imaginary-weights part) 0 0)))
    (declare (type row-size distance))
    (%with-typed-parts (re im) (row-bound row)
      (lambda (start count step)
        (declare (type row-size start count step))
        (loop repeat count
              for place of-type row-size from (+ start distance) by step
              do (let ((x (part re place))
                       (y (part im place)))
                   (setf (aref re place) (sum (product p x) (product (- q) y))
                         (aref im place) (sum (product p y) (product q x)))))))))

(defun %two-by-two (row part)
  "Like %ONE-BY-ONE, for a PART on two entries that belong together."
  (let* ((re (row-real-parts row))
         (im (row-imaginary-parts row))
         (distance (svref (part-distances part) 0))
         (other (svref (part-distances part) 1))
         (real (part-real-weights part))
         (imaginary (part-imaginary-weights part))
         (p00 (aref real 0 0)) (p01 (aref real 0 1)) (p10 (aref real 1 0)) (p11 (aref real 1 1))
         (q00 (aref imaginary 0 0)) (q01 (aref imaginary 0 1))
         (q10 (aref imaginary 1 0)) (q11 (aref imaginary 1 1)))
    (declare (type row-size distance other))
    (if (%zero-matrix-p imaginary)
        (%with-typed-parts (re im) (row-bound row)
          (lambda (start count step)
            (declare (type row-size start count step))
            (loop repeat count
                  for first of-type row-size from (+ start distance) by step
                  for second of-type row-size from (+ start other) by step
                  do (let ((x (part re first)) (y (part im first))
                           (z (part re second)) (w (part im second)))
                       (setf (aref re first) (sum (product p00 x) (product p01 z))
                             (aref im first) (sum (product p00 y) (product p01 w))
                             (aref re second) (sum (product p10 x) (product p11 z))
                             (aref im second) (sum (product p10 y) (product p11 w)))))))
        (%with-typed-parts (re im) (row-bound row)
          (lambda (start count step)
            (declare (type row-size start count step))
            (loop repeat count
                  for first of-type row-size from (+ start distance) by step
                  for second of-type row-size from (+ start other) by step
                  do (let ((x (part re first)) (y (part im first))
                           (z (part re second)) (w (part im second)))
                       (setf (aref re first)
                             (sum (product p00 x) (product (- q00) y)
                                  (product p01 z) (product (- q01) w))
                             (aref im first)
                             (sum (product p00 y) (product q00 x)
                                  (product p01 w) (product q01 z))
                             (aref re second)
                             (sum (product p10 x) (product (- q10) y)
                                  (product p11 z) (product (- q11) w))
                             (aref im second)
                             (sum (product p10 y) (product q10 x)
                                  (product p11 w) (product q11 z))))))))))

(defun %many-by-many (row part)
  "Like %ONE-BY-ONE, for a PART on any number of entries that belong together."
  (let* ((re (row-real-parts row))
         (im (row-imaginary-parts row))
         (distances (part-distances part))
         (size (length distances))
         (real (part-real-weights part))
         (imaginary (part-imaginary-weights part))
         (old-re (%parts size (row-bound row)))
         (old-im (%parts size (row-bound row))))
    (declare (type simple-vector distances) (type (simple-array t (* *)) real imaginary)
             (type row-size size))
    (%with-typed-parts (re im old-re old-im) (row-bound row)
      (lambda (start count step)
        (declare (type row-size start count step))
        (loop repeat count
              for place of-type row-size from start by step
              do (dotimes (k size)
                   (let ((from (+ place (the row-size (svref distances k)))))
                     (setf (aref old-re k) (aref re from)
                           (aref old-im k) (aref im from))))
                 (dotimes (i size)
                   (let ((x 0)
                         (y 0))
                     (dotimes (k size)
                       (let ((p (aref real i k))
                             (q (aref imaginary i k)))
                         (unless (eql p 0)
                           (setf x (total x (product p (part old-re k)))
                                 y (total y (product p (part old-im k)))))
                         (unless (eql q 0)
                           (setf x (total x (product (- q) (part old-im k)))
                                 y (total y (product q (part old-re k)))))))
                     (let ((to (+ place (the row-size (svref distances i)))))
                       (setf (aref re to) x
                             (aref im to) y)))))))))

(defun %for-each-start (function groups)
  "Call FUNCTION with a place, a count and a step until each combination of the list GROUPS, conses
(COUNT . STEP), has been a place once. The first group is the one that FUNCTION goes through."
  (destructuring-bind ((count . step) . others) groups
    (labels ((walk (groups start)
               (if groups
                   (loop repeat (car (first groups))
                         for place from start by (cdr (first groups))
                         do (walk (rest groups) place))
                   (funcall function start count step))))
      (walk others 0))))

(defun %start-groups (dimensions positions)
  "The combinations of the values of all factors but those at POSITIONS, among DIMENSIONS, as conses
(COUNT . STEP). The first one is the best to go through without a stop."
  (let ((groups '())
        (step 1)
        (open nil))
    (loop for d in (reverse dimensions)
          for position downfrom (1- (length dimensions))
          do (cond ((member position positions) (setf open nil))
                   (open (setf (car (first groups)) (* d (car (first groups)))))
                   (t (push (cons d step) groups)
                      (setf open t)))
             (setf step (* d step)))
    (let* ((groups (or (reverse groups) (list (cons 1 1))))
           ;; Neighbours in memory first, unless they are few.
           (best (or (find 16 groups :key #'car :test #'<=)
                     (reduce (lambda (a b) (if (< (car a) (car b)) b a)) groups))))
      (cons best (reverse (remove best groups))))))

(defun %distances (dimensions positions)
  "The vector of the distances of the entries of a row that differ in the values of the factors at
the increasing list POSITIONS among DIMENSIONS, the last of them changing fastest."
  (let ((distances '(0)))
    (loop for (d . later) on dimensions
          for position from 0
          when (member position positions)
            do (let ((step (reduce #'* later)))
                 (setf distances (loop for distance in distances
                                       append (loop for value below d
                                                    collect (+ distance (* value step)))))))
    (coerce distances 'simple-vector)))

(defun %nact (row matrix positions dimensions)
  "ROW after MATRIX acted on the factors at the increasing list POSITIONS among DIMENSIONS. ROW may be
changed, and must not be used again."
  (multiple-value-bind (weights scale)
      (%whole-weights (loop for k below (array-total-size matrix)
                            collect (row-major-aref matrix k)))
    (let* ((side (array-dimension matrix 0))
           (weights (coerce weights 'simple-vector))
           (whole (%matrix side side (lambda (i j) (svref weights (+ (* i side) j)))))
           (growth (loop for i below side
                         maximize (loop for j below side sum (%size-of (aref whole i j)))))
           (row (if (or (<= growth +largest-weight+) (not (%in-words-p (row-bound row))))
                    row
                    (%widened row)))
           (groups (%start-groups dimensions positions)))
      (multiple-value-bind (row bound) (%with-room row growth)
        (dolist (part (%matrix-parts whole (%distances dimensions positions)))
          (%for-each-start (case (length (part-distances part))
                             (1 (%one-by-one row part))
                             (2 (%two-by-two row part))
                             (t (%many-by-many row part)))
                           groups))
        (setf (row-bound row) bound
              (row-scale row) (* scale (row-scale row)))
        row))))
