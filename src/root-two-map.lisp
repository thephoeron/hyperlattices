;;;; root-two-map.lisp -- linear maps with the root of 2

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; A map with the root r of 2 in its matrices takes vectors of complex rationals out of the
;;;; encodings. So such a map acts on vectors with one more factor of dimension 2, the last. A
;;;; vector v there stands for V v = a + b w, where a and b are its parts for the values 0 and 1
;;;; of that factor, and w = (1 + i) r / 2 is an eighth root of unity. Multiplication by w is
;;;; W = ((0 i) (1 0)) on the factor, so a matrix P + Q r = P + (1 - i) Q w unfolds into
;;;; P (x) 1 + (1 - i) Q (x) W, which has no root in it. Unfolding keeps sums, products and
;;;; adjoints. ROADMAP.md, milestone 2.4.0, has the proofs.

(in-package #:hyperlattices/linear-map)

(defclass root-two-map ()
  ((factors :initarg :factors :reader factor-dimensions
            :documentation "List of the dimensions of the factors, from left to right.")
   (terms :initarg :terms :reader %map-terms
          :documentation "List of terms, each a list of conses of a position and an exact matrix,
some of them a ROOT-TWO-MATRIX.")
   (unitary-factor :documentation "The value of UNITARY-FACTOR, once it was asked for.")
   (unfolded-maps :documentation "The value of %UNFOLDED-MAPS, once it was asked for."))
  (:documentation "A linear map of a tensor product of finite-dimensional complex spaces to
itself, with the root of 2 in some entry of its matrices. MAKE-LINEAR-MAP makes one when it is
given such an entry. It is no LINEAR-MAP, whose entries are rationals and complex rationals."))

(defmethod print-object ((map root-two-map) stream)
  "Print the factors and the number of terms."
  (print-unreadable-object (map stream :type t)
    (format stream "on ~A, ~D term~:P"
            (%factors-name (factor-dimensions map)) (length (%map-terms map)))))

(defmethod linear-map-terms ((map root-two-map))
  "Write the matrices as arrays of exact numbers."
  (loop for term in (%map-terms map)
        collect (loop for (position . matrix) in term
                      collect (cons position (%array-of-numbers matrix)))))

;;; Construction

(defun %root-two-terms-p (terms)
  "True when a matrix somewhere in the list TERMS has a ROOT-TWO-NUMBER in it. TERMS need not be
well-formed."
  (flet ((root-two-part-p (part)
           (and (consp part)
                (arrayp (cdr part))
                (let ((matrix (cdr part)))
                  (dotimes (k (array-total-size matrix) nil)
                    (when (typep (row-major-aref matrix k) 'root-two-number)
                      (return t)))))))
    (and (proper-list-p terms)
         (some (lambda (term) (and (proper-list-p term) (some #'root-two-part-p term))) terms))))

(defun %parts-of-terms (terms function)
  "TERMS with the value of FUNCTION on each ROOT-TWO-NUMBER, and on what else is in a matrix."
  (flet ((part-of (part)
           (if (and (consp part) (arrayp (cdr part)))
               (let ((copy (make-array (array-dimensions (cdr part)))))
                 (dotimes (k (array-total-size copy) (cons (car part) copy))
                   (setf (row-major-aref copy k)
                         (funcall function (row-major-aref (cdr part) k)))))
               part)))
    (loop for term in terms
          collect (if (proper-list-p term) (mapcar #'part-of term) term))))

(defmethod make-linear-map :around ((factors list) terms)
  "A ROOT-TWO-MAP when TERMS need one."
  (if (%root-two-terms-p terms)
      (flet ((copied (function)
               "The parts of the entries, which are checked as the entries of any map."
               (%check-factors factors)
               (mapcar (lambda (term) (%copied-term term factors))
                       (%parts-of-terms terms function))))
        (let ((rational-parts (copied (lambda (x)
                                        (if (typep x 'root-two-number) (exact-rational-part x) x))))
              (root-parts (copied (lambda (x)
                                    (if (typep x 'root-two-number) (exact-root-part x) 0)))))
          (make-instance 'root-two-map
                         :factors (copy-list factors)
                         :terms (loop for ps in rational-parts
                                      for qs in root-parts
                                      collect (loop for (position . p) in ps
                                                    for (nil . q) in qs
                                                    collect (cons position
                                                                  (%root-two-matrix p q)))))))
      (call-next-method)))

;;; The same map with no root in it, on one more factor

(defparameter *root-of-unity* (make-array '(2 2) :initial-contents '((0 #C(0 1)) (1 0)))
  "The matrix W of multiplication by the eighth root of unity w on the added factor.")

(defun %root-power (exponent)
  "The matrix W to the EXPONENT."
  (let ((power (%matrix 2 2 (lambda (i j) (if (= i j) 1 0)))))
    (loop repeat exponent do (setf power (%product power *root-of-unity*)))
    power))

(defun %part-in-powers (matrix)
  "The matrices X and Y with MATRIX = X + Y w."
  (let ((q (%root-part matrix)))
    (values (%rational-part matrix)
            (%matrix (%row-count matrix) (%column-count matrix)
                     (lambda (i j) (* #C(1 -1) (aref q i j)))))))

(defun %unfolded-part (position matrix last)
  "The terms of the ROOT-TWO-MATRIX MATRIX at POSITION, for the added factor at LAST. As
(1 - P) (x) 1 + P (x) B for an idempotent P, when it is one, they are 1 and P (x) (B - 1), which
%JOINED-MAPS joins with others."
  (multiple-value-bind (x y) (%part-in-powers matrix)
    (multiple-value-bind (c projection) (%idempotent-part y)
      (cond ((and c (equalp x (%unit-plus -1 projection)))
             (list '()
                   (list (cons position projection)
                         (cons last (%matrix 2 2 (lambda (i j)
                                                   (- (* c (aref *root-of-unity* i j))
                                                      (if (= i j) 1 0))))))))
            ((%zero-matrix-p x)
             (list (list (cons position y) (cons last *root-of-unity*))))
            (t (list (list (cons position x))
                     (list (cons position y) (cons last *root-of-unity*))))))))

(defun %unfolded-term (term last)
  "The terms of TERM, a tensor product, multiplied out by the powers of w. There are at most as
many as 2 to the number of its matrices with the root of 2."
  (let ((products (list (cons 0 (remove-if #'%root-part term :key #'cdr)))))
    (loop for (position . matrix) in (remove-if-not #'%root-part term :key #'cdr)
          do (multiple-value-bind (x y) (%part-in-powers matrix)
               (setf products
                     (loop for (exponent . parts) in products
                           unless (%zero-matrix-p x)
                             collect (cons exponent (acons position x parts))
                           collect (cons (1+ exponent) (acons position y parts))))))
    (loop for (exponent . parts) in products
          collect (if (zerop exponent)
                      parts
                      (acons last (%root-power exponent) parts)))))

(defun %one-matrix (terms factors)
  "The position and the matrix of the map with TERMS, when all of them have at most one matrix and
for the same one of FACTORS, or NIL."
  (let ((positions (remove-duplicates (loop for term in terms append (mapcar #'car term)))))
    (when (and (= 1 (length positions))
               (every (lambda (term) (null (rest term))) terms))
      (let* ((position (first positions))
             (d (nth position factors)))
        (values position
                (%matrix-of-numbers
                 d d
                 (lambda (i j)
                   (let ((sum 0))
                     (dolist (term terms sum)
                       (setf sum (exact-sum sum (cond (term (%entry (cdr (first term)) i j))
                                                      ((= i j) 1)
                                                      (t 0)))))))))))))

(defun %simple-terms (map)
  "The terms of the ROOT-TWO-MAP MAP, or one term for a map on one factor."
  (multiple-value-bind (position matrix) (%one-matrix (%map-terms map) (factor-dimensions map))
    (if position
        (list (list (cons position matrix)))
        (%map-terms map))))

(defun %unfolded-maps (map)
  "Linear maps on the factors of the ROOT-TWO-MAP MAP and the added one that do in turn what MAP
does. A tensor product becomes one map for its matrices without the root of 2 and one for each of
the others, since multiplying it out can give many terms."
  (if (slot-boundp map 'unfolded-maps)
      (slot-value map 'unfolded-maps)
      (setf (slot-value map 'unfolded-maps)
            (let* ((factors (append (factor-dimensions map) '(2)))
                   (last (1- (length factors)))
                   (terms (%simple-terms map)))
              (loop for terms in (if (rest terms)
                                     (list (loop for term in terms
                                                 append (%unfolded-term term last)))
                                     (let ((plain (remove-if #'%root-part (first terms)
                                                             :key #'cdr)))
                                       (append
                                        (when plain (list (list plain)))
                                        (loop for (position . matrix) in (first terms)
                                              when (%root-part matrix)
                                                collect (%unfolded-part position matrix last)))))
                    collect (make-instance 'linear-map :factors factors :terms terms))))))

(defun %added-factor (map)
  "The LINEAR-MAP MAP with 1 on one more factor."
  (let ((added (make-instance 'linear-map :factors (append (factor-dimensions map) '(2))
                                          :terms (linear-map-terms map))))
    (setf (slot-value added 'unitary-factor) (unitary-factor map))
    added))

(defun %unfolded-in-turn (maps count)
  "The list MAPS of maps in turn on COUNT factors, some of them ROOT-TWO-MAPs, as a list of linear
maps in turn on these factors and the added one."
  (loop for map in maps
        append (if (consp map)
                   (destructuring-bind (map . positions) map
                     (if (typep map 'root-two-map)
                         (loop with positions = (append positions (list count))
                               for unfolded in (%unfolded-maps map)
                               collect (cons unfolded positions))
                         (list (cons map positions))))
                   (if (typep map 'root-two-map)
                       (%unfolded-maps map)
                       (list (%added-factor map))))))

;;; Inner products

(defun %on-added-factor (matrix basis)
  "The image of BASIS under MATRIX on its last factor."
  (let ((factors (factor-dimensions basis)))
    (transform-basis (make-instance 'linear-map :factors factors
                                                :terms (list (list (cons (1- (length factors))
                                                                         matrix))))
                     basis)))

(defparameter *products-with-the-root*
  (make-array '(2 2) :initial-contents '((0 #C(1/2 1/2)) (#C(1/2 -1/2) 0)))
  "The matrix M with V* V = 1 + M r on the added factor, for the root r of 2.")

(defun %root-two-products (first second)
  "The matrix of the inner products <V a_i, V b_j> of the vectors a_i of FIRST and b_j of SECOND."
  (%root-two-matrix (inner-products first second)
                    (inner-products first (%on-added-factor *products-with-the-root* second))))

;;; Maps that are a multiple of a unitary map

(defun %matrix-factor (matrix)
  "The number c with U* U = c 1, for the square MATRIX U, or NIL."
  (let* ((square (%root-two-product (%root-two-adjoint matrix) matrix))
         (c (%real-number (%entry square 0 0))))
    (and (plusp (exact-sign c))
         (dotimes (i (%row-count square) c)
           (unless (loop for j below (%row-count square)
                         always (exact-equal-p (%entry square i j) (if (= i j) c 0)))
             (return nil))))))

(defun %root-two-factor (map)
  "The c > 0 with U* U = c 1, for the ROOT-TWO-MAP MAP U, or NIL. A tensor product has one when each
of its matrices does. Any other map is tested on the sum of all e_i (x) e_i, as a LINEAR-MAP is."
  (let ((terms (%simple-terms map)))
    (if (null (rest terms))
        (let ((factors (loop for (nil . matrix) in (first terms) collect (%matrix-factor matrix))))
          (and (notany #'null factors)
               (reduce #'exact-product factors)))
        (let* ((positions (sort (remove-duplicates
                                 (loop for term in terms append (mapcar #'car term)))
                                #'<))
               (dimensions (loop for position in positions
                                 collect (nth position (factor-dimensions map))))
               (last (* 2 (length positions)))
               (factors (append (loop for d in dimensions collect d collect d) '(2)))
               (doubled (%doubled-terms terms positions))
               (adjoint (loop for term in doubled
                              collect (loop for (position . matrix) in term
                                            collect (cons position (%root-two-adjoint matrix)))))
               (pairs (%paired-units dimensions)))
          (flet ((times (a b)
                   "The sum of all e_i (x) e_i times A + B w."
                   (tensor-basis pairs (encode-basis 'hyperlattices/tensor-train:tensor-train '(2)
                                                     (list (list a b)))))
                 (image (terms basis)
                   (transform-basis
                    (make-instance 'linear-map
                                   :factors factors
                                   :terms (loop for term in terms
                                                append (%unfolded-term term last)))
                    basis)))
            (let* ((units (times 1 0))
                   (image (image doubled units))
                   (c (exact-quotient (%real-number (%entry (%root-two-products image image) 0 0))
                                      (%norm units))))
              (when (plusp (exact-sign c))
                (let ((back (image adjoint (%with-small-cuts image)))
                      (expected (times (exact-rational-part c) (* #C(1 -1) (exact-root-part c)))))
                  (when (zerop (%norm (combine-basis (%matrix 1 2 (lambda (i j)
                                                                    (declare (ignore i))
                                                                    (if (zerop j) 1 -1)))
                                                     (append-bases back expected))))
                    c)))))))))

(defmethod unitary-factor ((map root-two-map))
  "Compute it at the first call, and keep it. It may have the root of 2 in it."
  (if (slot-boundp map 'unitary-factor)
      (slot-value map 'unitary-factor)
      (setf (slot-value map 'unitary-factor) (%root-two-factor map))))

(defmethod place-linear-map ((map root-two-map) positions factors)
  "The matrices are shared, and so is the UNITARY-FACTOR."
  (%check-factors factors)
  (%check-positions map positions (coerce factors 'simple-vector))
  (let ((placed (make-instance 'root-two-map
                               :factors (copy-list factors)
                               :terms (%placed-terms (%map-terms map) positions))))
    (setf (slot-value placed 'unitary-factor) (unitary-factor map))
    placed))
