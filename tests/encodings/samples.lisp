;;;; tests/encodings/samples.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/encodings-test)

;;; Samples. A sample is a list of a name, a structure as the library makes it, and
;;; the same on tables.

(defun sample (name make elements join meet &key (leq (order-of-meet meet)) keys)
  "The structure that MAKE gives for ELEMENTS, the arguments in KEYS and the
operations JOIN and MEET, which give lists, with its copy on tables."
  (let ((structure (apply make elements join meet :test 'equal keys)))
    (list name structure (on-tables structure leq join meet))))

(defun order-of-meet (meet)
  "The relation x <= y when x is in x meet y."
  (lambda (x y) (and (member x (funcall meet x y) :test #'equal) t)))

(defun only (operation)
  "The only member of what OPERATION gives."
  (lambda (x y) (first (funcall operation x y))))

(defun lattice-maker (elements join meet &rest keys)
  "MAKE-LATTICE on operations that give lists."
  (apply #'make-lattice elements (only join) (only meet) keys))

(defun hyperlattice-maker (elements join meet &rest keys)
  "MAKE-HYPERLATTICE on operations that give lists."
  (apply #'make-hyperlattice elements join (only meet) keys))

(defun then (sample name function &rest arguments)
  "The sample NAME of what FUNCTION gives for each structure of SAMPLE and
ARGUMENTS."
  (list name
        (apply function (second sample) arguments)
        (apply function (third sample) arguments)))

;;; Lattices, as closure systems of sets in bits, and what can be made from them

(defun closure-operations (family)
  "The join and the meet of the lattice of the sets in FAMILY, which is closed
under intersection, as functions that give lists."
  (values (lambda (x y)
            (list (reduce #'logand (remove-if-not (lambda (m) (zerop (logandc2 (logior x y) m)))
                                                  family))))
          (lambda (x y) (list (logand x y)))))

(defun hyperjoins-by-definition (elements join meet)
  "The upset and the superposition join on the lattice with the operations JOIN
and MEET, as functions that give lists."
  (flet ((below (x y) (equal (list x) (funcall meet x y))))
    (values (lambda (x y)
              (let ((j (first (funcall join x y))))
                (remove-if-not (lambda (z) (below j z)) elements)))
            (lambda (x y)
              (let ((j (funcall join x y)))
                (remove-if-not (lambda (z) (and (equal j (funcall join x z))
                                                (equal j (funcall join y z))))
                               elements))))))

(defun lattice-samples (elements join meet)
  "Samples on the lattice with the operations JOIN and MEET on ELEMENTS."
  (let ((leq (order-of-meet meet))
        (lattice (sample "a lattice" #'lattice-maker elements join meet)))
    (multiple-value-bind (upset superposition) (hyperjoins-by-definition elements join meet)
      (append
       (list lattice
             (let ((s (lattice-from-order elements leq)))
               (list "a lattice from its order" s (on-tables s leq join meet)))
             (sample "a lattice as a superlattice" #'make-superlattice elements join meet)
             (sample "a generalized lattice" #'make-generalized-lattice elements upset meet)
             (sample "a superlattice, upset join" #'make-superlattice elements upset meet)
             (sample "a superlattice with no order asked" #'make-superlattice elements upset meet
                     :keys '(:ordered nil))
             (sample "a hyperlattice given as sets" #'hyperlattice-maker elements upset meet)
             (sample "a hyperlattice that need not be strong" #'hyperlattice-maker
                     elements upset meet :keys '(:strong nil))
             (let ((s (upset-hyperlattice (second lattice))))
               (list "the upset hyperlattice" s (on-tables s leq upset meet)))
             (then lattice "the upset hyperlattice, from tables" #'upset-hyperlattice))
       (when (modular-p (third lattice))
         (append
          (list (let ((s (superposition-hyperlattice (second lattice))))
                  (list "the superposition hyperlattice" s
                        (on-tables s leq superposition meet)))
                (then lattice "the superposition hyperlattice, from tables"
                      #'superposition-hyperlattice))
          (when (rest elements)
            (let ((p (height-probability (third lattice))))
              (flet ((p (x) (probability p x)))
                (list (then lattice "a probabilistic lattice" #'make-probabilistic-lattice #'p)
                      (let ((s (make-probabilistic-hyperlattice
                                (upset-hyperlattice (second lattice)) #'p)))
                        (list "a probabilistic hyperlattice" s
                              (on-tables s leq upset meet)))))))))))))

;;; Orders

(defun order-samples (elements leq)
  "Samples on the relation LEQ on ELEMENTS, which may be no order."
  (labels ((below (x y) (funcall leq x y))
           (above (x y) (funcall leq y x))
           (bounds (beyond x y)
             (remove-if-not (lambda (z) (and (funcall beyond x z) (funcall beyond y z)))
                            elements))
           (least (beyond)
             (lambda (x y)
               (let ((bounds (bounds beyond x y)))
                 (remove-if-not (lambda (z) (every (lambda (w) (funcall beyond z w)) bounds))
                                bounds))))
           (nearest (beyond)
             (lambda (x y)
               (let ((bounds (bounds beyond x y)))
                 ;; Z is the only bound at Z or before it.
                 (remove-if-not (lambda (z)
                                  (equal (list z)
                                         (remove-if-not (lambda (w) (funcall beyond w z))
                                                        bounds)))
                                bounds))))
           (made (name make &rest operations)
             (let ((s (funcall make elements leq :check nil)))
               (list name s (apply #'on-tables s leq operations)))))
    (list (made "a preordered set" #'make-preordered-set)
          (made "a poset" #'make-poset)
          (made "an m-hyperlattice" #'make-m-hyperlattice (least #'below) (least #'above))
          (made "a multilattice" #'make-multilattice (nearest #'below) (nearest #'above)))))

;;; Orthocomplemented lattices, with states

(defun projector (x y)
  "The projector on the line of the vector (X Y)."
  (let ((norm (+ (* x (conjugate x)) (* y (conjugate y)))))
    (make-array '(2 2) :initial-contents
                (list (list (/ (* x (conjugate x)) norm) (/ (* x (conjugate y)) norm))
                      (list (/ (* y (conjugate x)) norm) (/ (* y (conjugate y)) norm))))))

(defparameter *axes*
  (list (cons 1 (projector 1 0)) (cons -1 (projector 0 1))
        (cons 2 (projector 1 1)) (cons -2 (projector 1 -1))
        (cons 3 (projector 1 #C(0 1))) (cons -3 (projector 1 #C(0 -1))))
  "Projectors for the atoms of three pairs of orthogonal lines in two dimensions.")

(defparameter *density*
  #2A((2/3 #C(1/5 1/7)) (#C(1/5 -1/7) 1/3))
  "A density matrix of rank 2.")

(defun horizontal-operations (pairs)
  "The elements, the join and the meet of the lattice of 0, 1 and PAIRS pairs of
atoms K and -K, as values."
  (let ((elements (append '(:zero) (loop for k from 1 to pairs collect k collect (- k)) '(:one))))
    (flet ((bound (near far)
             (lambda (x y)
               (list (cond ((eql x y) x) ((eql x near) y) ((eql y near) x) (t far))))))
      (values elements (bound :zero :one) (bound :one :zero)))))

(defun opposite (x)
  "The orthocomplement in HORIZONTAL-OPERATIONS."
  (case x (:zero :one) (:one :zero) (t (- x))))

(defun hexagon-operations ()
  "The elements, the join and the meet of the ortholattice 0 < a < b < 1,
0 < b' < a' < 1, which is not orthomodular. Primed elements are negative."
  (flet ((bound (above)
           (lambda (x y)
             (let ((common (intersection (rest (assoc x above)) (rest (assoc y above)))))
               (list (find-if (lambda (z) (subsetp common (rest (assoc z above)))) common))))))
    (values '(:zero 1 2 -2 -1 :one)
            (bound '((:zero :zero 1 2 -2 -1 :one) (1 1 2 :one) (2 2 :one)
                     (-2 -2 -1 :one) (-1 -1 :one) (:one :one)))
            (bound '((:one :zero 1 2 -2 -1 :one) (1 1 :zero) (2 2 1 :zero)
                     (-2 -2 :zero) (-1 -1 -2 :zero) (:zero :zero))))))

(defun ortho-samples ()
  "Samples with an orthocomplement, and those with a state on them."
  (let ((samples '()))
    (flet ((keep (sample) (push sample samples) sample))
      (multiple-value-bind (elements join meet) (hexagon-operations)
        (keep (then (sample "a hexagon" #'lattice-maker elements join meet)
                    "an ortholattice" #'make-ortholattice #'opposite)))
      (multiple-value-bind (elements join meet) (horizontal-operations 3)
        (let* ((leq (order-of-meet meet))
               (mo3 (then (sample "MO3" #'lattice-maker elements join meet)
                          "an orthomodular lattice" #'make-orthomodular-lattice #'opposite))
               (density (then mo3 "a decoherence quantum lattice" #'born-lattice *axes* *density*))
               (state (lambda (x) (probability (third density) x))))
          (multiple-value-bind (upset superposition) (hyperjoins-by-definition elements join meet)
            (dolist (l (list mo3 density
                             (then mo3 "a quantum lattice" #'make-quantum-lattice state)))
              (keep l)
              (loop for (function rule) in (list (list #'upset-hyperlattice upset)
                                                 (list #'superposition-hyperlattice superposition))
                    for h = (funcall function (second l))
                    do (keep (list (format nil "a hyperlattice of ~a" (first l)) h
                                   (on-tables h leq rule meet)))))
            (keep (then (sample "sets" #'hyperlattice-maker elements superposition meet)
                        "an orthomodular hyperlattice" #'make-orthomodular-hyperlattice
                        #'opposite))))))
    (nreverse samples)))

;;; Quantum measures and decoherence functionals on Boolean lattices

(defun measure-samples ()
  "Samples with the measure of two histories that interfere, and with its
decoherence functional."
  (let* ((elements '(0 1 2 3 4 5 6 7))
         (join (lambda (x y) (list (logior x y))))
         (meet (lambda (x y) (list (logand x y))))
         (upset (lambda (x y) (remove-if (lambda (z) (plusp (logandc2 (logior x y) z))) elements)))
         (loose (lambda (x y) (remove-duplicates (list (logior x y) (max x y)))))
         (amplitudes (vector 1 #C(0 1) #C(0 -1))))
    (labels ((amplitude (x) (loop for k below 3 when (logbitp k x) sum (svref amplitudes k)))
             (d (x y) (* (conjugate (amplitude x)) (amplitude y)))
             (mu (x) (realpart (d x x))))
      (let ((lattice (sample "2^3" #'lattice-maker elements join meet))
            (strong (sample "strong" #'hyperlattice-maker elements upset meet))
            (weak (sample "not strong" #'hyperlattice-maker elements loose meet
                          :keys '(:strong nil :check nil))))
        (loop for (base name) in (list (list lattice "a lattice") (list strong "a strong hyperlattice")
                                       (list weak "a hyperlattice"))
              collect (then base (format nil "a quantum measure on ~a" name)
                            #'make-quantum-measure-hyperlattice #'mu :check nil)
              collect (then base (format nil "a decoherence functional on ~a" name)
                            #'make-decoherence-hyperlattice #'d :check nil))))))

;;; Generators

(defun families ()
  "Families of subsets of 1 to 4 points that are closed under intersection."
  (make-generator (lambda (prng)
                    (hyperlattices-test::random-closure-family prng (1+ (prng-below prng 4))))
                  "closure systems on 1 to 4 points"))

(defun relations ()
  "Partial orders, preorders and other relations, as the elements and the pairs."
  (make-generator
   (lambda (prng)
     (ecase (prng-below prng 3)
       (0 (draw (hyperlattices/poset-test::partial-orders) prng))
       (1 (draw (hyperlattices-test::preorders) prng))
       (2 (let ((n (1+ (prng-below prng 4))))
            (list (loop for i below n collect i)
                  (loop for i below n
                        nconc (loop for j below n
                                    when (zerop (prng-below prng 2)) collect (cons i j))))))))
   "relations on 1 to 7 points"))
