;;;; finite-hyperstructure/axioms.lisp -- named axioms, checked exhaustively over the finite carrier

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; Sources for the axiom sets:
;;;;   Konstantinidou & Mittas, "An introduction to the theory of hyperlattices",
;;;;     Math. Balkanica 7 (1977) 187-193.
;;;;   Rasouli & Davvaz, "Lattices derived from hyperlattices",
;;;;     Comm. Algebra 38 (2010) 2720-2737 (strong hyperlattices).
;;;;   Soltani Lashkenari & Davvaz, An. St. Univ. Ovidius Constanta 25(2) (2017)
;;;;     (restatement of the four join-hyperlattice axioms used here).
;;;;   Mittas & Konstantinidou, "Sur une nouvelle generation de la notion de
;;;;     treillis. Les supertreillis et certaines de leurs proprietes
;;;;     generales", Ann. Sci. Univ. Clermont Math. 94, no. 25 (1989) 61-83.
;;;;   Kehayopulu, "Correction to the article 'An introduction to the theory
;;;;     of hyperlattices'", Eur. J. Pure Appl. Math. 12(2) (2019) 252-269:
;;;;     the fifth condition of Konstantinidou & Mittas is better treated as
;;;;     an additional property, which is how :KONSTANTINIDOU-MITTAS is offered.
;;;;   Morgado, Introducao a Teoria dos Reticulados (m-hyperlattices).
;;;;
;;;; :STRONG and :KONSTANTINIDOU-MITTAS are the same condition whenever join
;;;; and meet are commutative (rename x and y in one to get the other), so
;;;; on every valid structure they agree. Both names are kept because the
;;;; literature uses both.

(in-package #:hyperlattices/finite-hyperstructure)

(defvar *axioms* (make-hash-table :test 'eq)
  "Maps each axiom keyword to (DESCRIPTION . CHECKER). A checker takes a
structure and returns NIL, or a list of witness indices for which the axiom fails.")

(defun axiom-description (axiom)
  "A one-line description of the named AXIOM."
  (car (or (gethash axiom *axioms*)
           (hl-error "Unknown axiom ~S." axiom))))

(defun %every-pair-witness (structure table predicate)
  "The first pair (i j) of indices of STRUCTURE for which PREDICATE, called
with the entry of TABLE at i, j and with i and j, is false, or NIL."
  (let ((n (%cardinality structure)))
    (dotimes (i n nil)
      (dotimes (j n)
        (unless (funcall predicate (%ref table n i j) i j)
          (return-from %every-pair-witness (list i j)))))))

;;; Totality

(defun %join-nonempty-witness (s)
  "A pair whose join is empty, or NIL."
  (%every-pair-witness s (join-table s) (lambda (set i j) (declare (ignore i j)) (plusp set))))

(defun %meet-nonempty-witness (s)
  "A pair whose meet is empty, or NIL."
  (%every-pair-witness s (meet-table s) (lambda (set i j) (declare (ignore i j)) (plusp set))))

(defun %join-single-valued-witness (s)
  "A pair whose join is not a single element, or NIL."
  (%every-pair-witness s (join-table s)
                       (lambda (set i j) (declare (ignore i j)) (singleton-bitset-p set))))

(defun %meet-single-valued-witness (s)
  "A pair whose meet is not a single element, or NIL."
  (%every-pair-witness s (meet-table s)
                       (lambda (set i j) (declare (ignore i j)) (singleton-bitset-p set))))

(setf (gethash :join-nonempty *axioms*)
      (cons "every join is a non-empty set" #'%join-nonempty-witness)
      (gethash :meet-nonempty *axioms*)
      (cons "every meet is a non-empty set" #'%meet-nonempty-witness)
      (gethash :join-single-valued *axioms*)
      (cons "every join is a single element" #'%join-single-valued-witness)
      (gethash :meet-single-valued *axioms*)
      (cons "every meet is a single element" #'%meet-single-valued-witness))

;;; Idempotence, commutativity, associativity

(defun %idempotence-witness (structure table)
  "An index i not in i * i under TABLE, as a one-element list, or NIL."
  (let ((n (%cardinality structure)))
    (dotimes (i n nil)
      (unless (logbitp i (%ref table n i i))
        (return-from %idempotence-witness (list i))))))

(defun %commutativity-witness (structure table)
  "A pair (i j) with i * j /= j * i under TABLE, or NIL."
  (let ((n (%cardinality structure)))
    (dotimes (i n nil)
      (loop for j from (1+ i) below n
            unless (= (%ref table n i j) (%ref table n j i))
              do (return-from %commutativity-witness (list i j))))))

(defun %associativity-witness (table n)
  "A triple (i j k) with (i * j) * k /= i * (j * k) under TABLE, or NIL."
  (dotimes (i n nil)
    (let ((x (bit-singleton i)))
      (dotimes (j n)
        (let ((xy (%ref table n i j)))
          (dotimes (k n)
            (unless (= (%extend table n xy (bit-singleton k))
                       (%extend table n x (%ref table n j k)))
              (return-from %associativity-witness (list i j k)))))))))

(defun %join-idempotent-witness (s)
  "An element not in its own join, or NIL."
  (%idempotence-witness s (join-table s)))

(defun %meet-idempotent-witness (s)
  "An element not in its own meet, or NIL."
  (%idempotence-witness s (meet-table s)))

(defun %join-commutative-witness (s)
  "A pair whose join depends on the order, or NIL."
  (%commutativity-witness s (join-table s)))

(defun %meet-commutative-witness (s)
  "A pair whose meet depends on the order, or NIL."
  (%commutativity-witness s (meet-table s)))

(defun %join-associative-witness (s)
  "A triple on which the join is not associative, or NIL."
  (%associativity-witness (join-table s) (%cardinality s)))

(defun %meet-associative-witness (s)
  "A triple on which the meet is not associative, or NIL."
  (%associativity-witness (meet-table s) (%cardinality s)))

(setf (gethash :join-idempotent *axioms*)
      (cons "x is in x join x" #'%join-idempotent-witness)
      (gethash :meet-idempotent *axioms*)
      (cons "x is in x meet x" #'%meet-idempotent-witness)
      (gethash :join-commutative *axioms*)
      (cons "x join y = y join x" #'%join-commutative-witness)
      (gethash :meet-commutative *axioms*)
      (cons "x meet y = y meet x" #'%meet-commutative-witness)
      (gethash :join-associative *axioms*)
      (cons "(x join y) join z = x join (y join z)" #'%join-associative-witness)
      (gethash :meet-associative *axioms*)
      (cons "(x meet y) meet z = x meet (y meet z)" #'%meet-associative-witness))

;;; Absorption and the order conditions

(defun %absorption-witness (s)
  "A pair (x y) with x not in x meet (x join y) or not in x join (x meet y),
or NIL."
  (let ((n (%cardinality s)) (jt (join-table s)) (mt (meet-table s)))
    (%every-pair-witness s jt
                         (lambda (join i j)
                           (let ((x (bit-singleton i)))
                             (and (logbitp i (%extend mt n x join))
                                  (logbitp i (%extend jt n x (%ref mt n i j)))))))))

(defun %konstantinidou-mittas-witness (s)
  "A pair (x y) with x in x join y and x meet y /= y, or NIL."
  (let ((n (%cardinality s)) (mt (meet-table s)))
    (%every-pair-witness s (join-table s)
                         (lambda (join i j)
                           (not (and (logbitp i join)
                                     (/= (%ref mt n i j) (bit-singleton j))))))))

(defun %strong-witness (s)
  "A pair (x y) with y in x join y and x meet y /= x, or NIL."
  (let ((n (%cardinality s)) (mt (meet-table s)))
    (%every-pair-witness s (join-table s)
                         (lambda (join i j)
                           (not (and (logbitp j join)
                                     (/= (%ref mt n i j) (bit-singleton i))))))))

(setf (gethash :absorption *axioms*)
      (cons "x is in x meet (x join y) and in x join (x meet y)" #'%absorption-witness)
      (gethash :konstantinidou-mittas *axioms*)
      (cons "if x is in x join y, then x meet y = y" #'%konstantinidou-mittas-witness)
      (gethash :strong *axioms*)
      (cons "if y is in x join y, then x meet y = x" #'%strong-witness))

;;; Axiom sets by class

(defgeneric required-axioms (structure)
  (:method-combination append :most-specific-last)
  (:documentation "The axioms STRUCTURE's class requires, most general first."))

(defmethod required-axioms append ((structure finite-hyperstructure))
  '())

(defmethod structure-axioms ((structure finite-hyperstructure))
  (remove-duplicates (append (required-axioms structure) (extra-axioms structure))
                     :from-end t))

(defmethod axiom-violations ((structure finite-hyperstructure) &key (axioms (structure-axioms structure)))
  (loop for axiom in axioms
        for entry = (or (gethash axiom *axioms*) (hl-error "Unknown axiom ~S." axiom))
        for witness = (funcall (cdr entry) structure)
        when witness
          collect (cons axiom (mapcar (lambda (i) (index-element structure i)) witness))))

(defmethod valid-p ((structure finite-hyperstructure) &key (axioms (structure-axioms structure)))
  (null (axiom-violations structure :axioms axioms)))

(defmethod check-axioms ((structure finite-hyperstructure) &key (axioms (structure-axioms structure)))
  (dolist (axiom axioms structure)
    (let ((violation (first (axiom-violations structure :axioms (list axiom)))))
      (when violation
        (error 'axiom-violation :axiom (car violation)
                                :witnesses (cdr violation)
                                :structure structure)))))

(defmethod strong-p ((structure finite-hyperstructure))
  (valid-p structure :axioms '(:strong)))

(defmethod konstantinidou-mittas-p ((structure finite-hyperstructure))
  (valid-p structure :axioms '(:konstantinidou-mittas)))
