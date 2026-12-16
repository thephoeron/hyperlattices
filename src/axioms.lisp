;;;; axioms.lisp -- named axioms, checked exhaustively over the finite carrier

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

(in-package #:hyperlattices)

(defvar *axioms* (make-hash-table :test 'eq)
  "Maps each axiom keyword to (DESCRIPTION . CHECKER). A checker takes a
structure and returns NIL, or a list of witness indices for which the axiom fails.")

(defmacro define-axiom (name (structure n join meet) description &body body)
  "Define the axiom NAME. BODY runs with N bound to the cardinality and JOIN and
MEET to the operation tables; it calls (FAIL index...) to report witnesses."
  `(setf (gethash ,name *axioms*)
         (cons ,description
               (lambda (,structure)
                 (let ((,n (cardinality ,structure))
                       (,join (join-table ,structure))
                       (,meet (meet-table ,structure)))
                   (declare (ignorable ,n ,join ,meet))
                   (block axiom
                     (flet ((fail (&rest indices)
                              (return-from axiom indices)))
                       (declare (ignorable (function fail)))
                       ,@body)
                     nil))))))

(defun axiom-description (axiom)
  "A one-line description of the named AXIOM."
  (car (or (gethash axiom *axioms*)
           (hl-error "Unknown axiom ~S." axiom))))

;;; Totality

(define-axiom :join-nonempty (s n jt mt)
    "every join is a non-empty set"
  (dotimes (i n)
    (dotimes (j n)
      (when (zerop (%ref jt n i j)) (fail i j)))))

(define-axiom :meet-nonempty (s n jt mt)
    "every meet is a non-empty set"
  (dotimes (i n)
    (dotimes (j n)
      (when (zerop (%ref mt n i j)) (fail i j)))))

(define-axiom :join-single-valued (s n jt mt)
    "every join is a single element"
  (dotimes (i n)
    (dotimes (j n)
      (unless (singleton-bitset-p (%ref jt n i j)) (fail i j)))))

(define-axiom :meet-single-valued (s n jt mt)
    "every meet is a single element"
  (dotimes (i n)
    (dotimes (j n)
      (unless (singleton-bitset-p (%ref mt n i j)) (fail i j)))))

;;; Idempotence, commutativity, associativity

(define-axiom :join-idempotent (s n jt mt)
    "x is in x join x"
  (dotimes (i n)
    (unless (logbitp i (%ref jt n i i)) (fail i))))

(define-axiom :meet-idempotent (s n jt mt)
    "x is in x meet x"
  (dotimes (i n)
    (unless (logbitp i (%ref mt n i i)) (fail i))))

(define-axiom :join-commutative (s n jt mt)
    "x join y = y join x"
  (dotimes (i n)
    (loop for j from (1+ i) below n
          unless (= (%ref jt n i j) (%ref jt n j i)) do (fail i j))))

(define-axiom :meet-commutative (s n jt mt)
    "x meet y = y meet x"
  (dotimes (i n)
    (loop for j from (1+ i) below n
          unless (= (%ref mt n i j) (%ref mt n j i)) do (fail i j))))

(defun %associativity-witness (table n)
  (dotimes (i n nil)
    (let ((x (bit-singleton i)))
      (dotimes (j n)
        (let ((xy (%ref table n i j)))
          (dotimes (k n)
            (unless (= (%extend table n xy (bit-singleton k))
                       (%extend table n x (%ref table n j k)))
              (return-from %associativity-witness (list i j k)))))))))

(define-axiom :join-associative (s n jt mt)
    "(x join y) join z = x join (y join z)"
  (let ((witness (%associativity-witness jt n)))
    (when witness (apply #'fail witness))))

(define-axiom :meet-associative (s n jt mt)
    "(x meet y) meet z = x meet (y meet z)"
  (let ((witness (%associativity-witness mt n)))
    (when witness (apply #'fail witness))))

;;; Absorption and the order conditions

(define-axiom :absorption (s n jt mt)
    "x is in x meet (x join y) and in x join (x meet y)"
  (dotimes (i n)
    (let ((x (bit-singleton i)))
      (dotimes (j n)
        (unless (and (logbitp i (%extend mt n x (%ref jt n i j)))
                     (logbitp i (%extend jt n x (%ref mt n i j))))
          (fail i j))))))

(define-axiom :konstantinidou-mittas (s n jt mt)
    "if x is in x join y, then x meet y = y"
  (dotimes (i n)
    (dotimes (j n)
      (when (and (logbitp i (%ref jt n i j))
                 (/= (%ref mt n i j) (bit-singleton j)))
        (fail i j)))))

(define-axiom :strong (s n jt mt)
    "if y is in x join y, then x meet y = x"
  (dotimes (i n)
    (dotimes (j n)
      (when (and (logbitp j (%ref jt n i j))
                 (/= (%ref mt n i j) (bit-singleton i)))
        (fail i j)))))

(define-axiom :preorder (s n jt mt)
    "the underlying relation is reflexive and transitive"
  (unless (typep s (quote m-hyperlattice))
    (hl-error "The axiom :PREORDER applies only to an M-HYPERLATTICE, not to ~S." s))
  (let ((up (preorder-table s)))
    (dotimes (i n)
      (unless (logbitp i (svref up i)) (fail i))
      (do-bits (j (svref up i))
        (unless (bitset-subset-p (svref up j) (svref up i)) (fail i j))))))

;;; Axiom sets by class

(defgeneric required-axioms (structure)
  (:method-combination append :most-specific-last)
  (:documentation "The axioms STRUCTURE's class requires, most general first."))

(defmethod required-axioms append ((structure superlattice))
  '(:join-nonempty :meet-nonempty
    :join-idempotent :meet-idempotent
    :join-commutative :meet-commutative
    :join-associative :meet-associative
    :absorption))

(defmethod required-axioms append ((structure hyperlattice))
  '(:meet-single-valued))

(defmethod required-axioms append ((structure lattice))
  '(:join-single-valued))

(defmethod required-axioms append ((structure m-hyperlattice))
  '(:preorder :join-nonempty :meet-nonempty))

(defun structure-axioms (structure)
  "Every axiom STRUCTURE is required to satisfy: its class's, then its extras."
  (remove-duplicates (append (required-axioms structure) (extra-axioms structure))
                     :from-end t))

(defun axiom-violations (structure &key (axioms (structure-axioms structure)))
  "Check AXIOMS against STRUCTURE. Return a list of (AXIOM . WITNESSES), one
for each failing axiom, where WITNESSES are elements for which it fails."
  (loop for axiom in axioms
        for entry = (or (gethash axiom *axioms*) (hl-error "Unknown axiom ~S." axiom))
        for witness = (funcall (cdr entry) structure)
        when witness
          collect (cons axiom (mapcar (lambda (i) (index-element structure i)) witness))))

(defun valid-p (structure &key (axioms (structure-axioms structure)))
  "True when STRUCTURE satisfies every one of AXIOMS."
  (null (axiom-violations structure :axioms axioms)))

(defun check-axioms (structure &key (axioms (structure-axioms structure)))
  "Signal AXIOM-VIOLATION for the first of AXIOMS that STRUCTURE fails.
Return STRUCTURE otherwise."
  (dolist (axiom axioms structure)
    (let ((violation (first (axiom-violations structure :axioms (list axiom)))))
      (when violation
        (error 'axiom-violation :axiom (car violation)
                                :witnesses (cdr violation)
                                :structure structure)))))

(defun strong-p (structure)
  "True when y in x join y implies x meet y = x: a strong join hyperlattice
in the sense of Rasouli and Davvaz (2010). On any structure with commutative
join and meet this is the same condition as KONSTANTINIDOU-MITTAS-P."
  (valid-p structure :axioms '(:strong)))

(defun konstantinidou-mittas-p (structure)
  "True when x in x join y implies x meet y = y, the fifth axiom of
Konstantinidou and Mittas (1977). Equivalent to STRONG-P whenever join and
meet are commutative; Kehayopulu (2019) recommends treating it as an extra
property rather than part of the definition, as this library does."
  (valid-p structure :axioms '(:konstantinidou-mittas)))
