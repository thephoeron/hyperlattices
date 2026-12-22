;;;; tests/hardening.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices-test)

;;; Malformed input must end in a HYPERLATTICE-ERROR (or, for a CHECK-TYPE
;;; on an argument, a TYPE-ERROR), never in a crash elsewhere or a silent
;;; wrong answer.

(defparameter +strangers+ (list :nonsense "string" 1.5 '(1 . 2) #(9) -1 nil))

(defun element-functions (structure)
  "Every exported function that takes an element, as functions of one stranger."
  (let ((x (first (hyperlattices:elements structure))))
    (list (lambda (s) (hyperlattices:join-set structure x s))
          (lambda (s) (hyperlattices:meet-set structure s x))
          (lambda (s) (hyperlattices:join structure s x))
          (lambda (s) (hyperlattices:meet structure x s))
          (lambda (s) (hyperlattices:join-sets structure (list x) (list s)))
          (lambda (s) (hyperlattices:meet-sets structure (list s) (list x)))
          (lambda (s) (hyperlattices:leq structure s x))
          (lambda (s) (hyperlattices:lt structure x s))
          (lambda (s) (hyperlattices:join-leq structure x s))
          (lambda (s) (hyperlattices:join-leq structure s x))
          (lambda (s) (hyperlattices:principal-ideal structure s))
          (lambda (s) (hyperlattices:principal-filter structure s))
          (lambda (s) (hyperlattices:complements structure s))
          (lambda (s) (hyperlattices:ideal-p structure (list x s)))
          (lambda (s) (hyperlattices:filter-p structure (list s)))
          (lambda (s) (hyperlattices:prime-ideal-p structure (list s x)))
          (lambda (s) (hyperlattices:subhyperlattice-p structure (list s)))
          (lambda (s) (hyperlattices:congruence-p structure (list (cons s (hyperlattices:elements structure)))))
          (lambda (s) (hyperlattices:homomorphism-p structure structure (constantly s))))))

(deftest strangers-are-not-elements
    (:suite hardening :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "Every function that takes an element signals NOT-AN-ELEMENT for an object outside the carrier")
  (with-factors ((spec (lattices)) (stranger (one-of +strangers+)))
    (let ((l (build :lattice spec)))
      (expect (not (hyperlattices:element-p l stranger)))
      (dolist (f (element-functions l))
        (expect-signals hyperlattices:not-an-element (funcall f stranger))))))

(deftest operations-that-return-strangers
    (:suite hardening :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A join or meet that returns a stranger, or a non-list for a hyperoperation, is refused at construction")
  (with-factors ((spec (lattices)) (stranger (one-of +strangers+)) (where (one-of '(:join :meet))))
    (let* ((xs (spec-elements spec))
           (bad (lambda (a b) (if (and (eql a (first (last xs))) (eql b (first (last xs)))) stranger (first (spec-join-set spec a b))))))
      (expect-signals hyperlattices:hyperlattice-error
                      (if (eq where :join)
                          (hyperlattices:make-lattice xs bad (single (spec-meet spec)) :test 'eql)
                          (hyperlattices:make-lattice xs (single (spec-join spec)) bad :test 'eql)))
      (expect-signals hyperlattices:hyperlattice-error
                      (hyperlattices:make-superlattice xs (lambda (a b) (list* (first (spec-join-set spec a b)) :dot))
                                            (spec-meet spec) :test 'eql)
                      :description "a dotted list")
      (expect-signals hyperlattices:hyperlattice-error
                      (hyperlattices:make-superlattice xs (lambda (a b) (declare (ignore a b)) (let ((c (list (first xs)))) (setf (cdr c) c) c))
                                            (spec-meet spec) :test 'eql)
                      :description "a circular list"))))

(deftest malformed-arguments (:suite hardening :claim "Bad carriers, tests, axiom lists and tables signal HYPERLATTICE-ERROR")
  (dolist (form (list (lambda () (hyperlattices:make-lattice '(0 1) #'max #'min :test 'string=))
                      (lambda () (hyperlattices:make-lattice '(0 1) #'max #'min :test #'string=))
                      (lambda () (hyperlattices:make-lattice '(0 . 1) #'max #'min))
                      (lambda () (hyperlattices:make-lattice (let ((c (list 0 1))) (setf (cddr c) c) c) #'max #'min))
                      (lambda () (hyperlattices:make-lattice 7 #'max #'min))
                      (lambda () (hyperlattices:make-lattice #() #'max #'min))
                      (lambda () (hyperlattices:make-hyperlattice '(0) (constantly '(0)) #'min :extra-axioms :strong))
                      (lambda () (hyperlattices:make-hyperlattice '(0) (constantly '(0)) #'min :extra-axioms '(:strong . :km)))
                      (lambda () (hyperlattices:make-superlattice '(0) (constantly '(0)) (constantly '(0)) :extra-axioms '(:no-such-axiom)))
                      (lambda () (hyperlattices:operation-from-table '(0 1) '((0 1))))
                      (lambda () (hyperlattices:operation-from-table '(0 1) '((0 1) (1))))
                      (lambda () (hyperlattices:operation-from-table '(0 1) '((0 1) 7)))
                      (lambda () (hyperlattices:operation-from-table '(0 1) '((0 1) (1 1)) :test 'string=))
                      (lambda () (hyperlattices:operation-from-table '(0 . 1) '((0 1) (1 1))))
                      (lambda () (hyperlattices:operation-from-table '(0 1) '((0 1) . 5)))
                      (lambda () (hyperlattices:make-m-hyperlattice '(0 1) #'<= :test 'string=))
                      (lambda () (hyperlattices:lattice-from-order '() #'<=))))
    (expect-signals hyperlattices:hyperlattice-error (funcall form)))
  (expect (hyperlattices:valid-p (hyperlattices:make-lattice '(0 1) #'max #'min :test 'eql)) "the same structure, well formed, is accepted")
  (expect (functionp (hyperlattices:operation-from-table '(0 1) (list #(0 1) (list 1 1)))) "rows may be vectors or lists")
  (expect-signals type-error (hyperlattices:upset-hyperlattice (hyperlattices:lashkenari-davvaz-hyperlattice)))
  (expect-signals type-error (hyperlattices:chain-lattice 0))
  (expect-signals type-error (hyperlattices:boolean-lattice -1)))

(deftest empty-results (:suite hardening :claim "JOIN and MEET refuse an empty result as not single-valued, and the set forms return it")
  (let ((s (hyperlattices:make-superlattice '(0 1) (lambda (a b) (if (= a b) (list a) '())) (lambda (a b) (list (min a b)))
                                 :test 'eql :check nil)))
    (expect-equal '() (hyperlattices:join-set s 0 1))
    (expect-signals hyperlattices:not-single-valued (hyperlattices:join s 0 1))
    (expect-equal :join-nonempty (car (first (hyperlattices:axiom-violations s))))
    (expect-signals hyperlattices:axiom-violation (hyperlattices:check-axioms s))))

(deftest random-tables-never-crash
    (:suite hardening :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "On arbitrary tables every predicate returns or signals HYPERLATTICE-ERROR; CHECK-AXIOMS agrees with AXIOM-VIOLATIONS")
  (with-factors ((spec (tables :symmetric :sometimes :empty-percent 15)))
    (let ((s (build :superlattice spec :check nil)))
      (let ((violations (hyperlattices:axiom-violations s)))
        (if violations
            (handler-case (progn (hyperlattices:check-axioms s) (expect nil "no condition"))
              (hyperlattices:axiom-violation (c)
                (expect-equal (car (first violations)) (hyperlattices:axiom-violation-axiom c))
                (expect-equal (cdr (first violations)) (hyperlattices:axiom-violation-witnesses c))))
            (expect (eq s (hyperlattices:check-axioms s)))))
      (dolist (f (list #'hyperlattices:distributive-p #'hyperlattices:s-distributive-p #'hyperlattices:covers #'hyperlattices:bottom #'hyperlattices:top
                       #'hyperlattices:bounded-p #'hyperlattices:complemented-p #'hyperlattices:strong-p #'hyperlattices:konstantinidou-mittas-p
                       (lambda (s) (hyperlattices:print-tables s (make-broadcast-stream)))
                       (lambda (s) (hyperlattices:congruence-p s (list (hyperlattices:elements s))))
                       (lambda (s) (hyperlattices:isomorphic-p s s))))
        (handler-case (progn (funcall f s) (expect t))
          (hyperlattices:hyperlattice-error () (expect t))
          (error (e) (expect nil (format nil "~A" e))))))))

(deftest a-relation-that-runs-in-a-circle
    (:suite hardening
     :claim "On a superlattice with 0 < 2 < 1 < 0 the functions on covers, chains and antichains signal HYPERLATTICE-ERROR, and those on one element at a time answer")
  (flet ((lookup (entries)
           (lambda (a b)
             (rest (assoc (list (min a b) (max a b)) entries :test #'equal)))))
    (let ((s (hyperlattices:make-superlattice
              '(0 1 2)
              (lookup '(((0 0) 0) ((0 1) 0) ((0 2) 0 1 2) ((1 1) 1) ((1 2) 1 2) ((2 2) 2)))
              (lookup '(((0 0) 0 2) ((0 1) 1 2) ((0 2) 0 1) ((1 1) 0 1) ((1 2) 0 2) ((2 2) 1 2)))
              :test 'eql :ordered nil)))
      (expect (hyperlattices:lt s 0 2))
      (expect (hyperlattices:lt s 2 1))
      (expect (hyperlattices:lt s 1 0))
      (expect-equal '(nil nil) (multiple-value-list (hyperlattices:bottom s)))
      (dolist (f (list #'hyperlattices:covers #'hyperlattices:longest-chain #'hyperlattices:height
                       #'hyperlattices:maximum-antichain #'hyperlattices:width))
        (expect-signals hyperlattices:hyperlattice-error (funcall f s))))))
