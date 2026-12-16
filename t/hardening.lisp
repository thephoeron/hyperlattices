;;;; t/hardening.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices-test)

;;; Malformed input must end in a HYPERLATTICE-ERROR (or, for a CHECK-TYPE
;;; on an argument, a TYPE-ERROR), never in a crash elsewhere or a silent
;;; wrong answer.

(defparameter +strangers+ (list :nonsense "string" 1.5 '(1 . 2) #(9) -1 nil))

(defun element-functions (structure)
  "Every exported function that takes an element, as functions of one stranger."
  (let ((x (first (hl:elements structure))))
    (list (lambda (s) (hl:join-set structure x s))
          (lambda (s) (hl:meet-set structure s x))
          (lambda (s) (hl:join structure s x))
          (lambda (s) (hl:meet structure x s))
          (lambda (s) (hl:join-sets structure (list x) (list s)))
          (lambda (s) (hl:meet-sets structure (list s) (list x)))
          (lambda (s) (hl:leq structure s x))
          (lambda (s) (hl:lt structure x s))
          (lambda (s) (hl:join-leq structure x s))
          (lambda (s) (hl:join-leq structure s x))
          (lambda (s) (hl:principal-ideal structure s))
          (lambda (s) (hl:principal-filter structure s))
          (lambda (s) (hl:complements structure s))
          (lambda (s) (hl:ideal-p structure (list x s)))
          (lambda (s) (hl:filter-p structure (list s)))
          (lambda (s) (hl:prime-ideal-p structure (list s x)))
          (lambda (s) (hl:subhyperlattice-p structure (list s)))
          (lambda (s) (hl:congruence-p structure (list (cons s (hl:elements structure)))))
          (lambda (s) (hl:homomorphism-p structure structure (constantly s))))))

(deftest strangers-are-not-elements
    (:suite hardening :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "Every function that takes an element signals NOT-AN-ELEMENT for an object outside the carrier")
  (with-factors ((spec (lattices)) (stranger (one-of +strangers+)))
    (let ((l (build :lattice spec)))
      (expect (not (hl:element-p l stranger)))
      (dolist (f (element-functions l))
        (expect-signals hl:not-an-element (funcall f stranger))))))

(deftest operations-that-return-strangers
    (:suite hardening :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A join or meet that returns a stranger, or a non-list for a hyperoperation, is refused at construction")
  (with-factors ((spec (lattices)) (stranger (one-of +strangers+)) (where (one-of '(:join :meet))))
    (let* ((xs (spec-elements spec))
           (bad (lambda (a b) (if (and (eql a (first (last xs))) (eql b (first (last xs)))) stranger (first (spec-join-set spec a b))))))
      (expect-signals hl:hyperlattice-error
                      (if (eq where :join)
                          (hl:make-lattice xs bad (single (spec-meet spec)) :test 'eql)
                          (hl:make-lattice xs (single (spec-join spec)) bad :test 'eql)))
      (expect-signals hl:hyperlattice-error
                      (hl:make-superlattice xs (lambda (a b) (list* (first (spec-join-set spec a b)) :dot))
                                            (spec-meet spec) :test 'eql)
                      :description "a dotted list")
      (expect-signals hl:hyperlattice-error
                      (hl:make-superlattice xs (lambda (a b) (declare (ignore a b)) (let ((c (list (first xs)))) (setf (cdr c) c) c))
                                            (spec-meet spec) :test 'eql)
                      :description "a circular list"))))

(deftest malformed-arguments (:suite hardening :claim "Bad carriers, tests, axiom lists and tables signal HYPERLATTICE-ERROR")
  (dolist (form (list (lambda () (hl:make-lattice '(0 1) #'max #'min :test 'string=))
                      (lambda () (hl:make-lattice '(0 1) #'max #'min :test #'string=))
                      (lambda () (hl:make-lattice '(0 . 1) #'max #'min))
                      (lambda () (hl:make-lattice (let ((c (list 0 1))) (setf (cddr c) c) c) #'max #'min))
                      (lambda () (hl:make-lattice 7 #'max #'min))
                      (lambda () (hl:make-lattice #() #'max #'min))
                      (lambda () (hl:make-hyperlattice '(0) (constantly '(0)) #'min :extra-axioms :strong))
                      (lambda () (hl:make-hyperlattice '(0) (constantly '(0)) #'min :extra-axioms '(:strong . :km)))
                      (lambda () (hl:make-superlattice '(0) (constantly '(0)) (constantly '(0)) :extra-axioms '(:no-such-axiom)))
                      (lambda () (hl:operation-from-table '(0 1) '((0 1))))
                      (lambda () (hl:operation-from-table '(0 1) '((0 1) (1))))
                      (lambda () (hl:operation-from-table '(0 1) '((0 1) 7)))
                      (lambda () (hl:operation-from-table '(0 1) '((0 1) (1 1)) :test 'string=))
                      (lambda () (hl:operation-from-table '(0 . 1) '((0 1) (1 1))))
                      (lambda () (hl:operation-from-table '(0 1) '((0 1) . 5)))
                      (lambda () (hl:make-m-hyperlattice '(0 1) #'<= :test 'string=))
                      (lambda () (hl:lattice-from-order '() #'<=))))
    (expect-signals hl:hyperlattice-error (funcall form)))
  (expect (hl:valid-p (hl:make-lattice '(0 1) #'max #'min :test 'eql)) "the same structure, well formed, is accepted")
  (expect (functionp (hl:operation-from-table '(0 1) (list #(0 1) (list 1 1)))) "rows may be vectors or lists")
  (expect-signals type-error (hl:upset-hyperlattice (hl:lashkenari-davvaz-hyperlattice)))
  (expect-signals type-error (hl:chain-lattice 0))
  (expect-signals type-error (hl:boolean-lattice -1)))

(deftest empty-results (:suite hardening :claim "JOIN and MEET refuse an empty result as not single-valued, and the set forms return it")
  (let ((s (hl:make-superlattice '(0 1) (lambda (a b) (if (= a b) (list a) '())) (lambda (a b) (list (min a b)))
                                 :test 'eql :check nil)))
    (expect-equal '() (hl:join-set s 0 1))
    (expect-signals hl:not-single-valued (hl:join s 0 1))
    (expect-equal :join-nonempty (car (first (hl:axiom-violations s))))
    (expect-signals hl:axiom-violation (hl:check-axioms s))))

(deftest random-tables-never-crash
    (:suite hardening :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "On arbitrary tables every predicate returns or signals HYPERLATTICE-ERROR; CHECK-AXIOMS agrees with AXIOM-VIOLATIONS")
  (with-factors ((spec (tables :symmetric :sometimes :empty-percent 15)))
    (let ((s (build :superlattice spec :check nil)))
      (let ((violations (hl:axiom-violations s)))
        (if violations
            (handler-case (progn (hl:check-axioms s) (expect nil "no condition"))
              (hl:axiom-violation (c)
                (expect-equal (car (first violations)) (hl:axiom-violation-axiom c))
                (expect-equal (cdr (first violations)) (hl:axiom-violation-witnesses c))))
            (expect (eq s (hl:check-axioms s)))))
      (dolist (f (list #'hl:distributive-p #'hl:s-distributive-p #'hl:covers #'hl:bottom #'hl:top
                       #'hl:bounded-p #'hl:complemented-p #'hl:strong-p #'hl:konstantinidou-mittas-p
                       (lambda (s) (hl:print-tables s (make-broadcast-stream)))
                       (lambda (s) (hl:congruence-p s (list (hl:elements s))))
                       (lambda (s) (hl:isomorphic-p s s))))
        (handler-case (progn (funcall f s) (expect t))
          (hl:hyperlattice-error () (expect t))
          (error (e) (expect nil (format nil "~A" e))))))))
