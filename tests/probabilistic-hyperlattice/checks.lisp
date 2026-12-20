;;;; tests/probabilistic-hyperlattice/checks.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/probabilistic-hyperlattice-test)

;;; The three brute-force checks of ROADMAP.md, milestone 1.2.0.

(deftest check-1-lattices-under-each-reading
    (:suite roadmap-checks
     :claim "Every lattice of 2 to 8 elements, read as a hyperlattice with singleton joins, satisfies readings (A) and (B) with the height probability exactly when it is modular, and reading (C) on every modular lattice and on 1, 6, 30 and 142 non-modular ones of 5 to 8 elements, with the same verdict from the library and the reference model")
  (let ((mismatches '()) (bound-counts (make-array 9 :initial-element 0)))
    (dolist (e (lattices-between 2 8))
      (let* ((m (car e))
             (table (lattice-table m))
             (p (height-vector m))
             (modular (model-modular-p m)))
        (dolist (reading *readings*)
          (let ((model (model-hyper-valuation-p m table p reading))
                (library (library-law-p m table p reading)))
            ;; The height function is a valuation exactly when M is modular
            ;; (1.1.0 check 2).  On singleton joins (A) and (B) are the
            ;; valuation law; (C) is only its inequality, which modular
            ;; lattices meet with equality.
            (unless (and (eq model library)
                         (if (eq reading :bound) (or model (not modular)) (eq model modular)))
              (push (list reading (describe-model m) :model model :library library) mismatches))
            (when (and (eq reading :bound) model (not modular))
              (incf (aref bound-counts (model-n m))))))))
    (expect-equal '() mismatches
                  :description "the readings agree with modularity on every lattice, as stated")
    (expect-equal '(0 0 0 1 6 30 142) (coerce (subseq bound-counts 2) 'list)
                  :description "non-modular lattices of 2 to 8 elements that satisfy (C), as measured"))
  (let ((p (make-probabilistic-hyperlattice (diamond-lattice) '((:bottom . 0) (:a . 1/2) (:b . 1/2)
                                                                (:c . 1/2) (:top . 1))
                                            :reading :every)))
    (expect (typep p 'probabilistic-lattice)
            "a lattice makes a probabilistic lattice, which is a probabilistic hyperlattice")
    (expect (typep p 'probabilistic-hyperlattice))
    (expect-equal :every (probability-reading p))))

(deftest check-2-upset-hyperlattices
    (:suite roadmap-checks
     :claim "On every lattice of 2 to 6 elements and every strictly monotone probability in sixths: the upset hyperlattice satisfies reading (A) exactly when the lattice satisfies the valuation law, never satisfies reading (B), and satisfies (C) whenever it satisfies (A)")
  (let ((a-wrong '()) (b-wrong '()) (c-wrong '()) (library-wrong '()) (cases 0))
    (dolist (e (lattices-between 2 6))
      (let* ((m (car e))
             (lattice (cdr e))
             (upset (upset-table m))
             (hyperlattice (upset-hyperlattice lattice)))
        (dolist (p (strict-probabilities m 6))
          (incf cases)
          (let ((valuation (and (probability-valuation-p lattice (probability-function p)) t))
                (a (model-hyper-valuation-p m upset p :least))
                (b (model-hyper-valuation-p m upset p :every))
                (c (model-hyper-valuation-p m upset p :bound)))
            (unless (eq a valuation) (push (list (describe-model m) p) a-wrong))
            (when b (push (list (describe-model m) p) b-wrong))
            (when (and a (not c)) (push (list (describe-model m) p) c-wrong))
            (dolist (reading *readings*)
              (let ((library (valid-p (make-probabilistic-hyperlattice hyperlattice (probability-function p)
                                                                       :reading reading :check nil)
                                      :axioms '(:hyper-valuation)))
                    (model (ecase reading (:least a) (:every b) (:bound c))))
                (unless (eq library model)
                  (push (list reading (describe-model m) p) library-wrong))))))))
    (expect (> cases 1000) "more than a thousand lattices and probabilities")
    (expect-equal '() a-wrong :description "(A) holds exactly when the valuation law holds")
    (expect-equal '() b-wrong :description "(B) never holds on an upset hyperlattice of two or more elements")
    (expect-equal '() c-wrong :description "(A) implies (C)")
    (expect-equal '() library-wrong :description "the library agrees with the model")))

(deftest check-3-join-tables
    (:suite roadmap-checks
     :claim "Every join hyperlattice whose meet is a lattice of 2 or 3 elements is found by the search, as the library's axioms check them")
  ;; The library builds a structure from every table the per-pair axioms
  ;; allow and checks it; the search must keep exactly the valid ones.
  (dolist (e (lattices-between 2 3))
    (let* ((m (car e))
           (n (model-n m))
           (pairs (loop for i below n nconc (loop for j from i below n collect (cons i j))))
           (valid 0))
      (labels ((walk (pairs table)
                 (if (null pairs)
                     (when (valid-p (table-hyperlattice m table)) (incf valid))
                     (destructuring-bind (i . j) (first pairs)
                       (dolist (set (pair-candidates m i j))
                         (setf (aref table i j) set (aref table j i) set)
                         (walk (rest pairs) table))))))
        (walk pairs (make-array (list n n))))
      (expect-equal valid (join-tables m)
                    :description (format nil "~D-element lattice: the search finds every valid table" n))))
  ;; The counts, for the record in ROADMAP.md.  The 2-element case is
  ;; worked by hand there.
  (expect-equal '(7 779) (mapcar (lambda (e) (join-tables (car e))) (lattices-between 2 3))))

(deftest check-3-readings-compared
    (:suite roadmap-checks
     :claim "Over every join hyperlattice whose meet is a lattice of 2 to 4 elements and every strictly monotone probability in twelfths, each reading admits the counts recorded in ROADMAP.md; (B) admits only the lattice's own joins, and (A) implies (C)")
  (let ((counts '()) (b-not-lattice '()) (a-not-c '()) (library-wrong '())
        (prng (make-prng 20261220)))
    (dolist (e (lattices-between 2 4))
      (let ((m (car e)))
        (dolist (reading *readings*)
          (push (list (model-n m) reading
                      (loop for p in (strict-probabilities m 12)
                            sum (join-tables m :reading reading :p p
                                               :visit (lambda (table)
                                                        (when (and (eq reading :every)
                                                                   (not (equalp table (lattice-table m))))
                                                          (push (describe-model m) b-not-lattice))
                                                        (when (and (eq reading :least)
                                                                   (not (model-hyper-valuation-p m table p :bound)))
                                                          (push (describe-model m) a-not-c))
                                                        ;; The library agrees on about one table in fifty.
                                                        (when (zerop (prng-below prng 50))
                                                          (unless (library-law-p m table p reading)
                                                            (push (list reading (describe-model m)) library-wrong)))))))
                counts))))
    (expect-equal '() b-not-lattice :description "(B) admits only the lattice's own joins")
    (expect-equal '() a-not-c :description "(A) implies (C)")
    (expect-equal '() library-wrong :description "the library accepts what the search admits")
    ;; Lattices of 2 to 4 elements, in the enumeration's order: the 2-chain,
    ;; the 3-chain, the 2x2 Boolean lattice, then the 4-chain.
    (expect-equal '((2 :least 2) (2 :every 1) (2 :bound 2)
                    (3 :least 121) (3 :every 11) (3 :bound 121)
                    (4 :least 528) (4 :every 11) (4 :bound 3168)
                    (4 :least 12045) (4 :every 55) (4 :bound 12045))
                  (reverse counts)
                  :description "the (join table, probability) pairs each reading admits")))
