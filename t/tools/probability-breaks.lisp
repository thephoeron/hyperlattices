;;;; t/tools/probability-breaks.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

;;;; Shows that the tests of HYPERLATTICES/PROBABILITY can fail: redefine part
;;;; of the system wrongly, run the tests aimed at it, then reload the real
;;;; source.  From the repository root:
;;;;   sbcl --non-interactive --no-userinit --load t/tools/probability-breaks.lisp

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(push (uiop:getcwd) asdf:*central-registry*)
(ql:quickload "hyperlattices/probability/test" :silent t)
(in-package #:hyperlattices/probability)

(defun restore ()
  (handler-bind ((warning #'muffle-warning))
    (dolist (name '("lattice-properties" "probabilistic-lattice"))
      (load (asdf:system-relative-pathname "hyperlattices"
                                           (format nil "src/probability/~A.lisp" name))))))

(defparameter *breaks*
  '(("strict monotonicity allows equal probabilities"
     (define-axiom :probability-strictly-monotone (s n jt mt) "broken"
       (let ((p (probability-vector s)))
         (dotimes (i n)
           (dotimes (j n)
             (when (and (%lt s i j) (> (svref p i) (svref p j)))
               (fail i j))))))
     (constructing-probabilities check-1-boolean-weights))
    ("the valuation law is never checked"
     (define-axiom :probability-valuation (s n jt mt) "broken" nil)
     (constructing-probabilities))
    ("P(1) = 1 is never checked"
     (define-axiom :probability-normalized (s n jt mt) "broken"
       (unless (zerop (svref (probability-vector s) (%zero s))) (fail (%zero s))))
     (constructing-probabilities refusals))
    ("monotonicity is never checked"
     (define-axiom :probability-monotone (s n jt mt) "broken" nil)
     (constructing-probabilities))
    ("modularity looks only at comparable y"
     (defun modular-p (lattice)
       (let ((n (cardinality lattice)))
         (dotimes (x n (values t nil))
           (dotimes (z n)
             (dotimes (y n)
               (when (and (%leq lattice x z) (%leq lattice x y)
                          (/= (%join lattice x (%meet lattice y z))
                              (%meet lattice (%join lattice x y) z)))
                 (return-from modular-p (values nil (%elements lattice x y z)))))))))
     (modularity check-2-modular-iff-l-probabilistic))
    ("height counts the elements below, not the longest chain"
     (defun %ranks (lattice)
       (let* ((n (cardinality lattice)) (rank (make-array n)))
         (dotimes (i n rank)
           (setf (svref rank i) (loop for j below n count (%lt lattice j i))))))
     (height-probabilities check-2-modular-iff-l-probabilistic))
    ("a one-element lattice counts as L-probabilistic"
     (defun l-probabilistic-p (lattice)
       (multiple-value-bind (modular witnesses) (modular-p lattice)
         (if modular (values t nil) (values nil witnesses))))
     (height-probabilities check-2-modular-iff-l-probabilistic))
    ("the pseudocomplement is the first candidate, not the greatest"
     (defun %greatest (lattice predicate)
       (dotimes (i (cardinality lattice) nil)
         (when (funcall predicate i) (return i))))
     (pseudocomplements check-5-pseudocomplements heyting))
    ("every lattice is Heyting"
     (defun heyting-p (lattice) (declare (ignore lattice)) (values t nil))
     (heyting check-3-heyting))
    ("one complement is enough for unique complementation"
     (defun uniquely-complemented-p (lattice)
       (values (and (complemented-p lattice) t) nil))
     (complements-and-boolean check-4-unique-complements))
    ("Boolean means distributive"
     (defun boolean-p (lattice) (and (distributive-p lattice) t))
     (complements-and-boolean check-4-unique-complements))
    ("every lattice is Stone"
     (defun stone-p (lattice) (declare (ignore lattice)) (values t nil))
     (stone-and-refutation check-6-stone))
    ("the refutation lattice joins with the lattice's join"
     (defun refutation-lattice (lattice &key (check t))
       (let ((regular (regular-elements lattice)))
         (make-lattice regular
                       (lambda (a b)
                         (let ((j (join lattice a b)))
                           (if (member j regular) j (top lattice))))
                       (lambda (a b) (meet lattice a b))
                       :test (carrier-test lattice) :check check)))
     (stone-and-refutation check-5-pseudocomplements))
    ("probabilities need not be rationals"
     (defun %probability-vector (lattice probability)
       (map 'simple-vector
            (lambda (x)
              (if (listp probability)
                  (cdr (assoc x probability :test (carrier-test lattice)))
                  (funcall probability x)))
            (elements-vector lattice)))
     (bad-probabilities))))

(defun verdicts (tests &optional (seed 20261220))
  (let ((report (cl-falsify:run (mapcar (lambda (n) (find-symbol (symbol-name n) :hyperlattices/probability-test))
                                        tests)
                                :seed seed :print nil)))
    (mapcar (lambda (r) (list (cl-falsify:result-name r) (cl-falsify:result-verdict r)))
            (cl-falsify:report-results report))))

(let ((*package* (find-package :hyperlattices/probability)) (caught 0))
  (format t "~&IMPLEMENTATION: ~A ~A~%" (lisp-implementation-type) (lisp-implementation-version))
  (format t "Baseline (fixed source): ~S~%"
          (remove-duplicates (mapcar #'second (verdicts (loop for b in *breaks* append (third b))))))
  (dolist (b *breaks*)
    (destructuring-bind (name form tests) b
      (handler-bind ((warning #'muffle-warning)) (eval form))
      (let* ((vs (verdicts tests))
             (hit (some (lambda (v) (member (second v) '(:falsified :flaky))) vs)))
        (when hit (incf caught))
        (format t "~&~:[MISSED~;caught~]  ~A~%~{    ~{~(~A~) ~S~}~%~}" hit name vs)
        (finish-output))
      (restore)))
  (format t "~&~D of ~D breaks caught; tests failing after restore: ~:[none~;~:*~S~]~%" caught (length *breaks*)
          (remove-if (lambda (v) (eq (second v) :corroborated))
                     (verdicts (remove-duplicates (loop for b in *breaks* append (third b))) 777))))
(uiop:quit 0)
