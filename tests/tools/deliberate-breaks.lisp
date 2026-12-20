;;;; tests/tools/deliberate-breaks.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

;;;; Shows that the tests can fail: redefine part of the library wrongly, run
;;;; the tests aimed at it, then reload the real source.  From the repository
;;;; root:
;;;;   sbcl --non-interactive --no-userinit --load tests/tools/deliberate-breaks.lisp

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(push (uiop:getcwd) asdf:*central-registry*)
(ql:quickload "hyperlattices/test" :silent t)

(defpackage #:hyperlattices/deliberate-breaks
  (:use #:common-lisp #:hyperlattices/generic-interface #:hyperlattices/internals
        #:hyperlattices/conditions #:hyperlattices/finite-hyperstructure #:hyperlattices/superlattice
        #:hyperlattices/hyperlattice #:hyperlattices/lattice #:hyperlattices/m-hyperlattice
        #:hyperlattices/probabilistic-lattice))
(in-package #:hyperlattices/deliberate-breaks)

(defun generic-functions ()
  "Every generic function of the library, with REQUIRED-AXIOMS."
  (cons 'required-axioms
        (loop for s being the external-symbols of :hyperlattices/generic-interface
              when (typep (and (fboundp s) (fdefinition s)) 'generic-function) collect s)))

(defparameter *methods*
  (loop for name in (generic-functions)
        collect (cons name (copy-list (sb-mop:generic-function-methods (fdefinition name)))))
  "The methods each generic function has before any break.")

(defun restore ()
  "Take off any method a break added, then reload every source file of the
system, which puts back each method and function a break redefined."
  (loop for (name . methods) in *methods*
        do (let ((function (fdefinition name)))
             (dolist (method (sb-mop:generic-function-methods function))
               (unless (member method methods) (remove-method function method)))))
  (handler-bind ((warning #'muffle-warning))
    (labels ((walk (component)
               (if (typep component 'asdf:parent-component)
                   (mapc #'walk (asdf:component-children component))
                   (load (asdf:component-pathname component)))))
      (walk (asdf:find-system "hyperlattices")))))

(defparameter *breaks*
  '(("absorption checks only x in x meet (x join y)"
     (define-axiom :absorption (s n jt mt) "broken"
       (dotimes (i n)
         (dotimes (j n)
           (unless (logbitp i (%extend mt n (bit-singleton i) (%ref jt n i j)))
             (fail i j)))))
     (axioms-match-definitions constructors-check-their-axioms))
    ("strong reads x in x join y, as KM does"
     (define-axiom :strong (s n jt mt) "broken"
       (dotimes (i n)
         (dotimes (j n)
           (when (and (logbitp i (%ref jt n i j)) (/= (%ref mt n i j) (bit-singleton i)))
             (fail i j)))))
     (strong-is-konstantinidou-mittas strong-and-km-by-symmetry axioms-match-definitions))
    ("associativity never looks at z"
     (defun hyperlattices/finite-hyperstructure::%associativity-witness (table n)
       (dotimes (i n nil)
         (dotimes (j n)
           (unless (= (%extend table n (%ref table n i j) (bit-singleton j))
                      (%extend table n (bit-singleton i) (%ref table n j j)))
             (return-from hyperlattices/finite-hyperstructure::%associativity-witness (list i j j))))))
     (axioms-match-definitions))
    ("commutativity compares a row with itself"
     (define-axiom :join-commutative (s n jt mt) "broken" nil)
     (axioms-match-definitions constructors-check-their-axioms))
    ("LEQ reads the order backwards"
     (defmethod leq ((structure finite-hyperstructure) a b) (%leq structure (element-index structure b) (element-index structure a)))
     (lattice-operations-match-spec hyperlattice-order-is-partial order))
    ("set extension intersects where it should unite"
     (defun %extend (table n a b)
       (let ((result -1))
         (do-bits (i a (if (= result -1) 0 result))
           (do-bits (j b) (setf result (logand result (%ref table n i j)))))))
     (set-operations-match-model distributivity-matches-model))
    ("distributivity compares a side with itself"
     (defmethod distributive-p ((structure finite-hyperstructure)) (declare (ignore structure)) (values t nil))
     (distributivity-matches-model distributivity))
    ("complements ignore the zero"
     (defmethod complements ((structure finite-hyperstructure) x)
       (let ((n (cardinality structure)) (i (element-index structure x))
             (u (element-index structure (top structure))))
         (loop for j below n when (logbitp u (%ref (join-table structure) n i j))
               collect (index-element structure j))))
     (complements-match-model complements))
    ("prime ideals need not be proper"
     (defmethod prime-ideal-p ((structure finite-hyperstructure) subset)
       (let ((set (elements-bitset structure subset)) (n (cardinality structure)))
         (and (ideal-p structure subset)
              (dotimes (i n t)
                (dotimes (j n)
                  (when (and (plusp (logand set (%ref (meet-table structure) n i j)))
                             (not (logbitp i set)) (not (logbitp j set)))
                    (return-from prime-ideal-p nil)))))))
     (subsets-match-model ideals-and-filters))
    ("ideals need not be down-closed"
     (defun hyperlattices/finite-hyperstructure::%down-closed-p (structure set) (declare (ignore structure set)) t)
     (subsets-match-model ideals-and-filters))
    ("congruences checked on join only"
     (defmethod congruence-p ((structure finite-hyperstructure) classes)
       (let* ((n (cardinality structure)) (ids (make-array n)))
         (loop for class in classes for c from 0
               do (dolist (x class) (setf (svref ids (element-index structure x)) c)))
         (flet ((cls (set) (let ((r 0)) (do-bits (k set r) (setf r (logior r (ash 1 (svref ids k))))))))
           (dotimes (i n (values t nil))
             (dotimes (j n)
               (when (= (svref ids i) (svref ids j))
                 (dotimes (k n)
                   (unless (= (cls (%ref (join-table structure) n i k)) (cls (%ref (join-table structure) n j k)))
                     (return-from congruence-p
                       (values nil (list (index-element structure i) (index-element structure j)
                                         (index-element structure k))))))))))))
     (congruences-match-model congruences))
    ("weak homomorphisms checked as strong"
     (defmethod homomorphism-p :around ((source finite-hyperstructure) (target finite-hyperstructure) function
                                &key (mode :strong))
       (declare (ignore mode))
       (call-next-method source target function :mode :strong))
     (homomorphisms-match-model))
    ("isomorphism search compares only the join table"
     (defmethod isomorphism :around ((source finite-hyperstructure) (target finite-hyperstructure))
       (let ((s (make-instance (class-of source) :elements (elements-vector source) :index (index-table source)
                               :test (carrier-test source) :join-table (join-table source)
                               :meet-table (join-table source)))
             (u (make-instance (class-of target) :elements (elements-vector target) :index (index-table target)
                               :test (carrier-test target) :join-table (join-table target)
                               :meet-table (join-table target))))
         (call-next-method s u)))
     (isomorphism-by-brute-force morphisms))
    ("maximum antichain takes the vertex cover's side"
     (defmethod maximum-antichain :around ((structure finite-hyperstructure))
       (let ((good (call-next-method)))
         (or (remove-if (lambda (x) (member x good :test #'equal)) (elements structure)) good)))
     (width-and-height-by-brute-force order))
    ("height counts elements, not steps"
     (defmethod height ((structure finite-hyperstructure)) (length (longest-chain structure)))
     (width-and-height-by-brute-force order))
    ("duplicates keep their last occurrence"
     (let ((real #'%carrier))
       (setf (fdefinition '%carrier)
             (lambda (elements test)
               (funcall real (reverse (remove-duplicates (reverse (coerce elements 'list)) :test test :from-end t))
                        test))))
     (construction))
    ("a stranger is taken as the first element"
     (defun element-index (structure object)
       (multiple-value-bind (index found) (gethash object (index-table structure))
         (if found index 0)))
     (strangers-are-not-elements operations))
    ("a hyperoperation may return a dotted list"
     (defun proper-list-p (object)
       ;; Dotted lists pass; circular ones still fail, so that nothing loops.
       (and (listp object)
            (loop for tail = object then (cdr tail) for k below 1000
                  while (consp tail) finally (return (< k 1000)))))
     (operations-that-return-strangers malformed-arguments))
    ("upset hyperlattice joins go down"
     (defmethod upset-hyperlattice ((lattice lattice) &key (check t))
       (make-hyperlattice (elements lattice)
                          (lambda (a b) (principal-ideal lattice (join lattice a b)))
                          (lambda (a b) (meet lattice a b))
                          :test (carrier-test lattice) :check check))
     (upset-hyperlattice-properties upset-hyperlattice))
    ("Morgado joins are every upper bound"
     (defun make-m-hyperlattice (elements preorder &key (test 'equal) (check t))
       (multiple-value-bind (vector index) (%carrier elements test)
         (let* ((up (%relation-rows vector preorder)) (down (%transpose-rows up)))
           (flet ((bounds (rows a b)
                    (bitset-elements-of vector (logand (svref rows (gethash a index)) (svref rows (gethash b index))))))
             (%make 'm-hyperlattice (coerce vector 'list)
                    (lambda (a b) (bounds up a b)) t (lambda (a b) (bounds down a b)) t
                    :test test :check check :initargs (list :preorder-table up))))))
     (m-hyperlattice-recovers-preorder morgado))
    ("products meet with the join"
     (defmethod direct-product :around ((first finite-hyperstructure) (second finite-hyperstructure) &key (check t))
       (let ((p (call-next-method first second :check nil)))
         (setf (slot-value p 'hyperlattices/finite-hyperstructure::meet-table) (join-table p))
         (when check (check-axioms p))
         p))
     (direct-products-are-componentwise products))
    ("unknown extra axioms are accepted"
     (defun axiom-description (axiom) (car (gethash axiom *axioms* (list "unknown"))))
     (malformed-arguments axioms-api))
    ;; The generic interface.
    ("a lattice property accepts any object"
     (defmethod modular-p ((lattice t)) (values t nil))
     (wrong-types-signal-type-error))
    ("a lattice property applies to every hyperstructure"
     (defmethod modular-p ((lattice finite-hyperstructure)) (values t nil))
     (wrong-types-signal-type-error))
    ("hyperlattices multiply as superlattices"
     (defmethod direct-product ((first hyperlattice) (second hyperlattice) &key (check t))
       (%direct-product 'superlattice first second check))
     (most-specific-methods))
    ("REQUIRED-AXIOMS keeps only the most specific class's axioms"
     (defmethod required-axioms :around ((structure finite-hyperstructure))
       (last (call-next-method)))
     (most-specific-methods))
    ;; Probabilistic lattices and the lattice properties.
    ("strict monotonicity allows equal probabilities"
     (define-axiom :probability-strictly-monotone (s n jt mt) "broken"
       (let ((p (hyperlattices/probabilistic-lattice::probability-vector s)))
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
       (unless (zerop (svref (hyperlattices/probabilistic-lattice::probability-vector s) (%zero s)))
         (fail (%zero s))))
     (constructing-probabilities refusals))
    ("monotonicity is never checked"
     (define-axiom :probability-monotone (s n jt mt) "broken" nil)
     (constructing-probabilities))
    ("modularity looks only at comparable y"
     (defmethod modular-p ((lattice lattice))
       (let ((n (cardinality lattice)))
         (dotimes (x n (values t nil))
           (dotimes (z n)
             (dotimes (y n)
               (when (and (%leq lattice x z) (%leq lattice x y)
                          (/= (%join lattice x (%meet lattice y z))
                              (%meet lattice (%join lattice x y) z)))
                 (return-from modular-p (values nil (%index-elements lattice x y z)))))))))
     (modularity check-2-modular-iff-l-probabilistic))
    ("height counts the elements below, not the longest chain"
     (defun hyperlattices/probabilistic-lattice::%ranks (lattice)
       (let* ((n (cardinality lattice)) (rank (make-array n)))
         (dotimes (i n rank)
           (setf (svref rank i) (loop for j below n count (%lt lattice j i))))))
     (height-probabilities check-2-modular-iff-l-probabilistic))
    ("a one-element lattice counts as L-probabilistic"
     (defmethod l-probabilistic-p ((lattice lattice))
       (multiple-value-bind (modular witnesses) (modular-p lattice)
         (if modular (values t nil) (values nil witnesses))))
     (height-probabilities check-2-modular-iff-l-probabilistic))
    ("the pseudocomplement is the first candidate, not the greatest"
     (defun %greatest (lattice predicate)
       (dotimes (i (cardinality lattice) nil)
         (when (funcall predicate i) (return i))))
     (pseudocomplements check-5-pseudocomplements heyting))
    ("every lattice is Heyting"
     (defmethod heyting-p ((lattice lattice)) (values t nil))
     (heyting check-3-heyting))
    ("one complement is enough for unique complementation"
     (defmethod uniquely-complemented-p ((lattice lattice))
       (values (and (complemented-p lattice) t) nil))
     (complements-and-boolean check-4-unique-complements))
    ("Boolean means distributive"
     (defmethod boolean-p ((lattice lattice)) (and (distributive-p lattice) t))
     (complements-and-boolean check-4-unique-complements))
    ("every lattice is Stone"
     (defmethod stone-p ((lattice lattice)) (values t nil))
     (stone-and-refutation check-6-stone))
    ("the refutation lattice joins with the lattice's join"
     (defmethod refutation-lattice ((lattice lattice) &key (check t))
       (let ((regular (regular-elements lattice)))
         (make-lattice regular
                       (lambda (a b)
                         (let ((j (join lattice a b)))
                           (if (member j regular) j (top lattice))))
                       (lambda (a b) (meet lattice a b))
                       :test (carrier-test lattice) :check check)))
     (stone-and-refutation check-5-pseudocomplements))
    ("probabilities need not be rationals"
     (defun hyperlattices/probabilistic-lattice::%probability-vector (lattice probability)
       (map 'simple-vector
            (lambda (x)
              (if (listp probability)
                  (cdr (assoc x probability :test (carrier-test lattice)))
                  (funcall probability x)))
            (elements-vector lattice)))
     (bad-probabilities))))

(defun bitset-elements-of (vector set)
  (let ((r '())) (do-bits (i set (nreverse r)) (push (svref vector i) r))))

(defun test-symbol (name)
  "The test NAME names, in the suite of the library or of probabilistic lattices."
  (loop for package in '(:hyperlattices-test :hyperlattices/probabilistic-lattice-test)
        for symbol = (find-symbol (symbol-name name) package)
        when (and symbol (eq (symbol-package symbol) (find-package package))) return symbol
        finally (error "No test is named ~A." name)))

(defun verdicts (tests &optional (seed 20261216))
  (let ((report (cl-falsify:run (mapcar #'test-symbol tests)
                                :seed seed :print nil)))
    (mapcar (lambda (r) (list (cl-falsify:result-name r) (cl-falsify:result-verdict r)))
            (cl-falsify:report-results report))))

(let ((*package* (find-package :hyperlattices/deliberate-breaks)) (caught 0))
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
