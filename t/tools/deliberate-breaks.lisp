;;;; t/tools/deliberate-breaks.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

;;;; Shows that the tests can fail: redefine part of the library wrongly, run
;;;; the tests aimed at it, then reload the real source.  From the repository
;;;; root:
;;;;   sbcl --non-interactive --no-userinit --load t/tools/deliberate-breaks.lisp

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(push (uiop:getcwd) asdf:*central-registry*)
(ql:quickload "hyperlattices/test" :silent t)
(in-package #:hyperlattices)

(defun restore ()
  (handler-bind ((warning #'muffle-warning))
    (dolist (name '("bitset" "conditions" "core" "axioms" "order" "properties"
                    "morphisms" "constructions" "examples"))
      (load (asdf:system-relative-pathname "hyperlattices" (format nil "src/~A.lisp" name))))))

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
     (defun %associativity-witness (table n)
       (dotimes (i n nil)
         (dotimes (j n)
           (unless (= (%extend table n (%ref table n i j) (bit-singleton j))
                      (%extend table n (bit-singleton i) (%ref table n j j)))
             (return-from %associativity-witness (list i j j))))))
     (axioms-match-definitions))
    ("commutativity compares a row with itself"
     (define-axiom :join-commutative (s n jt mt) "broken" nil)
     (axioms-match-definitions constructors-check-their-axioms))
    ("LEQ reads the order backwards"
     (defun leq (structure a b) (%leq structure (element-index structure b) (element-index structure a)))
     (lattice-operations-match-spec hyperlattice-order-is-partial order))
    ("set extension intersects where it should unite"
     (defun %extend (table n a b)
       (let ((result -1))
         (do-bits (i a (if (= result -1) 0 result))
           (do-bits (j b) (setf result (logand result (%ref table n i j)))))))
     (set-operations-match-model distributivity-matches-model))
    ("distributivity compares a side with itself"
     (defun distributive-p (structure) (declare (ignore structure)) (values t nil))
     (distributivity-matches-model distributivity))
    ("complements ignore the zero"
     (defun complements (structure x)
       (let ((n (cardinality structure)) (i (element-index structure x))
             (u (element-index structure (top structure))))
         (loop for j below n when (logbitp u (%ref (join-table structure) n i j))
               collect (index-element structure j))))
     (complements-match-model complements))
    ("prime ideals need not be proper"
     (defun prime-ideal-p (structure subset)
       (let ((set (elements-bitset structure subset)) (n (cardinality structure)))
         (and (ideal-p structure subset)
              (dotimes (i n t)
                (dotimes (j n)
                  (when (and (plusp (logand set (%ref (meet-table structure) n i j)))
                             (not (logbitp i set)) (not (logbitp j set)))
                    (return-from prime-ideal-p nil)))))))
     (subsets-match-model ideals-and-filters))
    ("ideals need not be down-closed"
     (defun %down-closed-p (structure set) (declare (ignore structure set)) t)
     (subsets-match-model ideals-and-filters))
    ("congruences checked on join only"
     (defun congruence-p (structure classes)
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
     (let ((real #'homomorphism-p))
       (setf (fdefinition 'homomorphism-p)
             (lambda (source target function &key (mode :strong))
               (declare (ignore mode))
               (funcall real source target function :mode :strong))))
     (homomorphisms-match-model))
    ("isomorphism search compares only the join table"
     (let ((real #'isomorphism))
       (setf (fdefinition 'isomorphism)
             (lambda (source target)
               (let ((s (make-instance (class-of source) :elements (elements-vector source) :index (index-table source)
                                       :test (carrier-test source) :join-table (join-table source)
                                       :meet-table (join-table source)))
                     (u (make-instance (class-of target) :elements (elements-vector target) :index (index-table target)
                                       :test (carrier-test target) :join-table (join-table target)
                                       :meet-table (join-table target))))
                 (funcall real s u)))))
     (isomorphism-by-brute-force morphisms))
    ("maximum antichain takes the vertex cover's side"
     (let ((real #'maximum-antichain))
       (setf (fdefinition 'maximum-antichain)
             (lambda (structure)
               (let ((good (funcall real structure)))
                 (or (remove-if (lambda (x) (member x good :test #'equal)) (elements structure)) good)))))
     (width-and-height-by-brute-force order))
    ("height counts elements, not steps"
     (defun height (structure) (length (longest-chain structure)))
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
     (defun upset-hyperlattice (lattice &key (check t))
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
     (let ((real #'direct-product))
       (setf (fdefinition 'direct-product)
             (lambda (first second &key (check t))
               (let ((p (funcall real first second :check nil)))
                 (setf (slot-value p 'meet-table) (join-table p))
                 (when check (check-axioms p))
                 p))))
     (direct-products-are-componentwise products))
    ("unknown extra axioms are accepted"
     (defun axiom-description (axiom) (car (gethash axiom *axioms* (list "unknown"))))
     (malformed-arguments axioms-api))))

(defun bitset-elements-of (vector set)
  (let ((r '())) (do-bits (i set (nreverse r)) (push (svref vector i) r))))

(defun verdicts (tests &optional (seed 20261216))
  (let ((report (cl-falsify:run (mapcar (lambda (n) (find-symbol (symbol-name n) :hyperlattices-test)) tests)
                                :seed seed :print nil)))
    (mapcar (lambda (r) (list (cl-falsify:result-name r) (cl-falsify:result-verdict r)))
            (cl-falsify:report-results report))))

(let ((*package* (find-package :hyperlattices)) (caught 0))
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
