;;;; tests/generic-interface.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices-test)

;;; The generic interface: every operation is a generic function, the
;;; type packages specialize it on their classes, an argument of a type it
;;; does not apply to signals TYPE-ERROR, and HYPERLATTICES re-exports the
;;; whole public API.

(defsuite generic-interface :parent all
  :documentation "The generic functions, their methods and the packages that export them.")

(defparameter *component-packages*
  '(:hyperlattices/generic-interface :hyperlattices/conditions :hyperlattices/finite-hyperstructure
    :hyperlattices/superlattice :hyperlattices/hyperlattice :hyperlattices/lattice
    :hyperlattices/m-hyperlattice :hyperlattices/probabilistic-hyperlattice
    :hyperlattices/probabilistic-lattice)
  "The packages whose external symbols HYPERLATTICES re-exports.")

(defparameter *plain-signatures*
  '((hyperlattices:make-probabilistic-hyperlattice (hyperlattice probability &key reading check)
     (hyperlattices:hyperlattice))
    (hyperlattices:hyper-valuation-p (hyperlattice probability &key reading)
     (hyperlattices:hyperlattice))
    (hyperlattices:probability-reading (structure)
     (hyperlattices:probabilistic-hyperlattice)))
  "The generic functions written as plain DEFGENERIC forms, with their lambda
lists and the types their leading required arguments must have.")

(defun signatures ()
  "Every generic function with a method on T for the type of its arguments."
  (append hyperlattices/internals:*generic-signatures* *plain-signatures*))

(defun external-symbols (package)
  (let ((symbols '()))
    (do-external-symbols (symbol package symbols) (push symbol symbols))))

(defun sample-of (type)
  "A structure of class TYPE and of no more specific class this file tests."
  (ecase type
    (hyperlattices:finite-hyperstructure (hyperlattices:lashkenari-davvaz-hyperlattice))
    (hyperlattices:hyperlattice (hyperlattices:upset-hyperlattice (hyperlattices:chain-lattice 2)))
    (hyperlattices:lattice (hyperlattices:chain-lattice 2))
    (hyperlattices:probabilistic-hyperlattice
     (hyperlattices:make-probabilistic-hyperlattice
      (hyperlattices:upset-hyperlattice (hyperlattices:chain-lattice 2)) '((0 . 0) (1 . 1))))
    (hyperlattices:probabilistic-lattice (hyperlattices:height-probability (hyperlattices:chain-lattice 2)))))

(defun near-miss (type)
  "An object of the class just above TYPE, or 42 for FINITE-HYPERSTRUCTURE."
  (ecase type
    (hyperlattices:finite-hyperstructure 42)
    (hyperlattices:hyperlattice
     (hyperlattices:make-superlattice '(0 1) (lambda (a b) (list (max a b))) (lambda (a b) (list (min a b)))))
    (hyperlattices:probabilistic-hyperlattice (hyperlattices:lashkenari-davvaz-hyperlattice))
    (hyperlattices:lattice (hyperlattices:lashkenari-davvaz-hyperlattice))
    (hyperlattices:probabilistic-lattice (hyperlattices:chain-lattice 2))))

(defun required-count (lambda-list)
  (or (position-if (lambda (item) (member item lambda-list-keywords)) lambda-list)
      (length lambda-list)))

(deftest every-name-is-generic (:suite generic-interface :claim "Every external symbol of HYPERLATTICES/GENERIC-INTERFACE names a generic function with a method on T")
  (let ((names (external-symbols :hyperlattices/generic-interface)))
    (expect (= (length names) (1+ (length (signatures))))
            "one name for each signature, and DIRECT-PRODUCT")
    (dolist (name names)
      (expect (typep (fdefinition name) 'generic-function) (format nil "~S is a generic function" name))
      (expect (find-method (fdefinition name) '()
                           (let ((signature (assoc name (signatures))))
                             (make-list (if signature (required-count (second signature)) 2)
                                        :initial-element (find-class t)))
                           nil)
              (format nil "~S has a method on T" name)))
    (dolist (signature (signatures))
      (expect (member (first signature) names) (format nil "~S is exported" (first signature))))))

(deftest umbrella-exports-components (:suite generic-interface :claim "HYPERLATTICES exports exactly the external symbols of its component packages, as the same symbols")
  (let ((umbrella (external-symbols :hyperlattices))
        (components (remove-duplicates (loop for package in *component-packages*
                                             append (external-symbols package)))))
    (expect (= (length umbrella) (length components)) "as many symbols")
    (expect (null (set-difference umbrella components)) "nothing more")
    (expect (null (set-difference components umbrella)) "nothing less")
    (expect (null (remove-if-not #'find-package '("HYPERLATTICES/API" "HL/API" "HL-API")))
            "no global nicknames")))

(deftest wrong-types-signal-type-error (:suite generic-interface :claim "A call with an argument of no type the generic function applies to signals TYPE-ERROR naming that argument and type")
  (dolist (signature (signatures))
    (destructuring-bind (name lambda-list expects) signature
      (let ((required (required-count lambda-list)))
        (loop for k below (length expects)
              for type in expects
              do (dolist (bad (remove-duplicates (list 42 (near-miss type))))
                   (let ((arguments (loop for i below required
                                          collect (cond ((< i k) (sample-of (nth i expects)))
                                                        ((= i k) bad)
                                                        (t nil)))))
                     (handler-case (progn (apply name arguments)
                                          (expect nil (format nil "~S with ~S at ~D signals" name bad k)))
                       (type-error (condition)
                         (expect (and (eq (type-error-datum condition) bad)
                                      (eq (type-error-expected-type condition) type))
                                 (format nil "~S names argument ~D and ~S" name k type)))))))))))

(deftest most-specific-methods (:suite generic-interface :claim "Each call runs the method of the most specific class its arguments share")
  (let* ((lattice (hyperlattices:chain-lattice 2))
         (hyperlattice (hyperlattices:lashkenari-davvaz-hyperlattice))
         (superlattice (hyperlattices:make-superlattice '(0 1) (lambda (a b) (list (max a b)))
                                                        (lambda (a b) (list (min a b)))))
         (probabilistic (hyperlattices:height-probability lattice)))
    (flet ((product-class (a b) (class-name (class-of (hyperlattices:direct-product a b)))))
      (expect-equal 'hyperlattices:lattice (product-class lattice lattice))
      (expect-equal 'hyperlattices:lattice (product-class probabilistic lattice)
                    :description "a product of probabilistic lattices is a lattice: its probability is not defined")
      (expect-equal 'hyperlattices:hyperlattice (product-class lattice hyperlattice))
      (expect-equal 'hyperlattices:hyperlattice (product-class hyperlattice lattice))
      (expect-equal 'hyperlattices:superlattice (product-class superlattice lattice))
      (expect-equal 'hyperlattices:superlattice (product-class hyperlattice superlattice)))
    (expect-signals hyperlattices:hyperlattice-error
                    (hyperlattices:direct-product (hyperlattices:make-m-hyperlattice '(0 1) #'<=) lattice))
    (expect-equal '()
                  (set-difference '(:join-single-valued :meet-single-valued)
                                  (hyperlattices/internals:required-axioms probabilistic))
                  :description "REQUIRED-AXIOMS appends the axioms of every class a structure belongs to")
    (let ((m (hyperlattices:make-m-hyperlattice '(a b c) (lambda (x y) (or (eq x y) (eq x 'a) (eq y 'c))))))
      (expect (and (hyperlattices:leq m 'a 'b) (hyperlattices:leq m 'b 'c) (not (hyperlattices:leq m 'b 'a)))
              "LEQ on an M-HYPERLATTICE reads its preorder"))))

(deftest define-generic-expansion (:suite generic-interface :claim "DEFINE-GENERIC checks only the leading required arguments it is given types for")
  (let ((expansion (macroexpand-1 '(hyperlattices/generic-interface::define-generic example
                                    (first second &optional (third 3 third-p) &key ((:fourth fourth)) fifth)
                                    (integer)
                                    "An example."))))
    (expect (eq 'progn (first expansion)))
    (let* ((method (find 'defmethod (rest expansion) :key (lambda (form) (and (consp form) (first form)))))
           (checks (remove-if-not (lambda (form) (and (consp form) (eq (first form) 'unless))) method)))
      (expect (= 1 (length checks)) "one check, for the one type given")
      (expect-equal '(declare (ignorable first second third third-p fourth fifth)) (fourth method)
                    :description "every variable of the lambda list, without the keywords"))))
