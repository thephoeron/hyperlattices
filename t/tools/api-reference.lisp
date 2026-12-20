;;;; t/tools/api-reference.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

;;;; Writes docs/api.md from the docstrings of every exported symbol of
;;;; HYPERLATTICES and HYPERLATTICES/PROBABILITY.  From the
;;;; repository root:
;;;;   sbcl --non-interactive --no-userinit --load t/tools/api-reference.lisp

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(push (uiop:getcwd) asdf:*central-registry*)
(asdf:load-system "hyperlattices/probability")
(require :sb-introspect)

(defparameter *sections*
  '(("Conditions" hyperlattices:hyperlattice-error hyperlattices:axiom-violation
     hyperlattices:axiom-violation-axiom hyperlattices:axiom-violation-witnesses
     hyperlattices:axiom-violation-structure hyperlattices:not-an-element
     hyperlattices:not-an-element-object hyperlattices:not-single-valued)
    ("Classes" hyperlattices:finite-hyperstructure hyperlattices:superlattice
     hyperlattices:hyperlattice hyperlattices:lattice hyperlattices:m-hyperlattice)
    ("Constructors" hyperlattices:make-lattice hyperlattices:make-hyperlattice
     hyperlattices:make-superlattice hyperlattices:make-m-hyperlattice
     hyperlattices:lattice-from-order hyperlattices:upset-hyperlattice
     hyperlattices:direct-product hyperlattices:operation-from-table)
    ("Carrier" hyperlattices:elements hyperlattices:cardinality hyperlattices:element-p)
    ("Operations" hyperlattices:join-set hyperlattices:meet-set hyperlattices:join
     hyperlattices:meet hyperlattices:join-sets hyperlattices:meet-sets)
    ("Axioms" hyperlattices:structure-axioms hyperlattices:axiom-description
     hyperlattices:axiom-violations hyperlattices:valid-p hyperlattices:check-axioms
     hyperlattices:strong-p hyperlattices:konstantinidou-mittas-p)
    ("Order" hyperlattices:leq hyperlattices:lt hyperlattices:join-leq hyperlattices:covers
     hyperlattices:bottom hyperlattices:top hyperlattices:bounded-p
     hyperlattices:principal-ideal hyperlattices:principal-filter
     hyperlattices:longest-chain hyperlattices:height hyperlattices:maximum-antichain
     hyperlattices:width)
    ("Properties" hyperlattices:complements hyperlattices:complemented-p
     hyperlattices:distributive-p hyperlattices:s-distributive-p
     hyperlattices:subhyperlattice-p hyperlattices:ideal-p hyperlattices:filter-p
     hyperlattices:prime-ideal-p hyperlattices:congruence-p)
    ("Morphisms" hyperlattices:homomorphism-p hyperlattices:isomorphism hyperlattices:isomorphic-p)
    ("Display" hyperlattices:print-tables)
    ("Examples" hyperlattices:chain-lattice hyperlattices:boolean-lattice
     hyperlattices:diamond-lattice hyperlattices:pentagon-lattice
     hyperlattices:lashkenari-davvaz-hyperlattice)))

(defparameter *probability-sections*
  '(("Lattice properties" hyperlattices/probability:modular-p hyperlattices/probability:boolean-p
     hyperlattices/probability:uniquely-complemented-p hyperlattices/probability:pseudocomplement
     hyperlattices/probability:pseudocomplemented-p hyperlattices/probability:heyting-implication
     hyperlattices/probability:heyting-p hyperlattices/probability:regular-p
     hyperlattices/probability:regular-elements hyperlattices/probability:refutation-join
     hyperlattices/probability:refutation-lattice hyperlattices/probability:stone-p)
    ("Probabilistic lattices" hyperlattices/probability:probabilistic-lattice
     hyperlattices/probability:make-probabilistic-lattice hyperlattices/probability:probability
     hyperlattices/probability:probabilities hyperlattices/probability:probability-valuation-p
     hyperlattices/probability:height-probability hyperlattices/probability:l-probabilistic-p)))

;; Every external symbol of each package must appear in exactly one of its sections.
(loop for (package sections) in (list (list :hyperlattices *sections*)
                                      (list :hyperlattices/probability *probability-sections*))
      do (let ((listed (loop for s in sections append (rest s)))
               (external '()))
           (do-external-symbols (s package) (push s external))
           (assert (null (set-exclusive-or listed external))
                   () "Sections and exports of ~A differ: ~S" package (set-exclusive-or listed external))))

(defun lambda-list (symbol)
  #+sbcl (sb-introspect:function-lambda-list symbol)
  #-sbcl :unknown)

(defun kind (symbol)
  (cond ((find-class symbol nil)
         (if (subtypep symbol 'condition) "condition" "class"))
        ((fboundp symbol) "function")))

(defun documentation-of (symbol)
  (or (if (find-class symbol nil)
          (documentation symbol 'type)
          (documentation symbol 'function))
      ;; Condition slot readers have no docstring of their own.
      (let* ((name (symbol-name symbol))
             (cut (search "-" name :from-end t)))
        (format nil "Returns the ~(~A~) recorded in a condition of type ~(~A~)."
                (subseq name (1+ cut)) (subseq name 0 cut)))))


(with-open-file (out "docs/api.md" :direction :output :if-exists :supersede)
  (format out "# HYPERLATTICES API reference~%~%")
  (format out "Generated from the docstrings of version ~A by `t/tools/api-reference.lisp`.~%"
          (asdf:component-version (asdf:find-system "hyperlattices")))
  (format out "Every exported symbol of the packages `HYPERLATTICES` and~%")
  (format out "`HYPERLATTICES/PROBABILITY` is listed once.~%")
  (dolist (section (append *sections* (list :probability) *probability-sections*))
    (if (eq section :probability)
        (format out "~%## HYPERLATTICES/PROBABILITY~%~%The system `hyperlattices/probability`, loaded with~%~
                     `(ql:quickload \"hyperlattices/probability\")`, adds these symbols in~%~
                     its own package.~%")
        (progn
          (format out "~%## ~A~%" (first section))
          (dolist (symbol (rest section))
            (let ((kind (kind symbol)))
              (format out "~%### `~(~A~)`~%~%" symbol)
              (if (equal kind "function")
                  (format out "*Function:* `(~(~A~)~{ ~(~A~)~})`~%~%" symbol (lambda-list symbol))
                  (format out "*~@(~A~)*~@[, a subclass of ~{`~(~A~)`~^, ~}~]~%~%" kind
                          (remove-if (lambda (c) (member c '(standard-object error condition)))
                                     (mapcar #'class-name (sb-mop:class-direct-superclasses (find-class symbol))))))
              (format out "~A~%" (documentation-of symbol))))))))
(uiop:quit 0)
