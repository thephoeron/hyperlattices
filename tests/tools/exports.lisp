;;;; tests/tools/exports.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

;;;; Checks that docs/ documents every exported symbol.  From the
;;;; repository root:
;;;;   sbcl --non-interactive --no-userinit --load tests/tools/exports.lisp
;;;; For each package hyperlattices/NAME, every external symbol must be
;;;; named, in backquotes, on docs/NAME.md: in a heading of its own, or
;;;; (readers and the like) in the section of the class or condition it
;;;; belongs to.  Which of the two each symbol has is counted.  The package
;;;; HYPERLATTICES must export exactly the symbols of those packages.
;;;; Prints each symbol that is missing and exits 1 if any is.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(push (uiop:getcwd) asdf:*central-registry*)
(asdf:load-system "hyperlattices")

(defpackage #:hyperlattices/exports (:use #:cl))
(in-package #:hyperlattices/exports)

(defparameter *packages*
  '("generic-interface" "conditions" "hyperstructure" "finite-hyperstructure"
    "preordered-set" "poset" "generalized-lattice" "multilattice" "superlattice"
    "ordered-superlattice" "hyperlattice" "strong-hyperlattice" "lattice" "m-hyperlattice" "probabilistic-lattice"
    "probabilistic-hyperlattice" "quantum-measure" "ortholattice"
    "quantum-lattice" "orthomodular-hyperlattice" "quantum-hyperlattice"
    "projection-hyperlattice" "root-two" "linear-map" "tensor-train" "flat-basis"))

(defun page-lines (file)
  "The lines of FILE, in lower case."
  (with-open-file (in file :external-format :utf-8)
    (loop for line = (read-line in nil)
          while line
          collect (string-downcase line))))

(defun named-p (symbol lines &key headings-only)
  "True if LINES (only the headings, with HEADINGS-ONLY) name SYMBOL in
backquotes."
  (let ((name (format nil "`~(~A~)`" (symbol-name symbol))))
    (some (lambda (line)
            (and (or (not headings-only)
                     (and (plusp (length line)) (char= (char line 0) #\#)))
                 (search name line)))
          lines)))

(defun externals (package)
  (let ((symbols '()))
    (do-external-symbols (s package) (push s symbols))
    (sort symbols #'string< :key #'symbol-name)))

(let ((missing 0) (all '())
      (every-page (loop for file in (directory (merge-pathnames "docs/*.md" (uiop:getcwd)))
                        append (page-lines file))))
  (let ((unheaded (remove-if (lambda (s) (named-p s every-page :headings-only t))
                             (externals "HYPERLATTICES/GENERIC-INTERFACE"))))
    (format t "~&Generic functions with a heading on some page: ~D~@[; without: ~{~(~A~)~^, ~}~].~%"
            (- (length (externals "HYPERLATTICES/GENERIC-INTERFACE")) (length unheaded)) unheaded)
    (incf missing (length unheaded)))
  (dolist (name *packages*)
    (let* ((package (find-package (format nil "HYPERLATTICES/~:@(~A~)" name)))
           (lines (page-lines (merge-pathnames (format nil "docs/~A.md" name) (uiop:getcwd))))
           (symbols (externals package))
           (undocumented (remove-if (lambda (s) (named-p s lines)) symbols))
           (headed (count-if (lambda (s) (named-p s lines :headings-only t)) symbols)))
      (setf all (append symbols all))
      (format t "~&~A: ~D exported, ~D with a heading, ~D in a section~@[; missing: ~{~(~A~)~^, ~}~].~%"
              name (length symbols) headed (- (length symbols) (length undocumented) headed)
              undocumented)
      (incf missing (length undocumented))))
  (let* ((top (externals "HYPERLATTICES"))
         (extra (set-difference top all))
         (absent (set-difference all top)))
    (format t "~&hyperlattices: ~D exported~@[; not from a component: ~{~(~A~)~^, ~}~]~@[; not re-exported: ~{~(~A~)~^, ~}~].~%"
            (length top) extra absent)
    (incf missing (+ (length extra) (length absent))))
  (format t "~&~:[~D problem~:P~;Every exported symbol is documented~].~%" (zerop missing) missing)
  (uiop:quit (if (zerop missing) 0 1)))
