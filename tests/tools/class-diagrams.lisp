;;;; tests/tools/class-diagrams.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

;;;; Writes the Hasse diagrams of the classes in docs/assets/images/hasse/ as
;;;; SVG.  From the repository root:
;;;;   sbcl --non-interactive --no-userinit --load tests/tools/class-diagrams.lisp
;;;;
;;;; The exported classes, ordered by SUBTYPEP, are a poset of the library, and
;;;; the lines are its covers.  Only the places of the boxes are chosen by hand.
;;;; Stops with an error when a type has no place, when it stands no lower than one
;;;; above it, or when a line crosses a box.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(push (uiop:getcwd) asdf:*central-registry*)
(asdf:load-system "hyperlattices")

(defpackage #:hyperlattices/class-diagrams (:use #:common-lisp #:hyperlattices))
(in-package #:hyperlattices/class-diagrams)

(defparameter *general-places*
  '((preordered-set 330 0)
    (hyperstructure 130 1) (poset 480 1)
    (superlattice 260 2) (generalized-lattice 620 2)
    (m-hyperlattice 90 3) (hyperlattice 265 3) (ordered-superlattice 440 3)
    (strong-hyperlattice 350 4) (multilattice 640 4)
    (lattice 350 5))
  "Name, x and row of the types from preordered sets to lattices.")

(defparameter *places*
  '((preordered-set 590 0)
    (hyperstructure 720 1) (poset 620 1)
    (superlattice 810 2) (generalized-lattice 620 2)
    (hyperlattice 835 3) (m-hyperlattice 495 3) (ordered-superlattice 675 3)
    (multilattice 525 4) (quantum-measure-hyperlattice 895 4) (strong-hyperlattice 675 4)
    (strong-quantum-measure-hyperlattice 895 5) (lattice 410 5)
    (decoherence-hyperlattice 1135 5) (probabilistic-hyperlattice 645 5)
    (projection-structure 145 5)
    (strong-decoherence-hyperlattice 1060 6) (quantum-measure-lattice 835 6) (ortholattice 480 6)
    (probabilistic-lattice 630 6) (orthomodular-hyperlattice 315 6)
    (decoherence-lattice 835 7) (quantum-hyperlattice 540 7) (orthomodular-lattice 365 7)
    (quantum-lattice 465 8) (decoherence-quantum-hyperlattice 665 8) (projection-lattice 315 8)
    (projection-hyperlattice 135 8)
    (decoherence-quantum-lattice 465 9) (projection-quantum-hyperlattice 160 9)
    (root-two-quantum-hyperlattice 700 9) (projection-quantum-lattice 280 10)
    (root-two-quantum-lattice 430 11))
  "Name, x and row of every type with a place in the hierarchy.")

(defun exported-types ()
  "The name of every exported class at or below PREORDERED-SET or HYPERSTRUCTURE."
  (loop for name being the external-symbols of :hyperlattices
        when (and (find-class name nil)
                  (or (subtypep name 'preordered-set) (subtypep name 'hyperstructure)))
          collect name))

(defun box-width (name)
  "The width of the box of the type NAME."
  (+ 14 (* 7 (length (symbol-name name)))))

(defun crosses-p (lower upper other places)
  "True when the line from LOWER up to UPPER meets the box of OTHER, which stands on
a row between theirs."
  (destructuring-bind ((x1 row1) (x2 row2) (x row))
      (mapcar (lambda (name) (rest (assoc name places))) (list lower upper other))
    (and (< row2 row row1)
         (loop for edge in '(-13 13)
               for at = (+ x2 (* (- x1 x2) (/ (+ (* 62 (- row row2)) edge -11)
                                              (- (* 62 (- row1 row2)) 22))))
               minimize (- at x) into left
               maximize (- at x) into right
               finally (return (and (< left (/ (box-width other) 2))
                                    (< (- (/ (box-width other) 2)) right)))))))

(defun check-places (order places)
  "Signal an error unless PLACES puts every element of the poset ORDER, each one
below those that cover it, and no line crosses a box."
  (dolist (name (elements order))
    (unless (assoc name places)
      (error "~A has no place." name)))
  (loop for (lower . upper) in (covers order)
        unless (> (third (assoc lower places)) (third (assoc upper places)))
          do (error "~A stands no lower than ~A." lower upper)
        do (dolist (other (elements order))
             (when (crosses-p lower upper other places)
               (error "The line from ~A to ~A crosses ~A." lower upper other)))))

(defun write-class-svg (places title path)
  "Write the Hasse diagram of the types in PLACES to PATH, the more general ones
higher. TITLE is for screen readers."
  (let ((order (make-poset (mapcar #'first places)
                           (lambda (a b) (values (subtypep a b)))))
        (width (+ 20 (loop for (name x) in places
                           maximize (+ x (floor (box-width name) 2)))))
        (height (+ 50 (* 62 (loop for (nil nil row) in places maximize row)))))
    (check-places order places)
    (flet ((x-of (name) (second (assoc name places)))
           (y-of (name) (+ 25 (* 62 (third (assoc name places))))))
      (with-open-file (out path :direction :output :if-exists :supersede
                                :external-format :utf-8)
        (format out "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"~D\" height=\"~D\" viewBox=\"0 0 ~2:*~D ~D\" role=\"img\" font-family=\"ui-monospace, Menlo, Consolas, monospace\" font-size=\"11.5\">~%<title>~A</title>~%"
                width height title)
        (format out "<rect width=\"100%\" height=\"100%\" fill=\"white\"/>~%")
        (loop for (lower . upper) in (covers order)
              do (format out "<line x1=\"~D\" y1=\"~D\" x2=\"~D\" y2=\"~D\" stroke=\"#8a8f98\" stroke-width=\"1.3\"/>~%"
                         (x-of lower) (- (y-of lower) 11) (x-of upper) (+ (y-of upper) 11)))
        (dolist (name (elements order))
          (format out "<rect x=\"~,1F\" y=\"~D\" width=\"~D\" height=\"22\" rx=\"4\" fill=\"white\" stroke=\"#333\"/>~%"
                  (- (x-of name) (/ (box-width name) 2.0)) (- (y-of name) 11) (box-width name))
          (format out "<text x=\"~D\" y=\"~D\" text-anchor=\"middle\">~(~A~)</text>~%"
                  (x-of name) (+ (y-of name) 4) name))
        (format out "</svg>~%"))))
  path)

(let ((directory (merge-pathnames "docs/assets/images/hasse/" (uiop:getcwd)))
      (missing (set-difference (exported-types) (mapcar #'first *places*))))
  (when missing
    (format t "~&No place for ~{~(~A~)~^, ~}.~%" missing)
    (uiop:quit 1))
  (format t "~&~D types.~%" (length *places*))
  (loop for (name places title)
          in (list (list "types-to-lattices" *general-places*
                         "Hasse diagram of the types from preordered sets and hyperstructures down to lattices")
                   (list "types" *places*
                         "Hasse diagram of every type of the library, the more general ones higher"))
        do (format t "~&wrote ~A~%"
                   (write-class-svg places title
                                    (merge-pathnames (format nil "~A.svg" name) directory)))))
(uiop:quit 0)
