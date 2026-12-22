;;;; tests/tools/hasse-diagrams.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

;;;; Writes the Hasse diagrams in docs/assets/images/hasse/ as SVG, drawn from
;;;; the library's own covering relation.  From the repository root:
;;;;   sbcl --non-interactive --no-userinit --load tests/tools/hasse-diagrams.lisp
;;;;
;;;; Each element sits on the row of its height (the length of a longest
;;;; chain from the zero up to it), so the rows are exact even for lattices
;;;; that are not graded.  Within a row, elements are ordered by the mean
;;;; position of the elements they cover, which keeps crossings down on
;;;; small lattices; it does not minimize them in general.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(push (uiop:getcwd) asdf:*central-registry*)
(asdf:load-system "hyperlattices")

(defpackage #:hyperlattices/hasse-diagrams (:use #:common-lisp #:hyperlattices))
(in-package #:hyperlattices/hasse-diagrams)

(defun heights (lattice)
  "Hash table from each element to the length of a longest chain from the
zero up to it."
  (let ((height (make-hash-table :test 'equal)))
    (flet ((ideal (x) (remove-if-not (lambda (y) (leq lattice y x)) (elements lattice))))
      (dolist (x (sort (elements lattice) #'< :key (lambda (x) (length (ideal x)))) height)
        (setf (gethash x height)
              (loop for y in (ideal x)
                    unless (equal x y) maximize (1+ (gethash y height))))))))

(defun escape (text)
  "TEXT with &, < and > as character references."
  (with-output-to-string (out)
    (loop for char across text
          do (case char
               (#\& (write-string "&amp;" out))
               (#\< (write-string "&lt;" out))
               (#\> (write-string "&gt;" out))
               (t (write-char char out))))))

(defun write-hasse-svg (lattice label title path &key note mark)
  "Write the Hasse diagram of LATTICE to PATH. LABEL maps an element to its
text; TITLE is the SVG's title, for screen readers. NOTE, when given, maps an
element to a short text written to the right of its node, such as its
probability. MARK, when given, maps an element to the color that fills its
node, or to NIL for white."
  (let* ((height (heights lattice))
         (top (loop for h being the hash-values of height maximize h))
         (rows (loop for r from 0 to top
                     collect (remove-if-not (lambda (x) (= r (gethash x height)))
                                            (elements lattice))))
         (width (+ (max 160 (* 70 (reduce #'max rows :key #'length))) (if note 40 0)))
         (depth (+ 60 (* 80 top)))
         (covers (covers lattice))
         (position (make-hash-table :test 'equal)))
    (flet ((place (row)
             (loop with k = (length row)
                   for x in row
                   for i from 0
                   do (setf (gethash x position)
                            (cons (* (- width (if note 40 0)) (/ (+ i 1/2) k))
                                  (- depth 30 (* 80 (gethash x height))))))))
      (place (first rows))
      (dolist (row (rest rows))
        (place (stable-sort (copy-list row) #'<
                            :key (lambda (x)
                                   (let ((below (loop for (a . b) in covers
                                                      when (equal b x)
                                                        collect (car (gethash a position)))))
                                     (/ (reduce #'+ below) (length below))))))))
    (with-open-file (out path :direction :output :if-exists :supersede
                              :external-format :utf-8)
      (format out "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"~D\" height=\"~D\" viewBox=\"0 0 ~D ~D\" role=\"img\">~%"
              width depth width depth)
      (format out "<title>~A</title>~%" (escape title))
      (format out "<rect width=\"100%\" height=\"100%\" fill=\"white\"/>~%")
      (loop for (a . b) in covers
            do (destructuring-bind ((x1 . y1) (x2 . y2)) (list (gethash a position) (gethash b position))
                 (format out "<line x1=\"~,1F\" y1=\"~,1F\" x2=\"~,1F\" y2=\"~,1F\" stroke=\"#333\" stroke-width=\"1.5\"/>~%"
                         x1 y1 x2 y2)))
      (dolist (x (elements lattice))
        (destructuring-bind (cx . cy) (gethash x position)
          (format out "<circle cx=\"~,1F\" cy=\"~,1F\" r=\"15\" fill=\"~A\" stroke=\"#333\" stroke-width=\"1.5\"/>~%"
                  cx cy (or (and mark (funcall mark x)) "white"))
          (format out "<text x=\"~,1F\" y=\"~,1F\" font-family=\"Helvetica, Arial, sans-serif\" font-size=\"13\" text-anchor=\"middle\">~A</text>~%"
                  cx (+ cy 4.5) (escape (funcall label x)))
          (when note
            (format out "<text x=\"~,1F\" y=\"~,1F\" font-family=\"Helvetica, Arial, sans-serif\" font-size=\"12\" fill=\"#555\">~A</text>~%"
                    (+ cx 19) (+ cy 4.5) (escape (funcall note x))))))
      (format out "</svg>~%"))
    path))

(defun keyword-label (x)
  (case x (:bottom "0") (:top "1") (t (string-downcase (symbol-name x)))))

(defun pair-label (x)
  "An element (a . b) of a direct product, as a,b."
  (format nil "~A,~A" (car x) (cdr x)))

(defun pasted-label (x)
  "An element of a PASTED-LATTICE or a HORIZONTAL-LATTICE: a prime marks the
orthocomplement of an atom."
  (cond ((integerp x) (format nil "~:[~D~;~D'~]" (minusp x) (abs x)))
        ((consp x) (format nil "~A'" (keyword-label (second x))))
        (t (keyword-label x))))

(defun outcome-label (x)
  "An element of MO2, with a and a' for the outcomes of the first measurement
and b and b' for those of the second."
  (case x (1 "a") (-1 "a'") (2 "b") (-2 "b'") (t (keyword-label x))))

(defun member-mark (elements)
  "A function that marks ELEMENTS, for the MARK of WRITE-HASSE-SVG."
  (lambda (x) (and (member x elements :test #'equal) "#bcd9f5")))

(defun merged-mark (x)
  "The color of the elements of O6 that no state tells apart: one for a and b,
another for b' and a'."
  (cond ((member x '(:a :b)) "#bcd9f5")
        ((consp x) "#f8d9a8")
        (t nil)))

(defun subset-label (x)
  "A subset of atoms a, b, c, ... given as a bit mask, or 0 for the empty set."
  (if (zerop x)
      "0"
      (coerce (loop for i below (integer-length x)
                    when (logbitp i x) collect (code-char (+ (char-code #\a) i)))
              'string)))

(defparameter *history-amplitudes*
  '((3/10 3/10) (2/5 2/5) (3/10 -3/10) (-2/5 2/5))
  "The vectors B A psi of the four histories of a qubit, for
psi = 3/5 |0> + 4/5 |1>: |0> or |1> at the first time, then |+> or |->.")

(defun history-measure (set)
  "The quantum measure of SET, a bit mask over the four histories: the
squared norm of the sum of their vectors B A psi."
  (let ((sum (list 0 0)))
    (loop for vector in *history-amplitudes*
          for k from 0
          when (logbitp k set)
            do (setf sum (mapcar #'+ sum vector)))
    (+ (expt (first sum) 2) (expt (second sum) 2))))

(defparameter *qubit*
  (flet ((matrix (&rest rows) (make-array '(2 2) :initial-contents rows)))
    (born-lattice (horizontal-lattice 2)
                  (list (cons 1 (matrix '(1 0) '(0 0)))
                        (cons -1 (matrix '(0 0) '(0 1)))
                        (cons 2 (matrix '(1/2 1/2) '(1/2 1/2)))
                        (cons -2 (matrix '(1/2 -1/2) '(-1/2 1/2))))
                  (matrix '(9/25 #C(0 -12/25)) '(#C(0 12/25) 16/25))))
  "The qubit 3/5 |0> + 4i/5 |1> measured along z, block 1, and x, block 2.")

(defparameter *hexagon*
  (lattice-from-order '(:bottom :a (:not :b) :b (:not :a) :top)
                      (lambda (x y)
                        (or (equal x y) (eq x :bottom) (eq y :top)
                            (and (eq x :a) (eq y :b))
                            (and (equal x '(:not :b)) (equal y '(:not :a))))))
  "The hexagon O6.")

(defparameter *crown*
  (make-multilattice '(0 a b c d 1)
                     (lambda (x y)
                       (or (eql x y) (eql x 0) (eql y 1)
                           (and (member x '(a b)) (member y '(c d)) t))))
  "The poset with a and b both below c and d, between a zero and a unit.")

(defparameter *superpositions*
  (superposition-hyperlattice
   (make-quantum-lattice (horizontal-lattice 2)
                         '((:bottom . 0) (1 . 9/10) (-1 . 1/10) (2 . 1/2) (-2 . 1/2) (:top . 1))))
  "The superposition join on MO2, with the Born probabilities of the qubit with
Bloch vector (0, 3/5, 4/5) along z and x.")

(defparameter *qubit-names* '("0" "|0>" "|1>" "|+>" "|->" "|+i>" "|-i>" "1")
  "The projections of a qubit in *QUBIT-PROJECTIONS*, by position.")

(defparameter *qubit-projections*
  (let* ((h (make-projection-hyperlattice 2))
         (index (make-projection-index h)))
    (store-element index (bottom h))
    (dolist (vector '((1 0) (0 1) (1 1) (1 -1) (1 #C(0 1)) (1 #C(0 -1))))
      (store-element index (projection-onto h (list vector))))
    (store-element index (top h))
    index)
  "An index of the projections of a qubit along three axes.")

(defparameter *qubit-state*
  (make-projection-quantum-hyperlattice (index-structure *qubit-projections*) '((1 3 #C(0 4))))
  "The pure state 3/5 |0> + 4i/5 |1>.")

(defparameter *hadamard* (make-linear-map 2 (list (list (cons 0 #2A((1 1) (1 -1))))))
  "The Hadamard matrix without its root.")

(defun stored-image (index map x)
  "The position in INDEX of the image of the element at X under MAP."
  (stored-position index (transform map (stored-element index x))))

(defun stored-join (index a b)
  "The positions in INDEX of the elements of the join of those at A and B."
  (remove-if-not (lambda (z)
                   (in-join-p (index-structure index) (stored-element index z)
                              (stored-element index a) (stored-element index b)))
                 (elements index)))

(defparameter *pair-names* '("0" "00" "11" "P+" "P-" "01" "10" "E" "A0" "1")
  "The events in *PAIR-PROJECTIONS*, by position. P+ and P- are the Bell events
|00> + |11> and |00> - |11>, E says that both bits are equal, and A0 that the first
is 0.")

(defparameter *pair-projections*
  (let* ((qubit (make-projection-hyperlattice 2))
         (h (tensor-product qubit qubit))
         (index (make-projection-index h))
         (zero (projection-onto qubit '((1 0)))))
    (store-element index (bottom h))
    (dolist (vector '((1 0 0 0) (0 0 0 1) (1 0 0 1) (1 0 0 -1) (0 1 0 0) (0 0 1 0)))
      (store-element index (projection-onto h (list vector))))
    (store-element index (projection-onto h '((1 0 0 0) (0 0 0 1))))
    (store-element index (tensor-product zero (top qubit)))
    (store-element index (top h))
    index)
  "An index of some events of two qubits.")

(defparameter *pair-state*
  (make-projection-quantum-hyperlattice (index-structure *pair-projections*) '((1 1 0 0 1)))
  "The Bell state (|00> + |11>)/sqrt 2.")

(let ((directory (merge-pathnames "docs/assets/images/hasse/" (uiop:getcwd))))
  (ensure-directories-exist directory)
  (loop for (name lattice label title . options)
          in (list (list "n5" (pentagon-lattice) #'keyword-label
                         "Hasse diagram of the pentagon lattice N5")
                   (list "m3" (diamond-lattice) #'keyword-label
                         "Hasse diagram of the diamond lattice M3")
                   (list "b3" (boolean-lattice 3) #'subset-label
                         "Hasse diagram of the Boolean lattice of subsets of {a, b, c}")
                   (list "m3-probability" (diamond-lattice) #'keyword-label
                         "Hasse diagram of M3 with the probability of each element"
                         :note (let ((p (height-probability (diamond-lattice))))
                                 (lambda (x) (princ-to-string (probability p x)))))
                   (list "c2xc3" (direct-product (chain-lattice 2) (chain-lattice 3)) #'pair-label
                         "Hasse diagram of the direct product of the chains 0 < 1 and 0 < 1 < 2")
                   (list "n5-refutation" (refutation-lattice (pentagon-lattice)) #'keyword-label
                         "Hasse diagram of the refutation lattice of N5")
                   (list "b2-upset-probability" (upset-hyperlattice (boolean-lattice 2)) #'subset-label
                         "Hasse diagram of the upset hyperlattice of the subsets of {a, b}, ordered by its meet, with the probability of each element"
                         :note (let ((p (make-probabilistic-hyperlattice
                                         (upset-hyperlattice (boolean-lattice 2))
                                         '((0 . 0) (1 . 1/3) (2 . 2/3) (3 . 1)))))
                                 (lambda (x) (princ-to-string (probability p x)))))
                   (list "b2-quantum-measure" (boolean-lattice 2) #'subset-label
                         "Hasse diagram of the subsets of {a, b} with a quantum measure that is not monotone: a measures 4, b and the whole 1"
                         :note (let ((q (make-quantum-measure-hyperlattice
                                         (boolean-lattice 2) '((0 . 0) (1 . 4) (2 . 1) (3 . 1)))))
                                 (lambda (x) (princ-to-string (quantum-measure q x)))))
                   (list "b4-histories" (boolean-lattice 4) #'subset-label
                         "Hasse diagram of the sets of four two-time histories of a qubit, a = |0>|+>, b = |1>|+>, c = |0>|->, d = |1>|->, with the quantum measure of 3/5 |0> + 4/5 |1>"
                         :note (let ((q (make-quantum-measure-hyperlattice
                                         (boolean-lattice 4) #'history-measure)))
                                 (lambda (x) (princ-to-string (quantum-measure q x)))))
                   (list "crown" *crown* (lambda (x) (format nil "~(~A~)" x))
                         "Hasse diagram of the poset with a and b both below c and d, between a zero and a unit")
                   (list "crown-join" *crown* (lambda (x) (format nil "~(~A~)" x))
                         "Hasse diagram of the poset with a and b both below c and d, between a zero and a unit, with the minimal upper bounds of a and b marked: c and d"
                         :mark (member-mark (join-set *crown* 'a 'b)))
                   (list "mo2" (horizontal-lattice 2) #'pasted-label
                         "Hasse diagram of MO2: 0, the atoms 1, 1', 2 and 2', and the unit")
                   (list "mo2-qubit" (horizontal-lattice 2) #'pasted-label
                         "Hasse diagram of MO2 with the Born probabilities of the qubit 3/5 |0> + 4i/5 |1>: 9/25 and 16/25 along z, 1/2 and 1/2 along x"
                         :note (lambda (x) (princ-to-string (probability *qubit* x))))
                   (list "o6" *hexagon* #'pasted-label
                         "Hasse diagram of the hexagon O6: 0 < a < b < 1 beside 0 < b' < a' < 1")
                   (list "two-blocks" (pasted-lattice '((:a :b :c) (:c :d :e))) #'pasted-label
                         "Hasse diagram of the pasting of the blocks {a, b, c} and {c, d, e}, with five atoms and their orthocomplements")
                   (list "mo2-superposition-join" *superpositions* #'outcome-label
                         "Hasse diagram of MO2 with the superposition join of a and a' marked: the unit, b and b'"
                         :mark (member-mark (join-set *superpositions* 1 -1)))
                   (list "mo2-upset-join" (upset-hyperlattice (horizontal-lattice 2)) #'outcome-label
                         "Hasse diagram of MO2 with the upset join of a and 0 marked: a and the unit"
                         :mark (member-mark (join-set (upset-hyperlattice (horizontal-lattice 2))
                                                      1 :bottom)))
                   (list "mo2-superposition-qubit" *superpositions* #'outcome-label
                         "Hasse diagram of MO2 with the superposition join of a and a' marked and the probabilities of a qubit: 9/10 and 1/10 for a and a', 1/2 for b and b'"
                         :mark (member-mark (join-set *superpositions* 1 -1))
                         :note (lambda (x) (princ-to-string (probability *superpositions* x))))
                   (list "o6-merged" *hexagon* #'pasted-label
                         "Hasse diagram of the hexagon O6 with the elements that no state tells apart marked alike: a and b, and b' and a'"
                         :mark #'merged-mark)
                   (list "qubit-projections" *qubit-projections*
                         (lambda (x) (nth x *qubit-names*))
                         "Hasse diagram of the projections of a qubit along three axes, with those in the join of |0> and |1> marked: |+>, |->, |+i>, |-i> and 1"
                         :mark (member-mark (stored-join *qubit-projections* 1 2)))
                   (list "qubit-state" *qubit-projections*
                         (lambda (x) (nth x *qubit-names*))
                         "Hasse diagram of the projections of a qubit along three axes with their probabilities in the state 3/5 |0> + 4i/5 |1>: 9/25 and 16/25 along z, 1/2 and 1/2 along x, 49/50 and 1/50 along y"
                         :note (lambda (x)
                                 (princ-to-string
                                  (probability *qubit-state* (stored-element *qubit-projections* x)))))
                   (list "qubit-hadamard" *qubit-projections*
                         (lambda (x) (nth x *qubit-names*))
                         "Hasse diagram of the projections of a qubit along three axes, each with its image under Hadamard beside it: |0> and |+> change places, so do |1> and |->, and |+i> and |-i>, while 0 and 1 stay"
                         :note (lambda (x)
                                 (nth (stored-image *qubit-projections* *hadamard* x) *qubit-names*)))
                   (list "two-qubits" *pair-projections*
                         (lambda (x) (nth x *pair-names*))
                         "Hasse diagram of events of two qubits with their probabilities in the Bell state (|00> + |11>)/sqrt 2, with those in the join of |00> and |11> marked: the Bell events P+ and P- and the event E that both bits are equal"
                         :mark (member-mark (stored-join *pair-projections* 1 2))
                         :note (lambda (x)
                                 (princ-to-string
                                  (probability *pair-state* (stored-element *pair-projections* x))))))
        do (format t "~&wrote ~A~%"
                   (apply #'write-hasse-svg lattice label title
                          (merge-pathnames (format nil "~A.svg" name) directory)
                          options))))
(uiop:quit 0)
