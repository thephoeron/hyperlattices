;;;; tests/tools/join-readings.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

;;;; The search that ROADMAP.md asks for at the end of milestone 1.4.0, about
;;;; milestone 1.5.0: on small orthomodular hyperlattices, can a decoherence
;;;; functional D tell apart two elements of one join of orthogonal
;;;; elements?  From the repository root:
;;;;   sbcl --non-interactive --no-userinit --load tests/tools/join-readings.lisp
;;;;
;;;; An orthomodular hyperlattice here is an orthomodular lattice L, which
;;;; gives the meet and the orthocomplement, with a hyperjoin v that makes a
;;;; join hyperlattice with that meet, such that x <= y implies that y is in
;;;; x v (x' ^ y).  The tool looks at two collections:
;;;;
;;;;   1. for L of 2 and 4 elements every such hyperjoin, and for MO2 and MO3
;;;;      every one that all the automorphisms of L preserve;
;;;;   2. for every L of 2 to 12 elements, the hyperjoins
;;;;      x v y = { x u y u k : k in K }, with u the join of L, for K = {0},
;;;;      which is L itself, K = {0, 1}, and K = L, the upset hyperlattice.
;;;;      They are associative because K is closed under u.
;;;;
;;;; A positive semidefinite D is a Gram matrix, D(x, y) = <f(y), f(x)> for
;;;; some map f into a complex inner product space.  D is additive in each
;;;; argument exactly when f is additive, D(x, y) = 0 says that f(x) and
;;;; f(y) are orthogonal, and D tells x and y apart, D(x, z) /= D(y, z) for
;;;; some z, exactly when f(x) /= f(y).  So the question is about f, and only
;;;; the joins of orthogonal elements matter to it.  Three readings of
;;;; "f(x v y) = f(x) + f(y)" for a join that is a set:
;;;;
;;;;   every    it holds at every element of the join (1.3.0's reading); then
;;;;            f is constant on the join, so only whether a D exists is asked;
;;;;   least    it holds at the least element of the join in the order of L,
;;;;            and the join must have one;
;;;;   lattice  it holds at x u y.  For orthogonal x and y that element is in
;;;;            x v y by the orthomodular condition, with x <= x u y and
;;;;            x' ^ (x u y) = y, so this reading is always defined.
;;;;
;;;; Under each reading f(x) + f(x') = f(1) is asked too, so that the two
;;;; outcomes of a measurement have total probability 1: the join of x and x'
;;;; holds 1, but its least element may be another.
;;;;
;;;; A map f into the rationals, with f(x) f(y) = 0 on orthogonal pairs, is
;;;; found or excluded exactly, by linear algebra on each way of choosing
;;;; which factors are 0.  Finding one shows that a D exists.  Finding none
;;;; does not settle it by itself, since f may need more dimensions; but when
;;;; the additive equations alone force f(1) = 0, or f(u) = f(v), that holds in
;;;; every dimension.  The tables mark a verdict that is not settled so.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(push (uiop:getcwd) asdf:*central-registry*)
(ql:quickload "hyperlattices/test" :silent t)

(defpackage #:hyperlattices/join-readings
  (:use #:common-lisp #:hyperlattices/ortholattice-test)
  (:import-from #:hyperlattices/probabilistic-lattice-test
                #:iota #:model-n #:model-leq #:model-join #:model-meet)
  (:import-from #:hyperlattices #:make-hyperlattice #:valid-p))

(in-package #:hyperlattices/join-readings)

;;; Symmetries of an ortholattice model

(defun automorphisms (m)
  "Every map of the elements of the model M that keeps its order and its
orthocomplement, as vectors, the identity first."
  (let* ((n (model-n m))
         (image (make-array n))
         (found '()))
    (labels ((order-kept-p ()
               (loop for x below n
                     always (loop for y below n
                                  always (eq (not (model-leq m x y))
                                             (not (model-leq m (svref image x) (svref image y)))))))
             (extend (i used)
               (if (= i n)
                   (when (order-kept-p) (push (copy-seq image) found))
                   (dotimes (v n)
                     (unless (logbitp v used)
                       (setf (svref image i) v
                             (svref image (1+ i)) (model-perp v))
                       (extend (+ i 2) (logior used (ash 1 v) (ash 1 (model-perp v)))))))))
      (extend 0 0))
    (nreverse found)))

(defun image-of (map set)
  "The bit mask of the images under MAP of the elements of the bit mask SET."
  (loop for i below (length map)
        when (logbitp i set) sum (ash 1 (svref map i))))

(defun orthogonal-orbit-p (m orbit)
  "True when the pairs of ORBIT are orthogonal in the model M."
  (destructuring-bind (map i j) (first orbit)
    (declare (ignore map))
    (model-orthogonal-p m i j)))

(defun pair-orbits (m group)
  "The unordered pairs of elements of the model M, one orbit under GROUP at a
time: lists of (map i j), where MAP takes the first pair of the orbit to
(i j).  GROUP must start with the identity.  The orbits of orthogonal pairs come first."
  (let ((seen (make-hash-table :test 'equal))
        (orbits '()))
    (dotimes (i (model-n m))
      (loop for j from i below (model-n m)
            unless (gethash (list i j) seen)
              do (push (loop for map in group
                             for pair = (sort (list (svref map i) (svref map j)) #'<)
                             unless (gethash pair seen)
                               collect (cons map pair)
                               and do (setf (gethash pair seen) t))
                       orbits)))
    (stable-sort (nreverse orbits)
                 (lambda (a b)
                   (and (orthogonal-orbit-p m a) (not (orthogonal-orbit-p m b)))))))

;;; Hyperjoins

(defun forced-members (m i j)
  "The bit mask of the elements that the join of I and J must hold: the larger
of two comparable elements, by absorption, and each y >= x with x' ^ y the
other element, by the orthomodular law."
  (let ((set 0))
    (flet ((force (y) (setf set (logior set (ash 1 y)))))
      (when (model-leq m i j) (force j))
      (when (model-leq m j i) (force i))
      (loop for (x other) in (list (list i j) (list j i))
            do (dotimes (y (model-n m))
                 (when (and (model-leq m x y) (= other (model-meet m (model-perp x) y)))
                   (force y)))))
    set))

(defun join-candidates (m group orbit)
  "Every bit mask that the axioms on one pair allow as the join of the first
pair of ORBIT, and that the members of GROUP which fix the pair preserve."
  (destructuring-bind (map i j) (first orbit)
    (declare (ignore map))
    (let ((forced (forced-members m i j))
          (fixing (remove-if-not (lambda (map)
                                   (equal (list i j) (sort (list (svref map i) (svref map j)) #'<)))
                                 group)))
      (flet ((reaches-p (x set)
               (loop for z below (model-n m)
                       thereis (and (logbitp z set) (model-leq m x z)))))
        (loop for set from 1 below (ash 1 (model-n m))
              when (and (= forced (logand forced set))
                        (reaches-p i set)
                        (reaches-p j set)
                        (every (lambda (map) (= set (image-of map set))) fixing))
                collect set)))))

(deftype join-table ()
  "The joins as bit masks, 0 where none is filled in yet."
  '(simple-array fixnum (* *)))

(defun set-join (table n a b)
  "The union of the joins of the members of the bit masks A and B, or 0 when
TABLE, of size N, lacks one of them."
  (declare (type join-table table) (type fixnum a b) (type (integer 0 61) n)
           (optimize speed))
  (let ((union 0))
    (declare (type fixnum union))
    (dotimes (x n union)
      (when (logbitp x a)
        (dotimes (y n)
          (when (logbitp y b)
            (let ((join (aref table x y)))
              (when (zerop join)
                (return-from set-join 0))
              (setf union (logior union join)))))))))

(defun associative-so-far-p (table n)
  "True when no triple whose joins are all in TABLE breaks associativity."
  (declare (type join-table table) (type (integer 0 61) n) (optimize speed))
  (dotimes (x n t)
    (dotimes (y n)
      (let ((xy (aref table x y)))
        (unless (zerop xy)
          (dotimes (z n)
            (let ((yz (aref table y z)))
              (unless (zerop yz)
                (let ((left (set-join table n xy (the fixnum (ash 1 z))))
                      (right (set-join table n (the fixnum (ash 1 x)) yz)))
                  (declare (type fixnum left right))
                  (unless (or (zerop left) (zerop right) (= left right))
                    (return-from associative-so-far-p nil)))))))))))

(defun visit-orthogonal-joins (m group visit)
  "Call VISIT on a list of (x y join), the joins of the orthogonal pairs, for
each way of choosing them that some orthomodular hyperjoin on the model M,
preserved by GROUP, completes."
  (let* ((n (model-n m))
         (orbits (pair-orbits m group))
         (candidates (mapcar (lambda (orbit) (join-candidates m group orbit)) orbits))
         (table (make-array (list n n) :element-type 'fixnum :initial-element 0)))
    (labels ((fill-orbit (orbit set)
               (loop for (map i j) in orbit
                     for join = (if (zerop set) 0 (image-of map set))
                     do (setf (aref table i j) join
                              (aref table j i) join)))
             (completable-p (orbits candidates)
               (or (null orbits)
                   (prog1 (loop for set in (first candidates)
                                  thereis (progn (fill-orbit (first orbits) set)
                                                 (and (associative-so-far-p table n)
                                                      (completable-p (rest orbits) (rest candidates)))))
                     (fill-orbit (first orbits) 0))))
             (joins ()
               (loop for i below n
                     nconc (loop for j from i below n
                                 when (model-orthogonal-p m i j)
                                   collect (list i j (aref table i j)))))
             (choose (orbits candidates)
               (if (or (null orbits) (not (orthogonal-orbit-p m (first orbits))))
                   (let ((joins (joins)))
                     (when (completable-p orbits candidates)
                       (funcall visit joins)))
                   (progn (dolist (set (first candidates))
                            (fill-orbit (first orbits) set)
                            (when (associative-so-far-p table n)
                              (choose (rest orbits) (rest candidates))))
                          (fill-orbit (first orbits) 0)))))
      (choose orbits candidates))))

;;; Additive maps into the rationals.  A space of maps is a list of basis
;;; vectors, each a list of N rationals.

(defun cut (space functional)
  "The maps in SPACE on which FUNCTIONAL, a function of a map, is 0."
  (let ((pivot (find-if-not (lambda (f) (zerop (funcall functional f))) space)))
    (if (null pivot)
        space
        (loop with p = (funcall functional pivot)
              for f in space
              for factor = (/ (funcall functional f) p)
              unless (eq f pivot)
                collect (mapcar (lambda (a b) (- a (* factor b))) f pivot)))))

(defun value-at (x)
  "The functional that takes a map to its value at X."
  (lambda (f) (nth x f)))

(defun difference-at (u v)
  "The functional that takes a map f to f(U) - f(V)."
  (lambda (f) (- (nth u f) (nth v f))))

(defun excess-at (x y z)
  "The functional that takes a map f to f(Z) - f(X) - f(Y)."
  (lambda (f) (- (nth z f) (nth x f) (nth y f))))

(defun somewhere-p (space functional)
  "True when FUNCTIONAL is not 0 on all of SPACE."
  (notevery (lambda (f) (zerop (funcall functional f))) space))

(defun reachable-p (space pairs functional)
  "True when some map f in SPACE with f(x) f(y) = 0 for each (x y ...) of PAIRS
has a value of FUNCTIONAL other than 0."
  (and (somewhere-p space functional)
       (or (null pairs)
           (destructuring-bind (x y &rest join) (first pairs)
             (declare (ignore join))
             (or (reachable-p (cut space (value-at x)) (rest pairs) functional)
                 (and (/= x y)
                      (reachable-p (cut space (value-at y)) (rest pairs) functional)))))))

(defun members (set)
  "The elements of the bit mask SET, in order."
  (loop for z below (integer-length set)
        when (logbitp z set) collect z))

(defun least-member (m set)
  "The least element of the bit mask SET in the order of the model M, or NIL."
  (find-if (lambda (z) (every (lambda (y) (model-leq m z y)) (members set)))
           (members set)))

(defun verdict (space joins)
  "What the additive maps in SPACE do with JOINS, a list of (x y join):
:TELLS-APART when some D with D(1, 1) = 1 differs on two elements of one join,
:EXISTS when a D exists but none that is found does that, and :NONE when the
additive equations force D(1, 1) = 0; second, true when that verdict is
settled in every dimension."
  (let ((differences (loop for (nil nil join) in joins
                           nconc (loop for (u . others) on (members join)
                                       nconc (loop for v in others
                                                   collect (difference-at u v))))))
    (cond ((not (somewhere-p space (value-at 1)))
           (values :none t))
          ((not (reachable-p space joins (value-at 1)))
           (values :none nil))
          ((some (lambda (difference) (reachable-p space joins difference)) differences)
           (values :tells-apart t))
          (t
           (values :exists (notany (lambda (difference) (somewhere-p space difference))
                                   differences))))))

(defun measurable-maps (m)
  "The maps f into the rationals with f(x) + f(x') = f(1) for each x of the
model M: the outcomes of a measurement have total probability 1."
  (let* ((n (model-n m))
         (space (loop for i below n
                      collect (loop for j below n collect (if (= i j) 1 0)))))
    (dotimes (x n space)
      (setf space (cut space (excess-at x (model-perp x) 1))))))

(defun read-joins (m joins reading)
  "The verdict on JOINS in the model M under READING, as a list of a keyword and
whether it is settled, or (:UNREADABLE T) when a join has no least element."
  (let ((space (measurable-maps m)))
    (loop for (x y join) in joins
          for members = (ecase reading
                          (:every (members join))
                          (:least (let ((least (least-member m join)))
                                    (and least (list least))))
                          (:lattice (list (model-join m x y))))
          do (when (null members)
               (return-from read-joins '(:unreadable t)))
             (dolist (z members)
               (setf space (cut space (excess-at x y z)))))
    (multiple-value-list (verdict space joins))))

;;; The tables

(defun print-verdict (reading verdict settled)
  "Print one verdict of one reading."
  (format t "~(~A ~A~)~:[, not settled~;~]" reading verdict settled))

(defun survey (m group)
  "Print, for each reading, how many ways to join the orthogonal elements of
the model M, preserved by GROUP, get each verdict.  Then print whether every
such join holds the join of the lattice."
  (let ((counts (make-hash-table :test 'equal))
        (total 0)
        (missing 0))
    (visit-orthogonal-joins
     m group
     (lambda (joins)
       (incf total)
       (loop for (x y join) in joins
             unless (logbitp (model-join m x y) join) do (incf missing))
       (dolist (reading '(:every :least :lattice))
         (incf (gethash (cons reading (read-joins m joins reading)) counts 0)))))
    (format t "~&~D elements, ~D automorphism~:P kept: ~D ways to join the orthogonal pairs~%"
            (model-n m) (length group) total)
    (format t "  joins of orthogonal elements without the join of the lattice: ~D~%" missing)
    (dolist (reading '(:every :least :lattice))
      (loop for (reading* verdict settled) being the hash-keys of counts using (hash-value count)
            when (eq reading reading*)
              do (format t "  ")
                 (print-verdict reading verdict settled)
                 (format t ": ~D~%" count)))))

(defun translate-join (m k)
  "The hyperjoin x v y = { x u y u k : k in K } of the model M, as a function of
two elements."
  (lambda (x y)
    (remove-duplicates (mapcar (lambda (z) (model-join m (model-join m x y) z)) k))))

(defun orthomodular-hyperjoin-p (m join)
  "True when x <= y implies that y is in x v (x' ^ y), for the function JOIN."
  (loop for x below (model-n m)
        always (loop for y below (model-n m)
                     always (or (not (model-leq m x y))
                                (member y (funcall join x (model-meet m (model-perp x) y)))))))

(defun survey-translates (m)
  "Print the verdict of each reading on the hyperjoins of the model M from
K = {0}, {0, 1} and all of M, after checking that each is an orthomodular
hyperlattice."
  (loop for (name k) in (list (list "K = {0}" '(0))
                              (list "K = {0, 1}" '(0 1))
                              (list "K = L" (iota (model-n m))))
        for join = (translate-join m k)
        for joins = (loop for x below (model-n m)
                          nconc (loop for y from x below (model-n m)
                                      when (model-orthogonal-p m x y)
                                        collect (list x y (loop for z in (funcall join x y)
                                                                sum (ash 1 z)))))
        for hyperlattice = (make-hyperlattice (iota (model-n m)) join
                                              (lambda (x y) (model-meet m x y))
                                              :test 'eql :check nil)
        do (format t "  ~10A ~:[NOT an orthomodular hyperlattice~;~]" name
                   (and (valid-p hyperlattice) (orthomodular-hyperjoin-p m join)))
           (loop for (reading . others) on '(:every :least :lattice)
                 do (apply #'print-verdict reading (read-joins m joins reading))
                    (format t "~:[~;; ~]" others))
           (terpri)))

(let ((models (remove-if-not #'model-orthomodular-p (small-ortholattices 12)))
      (*print-pretty* nil))
  (format t "~&IMPLEMENTATION: ~A ~A~%" (lisp-implementation-type) (lisp-implementation-version))
  (format t "~%1. Hyperjoins on one lattice~%")
  (dolist (m models)
    (cond ((<= (model-n m) 4)
           (survey m (list (coerce (iota (model-n m)) 'simple-vector))))
          ;; MO2 and MO3: only 0 and 1 are comparable to every element.
          ((and (<= (model-n m) 8)
                (= (* 3 (- (model-n m) 1)) (loop for x below (model-n m)
                                                 sum (loop for y below (model-n m)
                                                           count (model-leq m x y)))))
           (survey m (automorphisms m))))
    (finish-output))
  (format t "~%2. Hyperjoins { x u y u k : k in K }~%")
  (dolist (m models)
    (format t "~&~D elements, ~D automorphism~:P~%" (model-n m) (length (automorphisms m)))
    (survey-translates m)
    (finish-output)))
