;;;; tests/orthomodular-hyperlattice/search.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/orthomodular-hyperlattice-test)

;;; Every hyperjoin on a small ortholattice model, by constraint propagation.
;;; Joins are bit masks. A join that is not chosen yet has two bounds: the
;;; elements that every candidate for it holds, and those that some candidate
;;; holds. A triple whose two sides can't agree within the bounds rules a
;;; candidate out. The hyperjoins may be asked to be preserved by a group of
;;; automorphisms, and then one candidate settles a whole orbit of pairs.
;;;
;;; The tools tests/tools/hyperjoin-counts.lisp and
;;; tests/tools/join-readings.lisp use the definitions here.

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

(defun identity-group (m)
  "The group that holds only the identity map of the model M."
  (list (coerce (iota (model-n m)) 'simple-vector)))

(defun image-of (map set)
  "The bit mask of the images under MAP of the elements of the bit mask SET."
  (loop for i below (length map)
        when (logbitp i set) sum (ash 1 (svref map i))))

(defun members (set)
  "The elements of the bit mask SET, in order."
  (loop for z below (integer-length set)
        when (logbitp z set) collect z))

(defun orthogonal-orbit-p (m orbit)
  "True when the pairs of ORBIT are orthogonal in the model M."
  (destructuring-bind (map i j) (first orbit)
    (declare (ignore map))
    (model-orthogonal-p m i j)))

(defun pair-orbits (m group)
  "The unordered pairs of elements of the model M, one orbit under GROUP at a
time: lists of (map i j), where MAP takes the first pair of the orbit to
(i j). GROUP must start with the identity. The orbits of orthogonal pairs come first."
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

;;; The candidates for one join

(defun forced-members (m i j)
  "The bit mask of the elements that the join of I and J must hold: the larger
of two comparable elements, by absorption, and each y >= x with x' ^ y the
other element. On an orthomodular model there is one such y when I and J are
orthogonal, their join in the lattice, and none otherwise."
  (let ((set 0))
    (flet ((force (y) (setf set (logior set (ash 1 y)))))
      (when (model-leq m i j) (force j))
      (when (model-leq m j i) (force i))
      (loop for (x other) in (list (list i j) (list j i))
            do (dotimes (y (model-n m))
                 (when (and (model-leq m x y) (= other (model-meet m (model-perp x) y)))
                   (force y)))))
    set))

(defun join-candidates (m group orbit &optional (forced #'forced-members))
  "Every bit mask that holds the elements FORCED, a function of M and two
elements, gives for the first pair of ORBIT, that absorption allows as its
join, and that the members of GROUP which fix the pair preserve."
  (destructuring-bind (map i j) (first orbit)
    (declare (ignore map))
    (let ((forced (funcall forced m i j))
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

(defun strong-candidate-p (m i j set)
  "True when SET may be the join of I and J in a strong hyperlattice on the
model M: it holds J only if I <= J, and I only if J <= I."
  (and (or (not (logbitp j set)) (model-leq m i j))
       (or (not (logbitp i set)) (model-leq m j i))))

;;; Propagation

(deftype bounds-table ()
  "Bit masks, one for each pair of elements."
  '(simple-array fixnum (* *)))

(declaim (inline union-over))
(defun union-over (table n set z)
  "The union of the entries of TABLE, of size N, at W and Z for W in the bit
mask SET."
  (declare (type bounds-table table) (type fixnum set n z))
  (let ((union 0))
    (declare (type fixnum union))
    (dotimes (w n union)
      (when (logbitp w set)
        (setf union (logior union (aref table w z)))))))

(defun bounds-agree-p (low high n)
  "True when no triple is ruled out: what (x v y) v z must hold by LOW is
allowed by HIGH in x v (y v z), and the other way round."
  (declare (type bounds-table low high) (type fixnum n) (optimize speed))
  (dotimes (y n t)
    (dotimes (x n)
      (loop for z of-type fixnum from x below n
            do (let ((left-low (union-over low n (aref low x y) z))
                     (right-low (union-over low n (aref low y z) x))
                     (left-high (union-over high n (aref high x y) z))
                     (right-high (union-over high n (aref high y z) x)))
                 (declare (type fixnum left-low right-low left-high right-high))
                 (unless (and (zerop (logandc2 left-low right-high))
                              (zerop (logandc2 right-low left-high)))
                   (return-from bounds-agree-p nil)))))))

(defun set-orbit (table orbit set)
  "Write the images of SET into TABLE at the pairs of ORBIT."
  (loop for (map i j) in orbit
        for image = (image-of map set)
        do (setf (aref table i j) image
                 (aref table j i) image)))

(defun bound-orbit (low high orbit candidates)
  "Write the bounds that CANDIDATES give into LOW and HIGH at the pairs of ORBIT."
  (set-orbit low orbit (reduce #'logand candidates))
  (set-orbit high orbit (reduce #'logior candidates)))

(defun prune (low high n orbits domains)
  "Remove from DOMAINS, a list with the candidates of each of ORBITS, every
candidate that the bounds rule out, until none is. Returns the new domains, or
:NONE when one becomes empty. LOW and HIGH are left at their bounds."
  (loop
    (let ((changed nil))
      (setf domains
            (loop for orbit in orbits
                  for domain in domains
                  collect (let ((kept (remove-if-not
                                       (lambda (set)
                                         (set-orbit low orbit set)
                                         (set-orbit high orbit set)
                                         (bounds-agree-p low high n))
                                       domain)))
                            (when (null kept)
                              (return-from prune :none))
                            (when (/= (length kept) (length domain))
                              (setf changed t))
                            (bound-orbit low high orbit kept)
                            kept)))
      (unless changed
        (return domains)))))

(defun visit-hyperjoins (m group visit &key strong whole (forced #'forced-members))
  "Call VISIT on the joins of the orthogonal pairs, as a list of (x y join),
once for each way of choosing them that some hyperjoin on the model M, whose
joins hold what FORCED says and which GROUP preserves, completes. With STRONG,
only strong hyperjoins count. With WHOLE, call VISIT on the joins of all the
pairs, once for each hyperjoin."
  (let* ((n (model-n m))
         (orbits (pair-orbits m group))
         (low (make-array (list n n) :element-type 'fixnum :initial-element 0))
         (high (make-array (list n n) :element-type 'fixnum :initial-element 0))
         (domains (loop for orbit in orbits
                        for (nil i j) = (first orbit)
                        collect (remove-if-not
                                 (lambda (set)
                                   (or (not strong) (strong-candidate-p m i j set)))
                                 (join-candidates m group orbit forced)))))
    (labels ((wanted-p (orbit)
               (or whole (orthogonal-orbit-p m orbit)))
             (bound-all (domains)
               (loop for orbit in orbits
                     for domain in domains
                     do (bound-orbit low high orbit domain)))
             (with-choice (domains k set)
               (let ((new (copy-list domains)))
                 (setf (nth k new) (list set))
                 (bound-all new)
                 (prune low high n orbits new)))
             (open-position (domains wanted)
               ;; The first orbit with a choice left that VISIT is to see, or not.
               (loop for orbit in orbits
                     for domain in domains
                     for k from 0
                     when (and (rest domain)
                               (eq wanted (and (wanted-p orbit) t)))
                       return k))
             (completable-p (domains)
               (let ((k (open-position domains nil)))
                 (or (null k)
                     (some (lambda (set)
                             (let ((new (with-choice domains k set)))
                               (and (listp new) (completable-p new))))
                           (nth k domains)))))
             (joins (domains)
               (sort (loop for orbit in orbits
                           for (set) in domains
                           when (wanted-p orbit)
                             nconc (loop for (map i j) in orbit
                                         collect (list (min i j) (max i j) (image-of map set))))
                     (lambda (a b)
                       (or (< (first a) (first b))
                           (and (= (first a) (first b)) (< (second a) (second b)))))))
             (choose (domains)
               (let ((k (open-position domains t)))
                 (if (null k)
                     (when (completable-p domains)
                       (funcall visit (joins domains)))
                     (dolist (set (nth k domains))
                       (let ((new (with-choice domains k set)))
                         (when (listp new)
                           (choose new))))))))
      (when (notany #'null domains)
        (bound-all domains)
        (let ((pruned (prune low high n orbits domains)))
          (when (listp pruned)
            (choose pruned)))))))
