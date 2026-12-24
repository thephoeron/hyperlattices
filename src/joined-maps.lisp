;;;; joined-maps.lisp -- fewer linear maps for a list of maps in turn

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; A map with two terms doubles the cuts that it crosses before they are made small
;;;; again. Many maps in turn can often be one map with as few terms as each of them:
;;;;
;;;; - maps with one term, into a layer, with one matrix for each factor;
;;;; - maps (1 - P) (x) 1 + P (x) B on two factors, for an idempotent P, that share P and
;;;;   its factor, the hub, into a star (1 - P) (x) 1 + P (x) B1 (x) B2 ...
;;;;
;;;; A controlled gate has the second form with the control as its hub, and often with the
;;;; target as its hub too: if B is 1 + b Q with Q idempotent, then it is
;;;; (1 - Q) (x) 1 + Q (x) (1 + b P).
;;;;
;;;; A map moves before others only when it shares no factor with them. ROADMAP.md, milestone
;;;; 2.3.0, has the proofs.

(in-package #:hyperlattices/linear-map)

;;; What a map with two terms is

(defclass hub ()
  ((place :initarg :place :reader hub-place
          :documentation "The position of the factor that P acts on.")
   (projection :initarg :projection :reader hub-projection
               :documentation "The idempotent matrix P.")
   (rest :initarg :rest :reader hub-rest
         :documentation "The matrix 1 - P.")
   (legs :initarg :legs :accessor hub-legs
         :documentation "A list of conses of a position and a matrix B."))
  (:documentation "The map that is 1 on the range of 1 - P, and the product of the matrices B on
that of P."))

(defun %unit-plus (number matrix)
  "1 + NUMBER times the square MATRIX."
  (let ((d (array-dimension matrix 0)))
    (%matrix d d (lambda (i j) (+ (if (= i j) 1 0) (* number (aref matrix i j)))))))

(defun %idempotent-part (matrix)
  "The number c and the matrix P with MATRIX = c P and P P = P, or NIL when there are none."
  (let* ((square (%product matrix matrix))
         (k (loop for k below (array-total-size matrix)
                  unless (zerop (row-major-aref matrix k)) return k))
         (c (if k (/ (row-major-aref square k) (row-major-aref matrix k)) 0)))
    (and (/= c 0)
         (loop for k below (array-total-size matrix)
               always (= (row-major-aref square k) (* c (row-major-aref matrix k))))
         (values c (%matrix (array-dimension matrix 0) (array-dimension matrix 1)
                            (lambda (i j) (/ (aref matrix i j) c)))))))

(defun %hubs-of (map)
  "The list of the ways to write MAP as a HUB with one leg, when its terms are 1 and one on two
factors."
  (let ((terms (linear-map-terms map)))
    (when (and (= 2 (length terms)) (member '() terms))
      (let ((term (or (first terms) (second terms))))
        (when (= 2 (length term))
          (loop for (place . matrix) in term
                for (other-place . other) in (reverse term)
                for (c projection) = (multiple-value-list (%idempotent-part matrix))
                when c
                  collect (make-instance 'hub
                                         :place place :projection projection
                                         :rest (%unit-plus -1 projection)
                                         :legs (list (cons other-place (%unit-plus c other))))))))))

(defun %map-hubs (map)
  "%HUBS-OF MAP, which are found at the first call and kept."
  (if (slot-boundp map 'hubs)
      (slot-value map 'hubs)
      (setf (slot-value map 'hubs) (%hubs-of map))))

;;; Joining

(defclass joiner ()
  ((groups :initform (make-array 16 :adjustable t :fill-pointer 0) :reader joiner-groups
           :documentation "The groups in turn. A group is a list (KIND CONTENT FACTOR): :LAYER
with a list of conses of a position and a matrix, :STAR with a list of HUBs that are all the
same map, or :TERMS with terms. FACTOR is the UNITARY-FACTOR, or NIL.")
   (last-groups :initarg :last-groups :reader joiner-last-groups
                :documentation "For each factor the number of the last group that touches it, or
-1.")
   (parts :initarg :parts :reader joiner-parts
          :documentation "For each factor its cons in the layer or in the star with one HUB that
touches it last.")
   (last-layer :initform -1 :accessor joiner-last-layer
               :documentation "The number of the last layer, or -1."))
  (:documentation "Maps in turn on their way to fewer maps."))

(defun %add-group (joiner kind content factor places)
  "Put a group that touches PLACES at the end of JOINER. Returns its number."
  (let ((number (vector-push-extend (list kind content factor) (joiner-groups joiner))))
    (dolist (place places number)
      (setf (svref (joiner-last-groups joiner) place) number))))

(defun %join-matrix (joiner place matrix)
  "Put MATRIX, an invertible one for the factor at PLACE, into a layer of JOINER that no later
group keeps it from."
  (let* ((number (svref (joiner-last-groups joiner) place))
         (group (if (minusp number) nil (aref (joiner-groups joiner) number)))
         (part (cons place matrix)))
    (cond ((and group (eq :layer (first group)))
           (let ((old (svref (joiner-parts joiner) place)))
             (setf (cdr old) (%product matrix (cdr old)))))
          (t (if (> (joiner-last-layer joiner) number)
                 (let ((layer (joiner-last-layer joiner)))
                   (push part (second (aref (joiner-groups joiner) layer)))
                   (setf (svref (joiner-last-groups joiner) place) layer))
                 (setf (joiner-last-layer joiner)
                       (%add-group joiner :layer (list part) 1 (list place))))
             (setf (svref (joiner-parts joiner) place) part)))))

(defun %joined-hub (hub other place-of old-part)
  "HUB, changed to a way to write its star and then the map with OTHER, which has one leg, or
NIL when the two don't share the matrix P and its place. PLACE-OF gives the position of a
factor of OTHER, and OLD-PART the leg of HUB at a position, or NIL."
  (when (and (= (hub-place hub) (funcall place-of (hub-place other)))
             (or (eq (hub-projection hub) (hub-projection other))
                 (equalp (hub-projection hub) (hub-projection other))))
    (destructuring-bind ((leg . matrix)) (hub-legs other)
      (let* ((place (funcall place-of leg))
             (old (funcall old-part hub place)))
        (if old
            (setf (cdr old) (%product matrix (cdr old)))
            (push (cons place matrix) (hub-legs hub)))
        hub))))

(defun %placed-hub (hub place-of)
  "HUB, with one leg, at the positions that PLACE-OF gives."
  (destructuring-bind ((leg . matrix)) (hub-legs hub)
    (make-instance 'hub :place (funcall place-of (hub-place hub))
                        :projection (hub-projection hub)
                        :rest (hub-rest hub)
                        :legs (list (cons (funcall place-of leg) matrix)))))

(defun %join-hubs (joiner hubs factor place-of)
  "Put the map with HUBS, ways to write it with one leg, into the last star of JOINER that
touches its factors, or into a new one."
  (let* ((places (list (funcall place-of (hub-place (first hubs)))
                       (funcall place-of (car (first (hub-legs (first hubs)))))))
         (number (loop for place in places
                       maximize (svref (joiner-last-groups joiner) place)))
         (group (if (minusp number) nil (aref (joiner-groups joiner) number)))
         (joined '()))
    (when (and group (eq :star (first group)))
      (let ((several-p (rest (second group))))
        (flet ((old-part (hub place)
                 (cond (several-p (assoc place (hub-legs hub)))
                       ((= number (svref (joiner-last-groups joiner) place))
                        (svref (joiner-parts joiner) place)))))
          (setf joined (loop for hub in (second group)
                             append (loop for other in hubs
                                          for both = (%joined-hub hub other place-of #'old-part)
                                          when both collect both))))))
    (cond (joined
           (setf (second group) joined
                 (third group) (* factor (third group)))
           (dolist (place places)
             (setf (svref (joiner-last-groups joiner) place) number)))
          (t (setf joined (loop for hub in hubs collect (%placed-hub hub place-of)))
             (%add-group joiner :star joined factor places)))
    ;; With one way left, the factors can point to its legs, unless a later group touches them.
    ;; Only the first two legs can be new.
    (unless (rest joined)
      (loop with number = (svref (joiner-last-groups joiner) (first places))
            for part in (hub-legs (first joined))
            repeat 2
            when (= number (svref (joiner-last-groups joiner) (car part)))
              do (setf (svref (joiner-parts joiner) (car part)) part)))))

(defun %join-map (joiner map place-of)
  "Put MAP, with its factors at the positions that PLACE-OF gives, into JOINER."
  (let* ((terms (linear-map-terms map))
         (factor (unitary-factor map))
         (hubs (and factor (%map-hubs map))))
    (cond (hubs (%join-hubs joiner hubs factor place-of))
          ((and factor (null (rest terms)))
           (loop for (place . matrix) in (first terms)
                 do (%join-matrix joiner (funcall place-of place) matrix))
           (unless (null (first terms))
             ;; The factor of a product is the product of the factors, so any group can have it.
             (let ((group (aref (joiner-groups joiner) (joiner-last-layer joiner))))
               (setf (third group) (* factor (third group))))))
          (t (let ((terms (loop for term in terms
                                collect (loop for (place . matrix) in term
                                              collect (cons (funcall place-of place) matrix)))))
               (%add-group joiner :terms terms factor
                           (loop for term in terms append (mapcar #'car term))))))))

(defun %group-terms (group)
  "The terms of GROUP."
  (destructuring-bind (kind content factor) group
    (declare (ignore factor))
    (ecase kind
      (:layer (list content))
      (:star (let ((hub (first content)))
               (list (list (cons (hub-place hub) (hub-rest hub)))
                     (acons (hub-place hub) (hub-projection hub) (hub-legs hub)))))
      (:terms content))))

(defun %joined-maps (maps factors)
  "A list of linear maps on the list FACTORS of dimensions that do in turn what MAPS do, a list
of maps in turn that %CHECK-MAPS lets through. The product of their UNITARY-FACTORs is that of
MAPS, when all of those have one."
  (let* ((count (length factors))
         (joiner (make-instance 'joiner
                                :last-groups (make-array count :initial-element -1)
                                :parts (make-array count :initial-element nil))))
    (dolist (map maps)
      (if (consp map)
          (destructuring-bind (map . positions) map
            (%join-map joiner map (lambda (place) (nth place positions))))
          (%join-map joiner map #'identity)))
    (loop for group across (joiner-groups joiner)
          collect (let ((map (make-instance 'linear-map :factors factors
                                                        :terms (%group-terms group))))
                    (setf (slot-value map 'unitary-factor) (third group))
                    map))))
