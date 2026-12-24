;;;; tests/tools/map-times.lisp -- how long sequences of linear maps take

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; Prints, for nine sequences of maps on states of qubits, the time of all of them in
;;;; milliseconds, in four ways:
;;;;
;;;; NEW     each map is made for the whole space when it is needed
;;;; PLACED  each kind of map is made once on its own qubits, and placed when it is needed
;;;; READY   all maps are made, and their unitary factors known, before the time starts
;;;; TURN    each kind of map is made once on its own qubits, and all go to one call of
;;;;         TRANSFORM-IN-TURN
;;;;
;;;; The last column is a number for the final state, from the octets of its encoding. It
;;;; must be the same in every version, and the four ways must agree on it. The script also
;;;; runs with 2.1.0, which has no PLACE-LINEAR-MAP, and with 2.2.0, which has no
;;;; TRANSFORM-IN-TURN, so two versions can be compared:
;;;;
;;;;   sbcl --non-interactive --no-userinit --load tests/tools/map-times.lisp

(in-package :cl-user)

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(push (uiop:getcwd) asdf:*central-registry*)
(ql:quickload "hyperlattices" :silent t)

(defpackage #:map-times
  (:use #:common-lisp #:hyperlattices))

(in-package #:map-times)

;;; The maps

(defparameter *control* #2A((0 0) (0 1))
  "The projection onto 1.")

(defparameter *kinds*
  (list :h (list (list (cons 0 #2A((1 1) (1 -1)))))
        :x (list (list (cons 0 #2A((0 1) (1 0)))))
        :z (list (list (cons 0 #2A((1 0) (0 -1)))))
        :s (list (list (cons 0 #2A((1 0) (0 #C(0 1))))))
        :turn (list (list (cons 0 #2A((3/5 -4/5) (4/5 3/5)))))
        :zero (list (list (cons 0 #2A((1 0) (0 0)))))
        :cx (list '() (list (cons 0 *control*) (cons 1 #2A((-1 1) (1 -1)))))
        :cz (list '() (list (cons 0 *control*) (cons 1 #2A((0 0) (0 -2))))))
  "The terms of each kind of map, on its own qubits 0 and 1.")

(defun qubits (count)
  "The dimensions of COUNT qubits."
  (make-list count :initial-element 2))

(defun own-map (kind)
  "The map of KIND on its own qubits."
  (make-linear-map (qubits (if (member kind '(:cx :cz)) 2 1)) (getf *kinds* kind)))

(defun new-map (step count)
  "The map of STEP, a kind and its qubits, among COUNT qubits."
  (destructuring-bind (kind . places) step
    (make-linear-map (qubits count)
                     (loop for term in (getf *kinds* kind)
                           collect (loop for (place . matrix) in term
                                         collect (cons (nth place places) matrix))))))

;;; The sequences

(defvar *seed* 1
  "The state of the generator.")

(defun below (n)
  "The next drawn number below N."
  (setf *seed* (mod (+ (* 1103515245 *seed*) 12345) (expt 2 31)))
  (mod (ash *seed* -8) n))

(defun drawn-steps (count length)
  "LENGTH steps with drawn kinds and qubits, on COUNT qubits."
  (loop repeat length
        collect (let ((kind (nth (below 6) '(:h :s :turn :cx :cz :cx)))
                      (place (below count)))
                  (if (member kind '(:cx :cz))
                      (list kind place (mod (+ place 1 (below (1- count))) count))
                      (list kind place)))))

(defun chain (kind count)
  "KIND on each pair of neighbours among COUNT qubits."
  (loop for k from 1 below count collect (list kind (1- k) k)))

(defun on-each (kind count)
  "KIND on each of COUNT qubits."
  (loop for k below count collect (list kind k)))

(defun sequences ()
  "A list of a name, a number of qubits and a list of steps for each sequence."
  (setf *seed* 1)
  (let ((cluster (append (on-each :h 64) (chain :cz 64))))
    (list (list "Bell pair, 2 qubits" 2 '((:h 0) (:cx 0 1)))
          (list "GHZ, 64 qubits" 64 (cons '(:h 0) (chain :cx 64)))
          (list "line cluster, 64 qubits" 64 cluster)
          (list "the same, then 0 found on each" 64 (append cluster (on-each :zero 64)))
          (list "H, Z and H on each of 64 qubits" 64
                (append (on-each :h 64) (on-each :z 64) (on-each :h 64)))
          (list "drawn, 8 qubits" 8 (drawn-steps 8 48))
          (list "drawn, 10 qubits" 10 (drawn-steps 10 50))
          (list "GHZ, X from the first, 256 qubits" 256
                (cons '(:h 0) (loop for k from 1 below 256 collect (list :cx 0 k))))
          (list "drawn, 14 qubits" 14 (drawn-steps 14 84)))))

;;; The time

(defun start (count)
  "The state |0...0> of COUNT qubits."
  (make-projection-quantum-hyperlattice
   (make-projection-hyperlattice (qubits count))
   (encode-product 'tensor-train (qubits count) (make-list count :initial-element '(1 0)))))

(defun digest (state)
  "A number from the octets of the support of STATE. The states here are pure, so the
support is all of the state."
  (let ((n 0))
    (write-basis (hyperlattices/projection-hyperlattice::%support state)
                 (lambda (octet) (setf n (mod (+ (* 257 n) octet 1) 1000000007))))
    n))

(defun milliseconds (function)
  "The mean time of a call of FUNCTION, over the calls that fit in one second and at least
three, and the value of the last. The clock may tick only every few milliseconds."
  (let ((value (funcall function))
        (start (get-internal-real-time)))
    (loop for count from 1
          do (setf value (funcall function))
             (let ((time (- (get-internal-real-time) start)))
               (when (and (>= count 3) (>= time internal-time-units-per-second))
                 (return (values (/ time count (/ internal-time-units-per-second 1000.0))
                                 value)))))))

(defun run (maps start)
  "START after MAPS, a list of functions that give a map each."
  (let ((state start))
    (dolist (map maps state)
      (setf state (transform (funcall map) state)))))

(defun result-in-ways (start steps count own)
  "The mean times in milliseconds of STEPS on START, a state of COUNT qubits, for the ways NEW,
PLACED, READY and TURN, with NIL for a way that this version doesn't have, and a number for
the final state. OWN is a property list of the map of each kind on its own qubits."
  (let ((factors (qubits count))
        (place (find-symbol "PLACE-LINEAR-MAP" '#:hyperlattices))
        (in-turn (find-symbol "TRANSFORM-IN-TURN" '#:hyperlattices))
        (ready (mapcar (lambda (step) (constantly (new-map step count))) steps))
        (results '()))
    (dolist (map ready)
      (unitary-factor (funcall map)))
    (flet ((time-of (function)
             (multiple-value-bind (time state) (milliseconds function)
               (push (digest state) results)
               time))
           (maps-of (function)
             (mapcar (lambda (step) (lambda () (funcall function step))) steps)))
      (let ((new (maps-of (lambda (step) (new-map step count))))
            (placed (maps-of (lambda (step)
                               (funcall place (getf own (first step)) (rest step) factors)))))
        (multiple-value-prog1
            (values (list (time-of (lambda () (run new start)))
                          (and place (time-of (lambda () (run placed start))))
                          (time-of (lambda () (run ready start)))
                          (and in-turn
                               (time-of (lambda ()
                                          (values (funcall in-turn
                                                           (loop for (kind . places) in steps
                                                                 collect (cons (getf own kind) places))
                                                           start))))))
                    (first results))
          (assert (every (lambda (result) (= result (first results))) results)))))))

(defun report ()
  "Print a line for each sequence."
  (format t "~&~A ~A~%~34A ~5@A ~9@A ~9@A ~9@A ~9@A  ~A~%"
          (lisp-implementation-type) (lisp-implementation-version)
          "sequence" "maps" "new" "placed" "ready" "turn" "state")
  (let ((own (loop for kind in '(:h :x :z :s :turn :zero :cx :cz)
                   append (list kind (own-map kind)))))
    (loop for (name count steps) in (sequences)
          do (multiple-value-bind (times state) (result-in-ways (start count) steps count own)
               (format t "~34A ~5D~{ ~9@A~}  ~D~%" name (length steps)
                       (loop for time in times collect (if time (format nil "~,3F" time) "-"))
                       state)))))

(report)
