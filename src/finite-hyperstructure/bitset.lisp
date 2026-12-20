;;;; finite-hyperstructure/bitset.lisp -- subsets of a finite carrier as non-negative integers

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; Bit I of a bitset is set when the element with index I is a member.
;;;; Integers make union LOGIOR, intersection LOGAND and subset tests a single
;;;; LOGANDC2, and they stay fixnums for carriers smaller than the fixnum width.

(in-package #:hyperlattices/finite-hyperstructure)

(declaim (inline bit-singleton singleton-bitset-p singleton-index bitset-subset-p))

(defun bit-singleton (index)
  "The bitset containing only INDEX."
  (ash 1 index))

(defun singleton-bitset-p (set)
  "True when SET has exactly one member."
  (and (plusp set) (zerop (logand set (1- set)))))

(defun singleton-index (set)
  "The index of the only member of the singleton bitset SET."
  (1- (integer-length set)))

(defun bitset-subset-p (a b)
  "True when every member of A is a member of B."
  (zerop (logandc2 a b)))

(defmacro do-bits ((var set &optional result) &body body)
  "Evaluate BODY with VAR bound to each member index of SET, in increasing order."
  (let ((rest (gensym "REST")))
    `(do ((,rest ,set (logand ,rest (1- ,rest))))
         ((zerop ,rest) ,result)
       (let ((,var (1- (integer-length (logand ,rest (- ,rest))))))
         ,@body))))
