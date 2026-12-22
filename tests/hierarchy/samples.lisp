;;;; tests/hierarchy/samples.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package #:hyperlattices/hierarchy-test)

(defparameter *samples*
  (mapcar
   (lambda (fields)
     (destructuring-bind (name size joins meets perp value &optional form) fields
       (make-sample :name name :size size :joins joins :meets meets
                    :perp perp :value value :form form)))
   '(("one element" 1
     #(1)
     #(1)
     nil nil)
    ("a chain of 2 with the upset join, and D(x, y) = v(x) v(y)" 2
     #(1 1 1 3)
     #(1 2 2 2)
     nil #(1 0)
     #(1 0 0 0))
    ("the Boolean lattice of 2 elements, with a state" 2
     #(1 2 2 2)
     #(1 1 1 2)
     #(1 0) #(0 1))
    ("a chain of 2 whose join holds both elements, not strong, with a form" 2
     #(1 3 3 2)
     #(1 1 1 2)
     nil #(0 1)
     #(0 0 0 1))
    ("MO2 with a qubit in a pure state" 6
     #(1 2 4 8 16 32 2 2 32 32 32 32 4 32 4 32 32 32 8 32 32 8 32 32 16 32 32 32 16 32 32
       32 32 32 32 32)
     #(1 1 1 1 1 1 1 2 1 1 1 2 1 1 4 1 1 4 1 1 1 8 1 8 1 1 1 1 16 16 1 2 4 8 16 32)
     #(5 4 3 2 1 0) #(0 1 1/2 1/2 0 1)
     #(0 0 0 0 0 0 0 1 1/2 1/2 0 1 0 1/2 1/2 0 0 1/2 0 1/2 0 1/2 0 1/2 0 0 0 0 0 0 0 1 1/2
       1/2 0 1))
    ("a chain of 2, with a form" 2
     #(1 1 1 2)
     #(1 2 2 2)
     nil #(1 0)
     #(1 0 0 0))
    ("the superposition join on 2^2, with the weights 1/3 and 2/3" 4
     #(1 2 4 8 2 3 8 12 4 8 5 10 8 12 10 15)
     #(1 1 1 1 1 2 1 2 1 1 4 4 1 2 4 8)
     #(3 2 1 0) #(0 1/3 2/3 1)
     #(0 0 0 0 0 1/3 0 1/3 0 0 2/3 2/3 0 1/3 2/3 1))
    ("two elements, each below the other" 2
     #(3 3 3 3)
     #(3 3 3 3)
     nil nil)
    ("M3 with its height as a probability" 5
     #(1 2 4 8 16 2 2 16 16 16 4 16 4 16 16 8 16 16 8 16 16 16 16 16 16)
     #(1 1 1 1 1 1 2 1 1 2 1 1 4 1 4 1 1 1 8 8 1 2 4 8 16)
     nil #(0 1/2 1/2 1/2 1))
    ("two histories with the amplitudes 2 and -1" 4
     #(1 2 4 8 2 2 8 8 4 8 4 8 8 8 8 8)
     #(1 1 1 1 1 2 1 2 1 1 4 4 1 2 4 8)
     #(3 2 1 0) #(0 4 1 1)
     #(0 0 0 0 0 4 -2 2 0 -2 1 -1 0 2 -1 1))
    ("the least multilattice that is no lattice" 6
     #(1 2 4 8 16 32 2 2 24 8 16 32 4 24 4 8 16 32 8 8 8 8 32 32 16 16 16 32 16 32 32 32 32
       32 32 32)
     #(1 1 1 1 1 1 1 2 1 2 2 2 1 1 4 4 4 4 1 2 4 8 6 8 1 2 4 6 16 16 1 2 4 8 16 32)
     nil nil)
    ("a chain of 2 with a meet of two elements" 2
     #(1 1 1 2)
     #(1 2 2 3)
     nil nil)
    ("the upset join on 2^3, with three equal histories" 8
     #(255 170 204 136 240 160 192 128 170 170 136 136 160 160 128 128 204 136 204 136 192
       128 192 128 136 136 136 136 128 128 128 128 240 160 192 128 240 160 192 128 160 160
       128 128 160 160 128 128 192 128 192 128 192 128 192 128 128 128 128 128 128 128 128
       128)
     #(1 1 1 1 1 1 1 1 1 2 1 2 1 2 1 2 1 1 4 4 1 1 4 4 1 2 4 8 1 2 4 8 1 1 1 1 16 16 16 16
       1 2 1 2 16 32 16 32 1 1 4 4 16 16 64 64 1 2 4 8 16 32 64 128)
     #(7 6 5 4 3 2 1 0) #(0 1/9 1/9 4/9 1/9 4/9 4/9 1)
     #(0 0 0 0 0 0 0 0 0 1/9 1/9 2/9 1/9 2/9 2/9 1/3 0 1/9 1/9 2/9 1/9 2/9 2/9 1/3 0 2/9
       2/9 4/9 2/9 4/9 4/9 2/3 0 1/9 1/9 2/9 1/9 2/9 2/9 1/3 0 2/9 2/9 4/9 2/9 4/9 4/9 2/3
       0 2/9 2/9 4/9 2/9 4/9 4/9 2/3 0 1/3 1/3 2/3 1/3 2/3 2/3 1))
    ("the hexagon, an ortholattice that is not orthomodular" 6
     #(1 2 4 8 16 32 2 2 32 32 16 32 4 32 4 8 32 32 8 32 8 8 32 32 16 16 32 32 16 32 32 32
       32 32 32 32)
     #(1 1 1 1 1 1 1 2 1 1 2 2 1 1 4 4 1 4 1 1 4 8 1 8 1 2 1 1 16 16 1 2 4 8 16 32)
     #(5 3 4 1 2 0) nil)
    ("a superlattice whose relation is not transitive" 3
     #(1 1 1 1 2 1 1 1 4)
     #(1 2 5 2 2 7 5 7 4)
     nil nil)))
  "Fifteen structures, found by a search over 465,546 of them, that between them hold a
counterexample to every entailment between two types that is false. Each has its
name, its size, its join and its meet by rows, and then its orthocomplement, its
values and its form when it has them.")
