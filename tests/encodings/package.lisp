;;;; tests/encodings/package.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package :cl-user)

(defpackage #:hyperlattices/encodings-test
  (:use #:common-lisp #:cl-falsify #:hyperlattices)
  (:import-from #:hyperlattices/internals
                #:encoded-set #:encoding #:extra-axioms #:finite-encoding #:encoded-order
                #:operation-set #:join-operation #:meet-operation #:%ref
                #:%changed-encoding
                #:structure-encoding #:encoded-element-p #:encoded-equal-p #:encoded-leq
                #:encoded-in-join-p #:encoded-join-set #:encoded-meet-set)
  (:import-from #:hyperlattices/bit-vectors
                #:relation-rows #:bit-order #:partial-order-p #:order-joins #:order-meets
                #:all-bounds #:nearest-bounds)
  (:import-from #:hyperlattices/hyperjoin
                #:superposition-operation #:stored-operation)
  (:export #:all))
