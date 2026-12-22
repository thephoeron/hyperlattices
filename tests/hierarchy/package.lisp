;;;; tests/hierarchy/package.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package :cl-user)

;;; This package names axioms as the library does, so it doesn't use HYPERLATTICES.
(defpackage #:hyperlattices/hierarchy-test
  (:use #:common-lisp #:cl-falsify)
  (:export #:all))
