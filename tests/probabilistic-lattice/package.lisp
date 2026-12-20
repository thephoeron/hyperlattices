;;;; tests/probabilistic-lattice/package.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

(in-package :cl-user)

(defpackage #:hyperlattices/probabilistic-lattice-test
  (:use #:common-lisp #:cl-falsify #:hyperlattices)
  (:export #:all))
