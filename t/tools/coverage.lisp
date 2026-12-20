;;;; t/tools/coverage.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

;;;; Branch coverage of HYPERLATTICES and HYPERLATTICES/PROBABILITY under
;;;; their cl-falsify suites, on SBCL with sb-cover.  From the repository root:
;;;;   sbcl --non-interactive --no-userinit --load t/tools/coverage.lisp
;;;; writes an HTML report to ./coverage/.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(require :sb-cover)
(push (uiop:getcwd) asdf:*central-registry*)
(ql:quickload "cl-falsify" :silent t)
(declaim (optimize sb-cover:store-coverage-data))
(asdf:load-system "hyperlattices" :force '("hyperlattices"))
(asdf:load-system "hyperlattices/probability" :force '("hyperlattices/probability"))
(declaim (optimize (sb-cover:store-coverage-data 0)))
(ql:quickload (list "hyperlattices/test" "hyperlattices/probability/test") :silent t)
(cl-falsify:run 'hyperlattices-test:all)
(cl-falsify:run 'hyperlattices/probability-test:all)
(sb-cover:report (merge-pathnames "coverage/" (uiop:getcwd)))
(uiop:quit 0)
