;;;; .github/ci/run-tests.lisp

;;;; Load hyperlattices, hyperlattices/probability and their cl-falsify
;;;; suites from this checkout through Quicklisp and run both suites.  Print
;;;; HYPERLATTICES-TESTS-PASSED and exit 0 only when it passes; exit 1
;;;; on any test failure or error.  The workflow looks for the line as well
;;;; as the exit code, because on ECL an internal error can end the run with
;;;; exit code 0.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))

(format t "~&IMPLEMENTATION: ~A ~A~%"
        (lisp-implementation-type) (lisp-implementation-version))

(push (uiop:getcwd) asdf:*central-registry*)

(handler-case
    (progn
      (ql:quickload (list "hyperlattices/test" "hyperlattices/probability/test"))
      (asdf:test-system "hyperlattices")
      (asdf:test-system "hyperlattices/probability")
      (format t "~&HYPERLATTICES-TESTS-PASSED~%")
      (finish-output)
      (uiop:quit 0))
  (serious-condition (condition)
    (format *error-output* "~&Test run failed: ~S: ~A~%" (type-of condition) condition)
    (finish-output *error-output*)
    (uiop:quit 1)))
