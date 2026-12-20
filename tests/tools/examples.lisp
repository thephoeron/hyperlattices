;;;; tests/tools/examples.lisp

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.

;;;; Runs every example in docs/ and compares what it returns with what
;;;; the page says.  From the repository root, on SBCL:
;;;;   sbcl --non-interactive --no-userinit --load tests/tools/examples.lisp
;;;; runs each page in a fresh SBCL of its own, prints each example whose
;;;; result differs from the page, and exits 1 if any does.
;;;;
;;;; An example is a form in a ```lisp block.  Its expected result is the
;;;; comment after it (";; => VALUES", ";; signals CONDITION: MESSAGE",
;;;; ";; warning: MESSAGE"), or, in a block with no "=>", the plain text
;;;; after it up to the next blank line.  A form with neither is run for
;;;; its effect alone.  Whitespace is compared as a single space, so
;;;; wrapped lines match; multiple values are separated by ", " after
;;;; "=>" and by a line break in plain text.  A comment that is prose and
;;;; not a result is reported as a difference, for a person to read.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(push (uiop:getcwd) asdf:*central-registry*)

(defpackage #:hyperlattices/examples (:use #:cl))
(in-package #:hyperlattices/examples)

(defvar *differences* 0)

;;; ------------------------------------------------------------------
;;; Reading a page

(defun lisp-blocks (file)
  "A list of (LINE . TEXT) for each ```lisp block of FILE."
  (with-open-file (in file :external-format :utf-8)
    (loop with blocks = '() and lines = nil and start = 0
          for line = (read-line in nil)
          for number from 1
          while line
          do (cond ((and (null lines) (string= (string-trim " " line) "```lisp"))
                    (setf lines (list "") start (1+ number)))
                   ((and lines (string= (string-trim " " line) "```"))
                    (push (cons start (format nil "~{~A~^~%~}" (cdr (reverse lines)))) blocks)
                    (setf lines nil))
                   (lines (push line lines)))
          finally (return (nreverse blocks)))))

(defun blank-line-p (text start end)
  (every (lambda (c) (member c '(#\Space #\Tab))) (subseq text start end)))

(defun line-end (text position)
  (or (position #\Newline text :start position) (length text)))

(defun skip-space (text position)
  "The position of the next character of TEXT that is not whitespace."
  (or (position-if-not (lambda (c) (member c '(#\Space #\Tab #\Newline))) text :start position)
      (length text)))

(defun comment-text (line)
  "LINE without its leading semicolons and spaces."
  (string-trim " " (string-left-trim "; " (string-trim " " line))))

(defun examples (text)
  "A list of (FORM-TEXT FORM EXPECTED) for the forms of TEXT, a block.
EXPECTED is NIL, (:comment STRING) or (:plain STRING)."
  (let ((arrows (search "=>" text))
        (position 0)
        (result '()))
    (loop
      ;; Skip blank space and whole-line comments before a form.
      (setf position (skip-space text position))
      (loop while (and (< position (length text)) (char= (char text position) #\;))
            do (setf position (skip-space text (line-end text position))))
      (when (>= position (length text)) (return (nreverse result)))
      (let ((form nil) (end 0))
        ;; READ-PRESERVING-WHITESPACE, so the line break after a form is
        ;; left for the result below it.
        (with-input-from-string (in text :start position :index end)
          (setf form (read-preserving-whitespace in t)))
        (let ((form-text (subseq text position end))
              (expected '())
              (plain nil)
              (here end))
          ;; The comment on the form's own last line, then whole comment
          ;; lines below it.
          (let ((rest-start (skip-space text here)))
            (when (and (< rest-start (line-end text here)) (char= (char text rest-start) #\;))
              (push (comment-text (subseq text rest-start (line-end text here))) expected)
              (setf here (line-end text here))))
          (loop
            (when (>= here (length text)) (return))
            (let* ((line-start (1+ here))
                   (line-stop (line-end text (min line-start (length text)))))
              (when (or (> line-start (length text)) (blank-line-p text line-start line-stop))
                (return))
              (let ((line (string-trim " " (subseq text line-start line-stop))))
                (cond ((char= (char line 0) #\;)
                       (push (comment-text line) expected)
                       (setf here line-stop))
                      ((and (not arrows) (null expected))
                       ;; Plain output: the rest of the paragraph.
                       (let ((stop (or (search (format nil "~%~%") text :start2 line-start)
                                       (length text))))
                         (setf plain (subseq text line-start stop) here stop))
                       (return))
                      (t (return))))))
          (push (list form-text form
                      (cond (plain (list :plain plain))
                            (expected (list :comment (format nil "~{~A~^ ~}" (reverse expected))))))
                result)
          (setf position here))))))

;;; ------------------------------------------------------------------
;;; Running an example

(defun squeeze (string)
  "STRING with each run of whitespace made one space, trimmed."
  (with-output-to-string (out)
    (let ((space nil) (started nil))
      (loop for c across string
            do (if (member c '(#\Space #\Tab #\Newline))
                   (setf space t)
                   (progn (when (and space started) (write-char #\Space out))
                          (write-char c out)
                          (setf space nil started t)))))))

(defun run-example (form)
  "What evaluating FORM shows: (WARNINGS OUTPUT VALUES-OR-NIL CONDITION-OR-NIL)."
  (let ((warnings '()) (values nil) (condition nil))
    (let ((output
            (with-output-to-string (*standard-output*)
              (handler-case
                  (handler-bind ((warning (lambda (w)
                                            (push (princ-to-string w) warnings)
                                            (muffle-warning w))))
                    (setf values (multiple-value-list (eval form))))
                (error (c) (setf condition c))))))
      (list (reverse warnings) output values condition))))

(defun shown (result separator)
  "RESULT, from RUN-EXAMPLE, as text a page would show."
  (destructuring-bind (warnings output values condition) result
    (squeeze
     (with-output-to-string (out)
       (dolist (w warnings) (format out "warning: ~A " w))
       (when (plusp (length output)) (format out "~A " output))
       (if condition
           (format out "signals ~A: ~A" (symbol-name (type-of condition)) condition)
           (progn
             (when (string= separator ", ") (write-string "=> " out))
             (loop for (v . more) on values
                   do (prin1 v out)
                      (when more (write-string separator out)))))))))

(defun defined-name (form want)
  "The variable FORM defines, when FORM is a DEFPARAMETER or DEFVAR and
WANT, the result the page shows, starts with that variable's name and
\" => \": the page shows the variable's value."
  (when (and (consp form) (member (first form) '(defparameter defvar)))
    (let ((prefix (format nil "~A => " (symbol-name (second form)))))
      (when (and (> (length want) (length prefix))
                 (string-equal prefix want :end2 (length prefix)))
        (second form)))))

(defun check-page (file)
  "Run every example of FILE; print each difference.  The number of
differences."
  (let ((*package* (make-package (gensym "EXAMPLES") :use '(#:cl #:hyperlattices)))
        (*print-pretty* nil)
        (checked 0) (differences 0))
    (dolist (block (lisp-blocks file))
      (dolist (example (examples (cdr block)))
        (destructuring-bind (form-text form expected) example
          (let ((result (run-example form)))
            (when expected
              (incf checked)
              (let* ((want (squeeze (second expected)))
                     (named (defined-name form want))
                     (result (if named
                                 (list '() "" (list (symbol-value named)) nil)
                                 result))
                     (want (if named (subseq want (1+ (length (symbol-name named)))) want))
                     (got (shown result (if (eq (first expected) :plain) (string #\Newline) ", "))))
                (unless (or (string= want got)
                            ;; Values one to a line: "=> A B" for "=> A, B".
                            (and (eq (first expected) :comment) (null (fourth result))
                                 (string= want (concatenate 'string "=> " (shown result (string #\Newline))))))
                  (incf differences)
                  (format t "~&~%~A, block at line ~D:~%  ~A~%  page:    ~A~%  library: ~A~%"
                          (file-namestring file) (car block) (squeeze form-text) want got))))
            (when (and (null expected) (fourth result))
              (incf differences)
              (format t "~&~%~A, block at line ~D:~%  ~A~%  signals ~A, which the page doesn't show~%"
                      (file-namestring file) (car block) (squeeze form-text) (fourth result)))))))
    (format t "~&~A: ~D results checked, ~D differ.~%" (file-namestring file) checked differences)
    differences))

;;; ------------------------------------------------------------------
;;; One fresh SBCL per page

(defun child (file)
  "Run FILE's examples in a fresh SBCL.  Its number of differences."
  (let* ((form (format nil "(progn (setf hyperlattices/examples::*differences* (hyperlattices/examples::check-page ~S)) (finish-output) (uiop:quit (min 99 hyperlattices/examples::*differences*)))"
                       (namestring file)))
         (process (sb-ext:run-program (first sb-ext:*posix-argv*)
                                      (list "--non-interactive" "--no-userinit"
                                            "--eval" "(defvar cl-user::*examples-child* t)"
                                            "--load" "tests/tools/examples.lisp"
                                            "--eval" form)
                                      :search t :output t :error nil)))
    (sb-ext:process-exit-code process)))

(if (boundp 'cl-user::*examples-child*)
    (asdf:load-system "hyperlattices")
    (let ((total 0))
      (dolist (file (directory (merge-pathnames "docs/*.md" (uiop:getcwd))))
        (incf total (child file)))
      (format t "~&~%~:[~D example~:P differ from the pages~;Every example matches its page~].~%"
              (zerop total) total)
      (uiop:quit (if (zerop total) 0 1))))
