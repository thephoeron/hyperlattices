;;;; root-two.lisp -- exact numbers with the root of 2

;;;; Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See hyperlattices/LICENSE for more information.
;;;;
;;;; The numbers p + q r, for r the positive root of 2 and complex rationals p and q, are a
;;;; field, the one that the eighth root of unity (1 + i) r / 2 gives. They are here as the
;;;; numbers of Common Lisp, when q is 0, and as instances of ROOT-TWO-NUMBER otherwise, as a
;;;; complex rational with no imaginary part is a rational. So each number has one form, and
;;;; the generic functions EXACT-SUM, EXACT-PRODUCT and so on take both kinds.

(in-package #:hyperlattices/root-two)

(defclass root-two-number ()
  ((rational-part :initarg :rational-part :reader exact-rational-part
                  :documentation "The rational or complex rational p.")
   (root-part :initarg :root-part :reader exact-root-part
              :documentation "The rational or complex rational q, which is not 0."))
  (:documentation "The number p + q r, for the positive root r of 2 and rationals or complex
rationals p and q, with q other than 0. Make instances with MAKE-ROOT-TWO-NUMBER."))

(defun %exact (number)
  "NUMBER, or a TYPE-ERROR when it is a float."
  ;; Clasp takes a complex float for a (COMPLEX RATIONAL), so ask for a part.
  (if (or (rationalp number)
          (and (complexp number) (rationalp (realpart number))))
      number
      (error 'type-error :datum number :expected-type '(or rational (complex rational)))))

(defun make-root-two-number (rational-part root-part)
  "The number RATIONAL-PART + ROOT-PART times the root of 2, for two rationals or complex
rationals. It is RATIONAL-PART itself when ROOT-PART is 0."
  (%exact rational-part)
  (if (zerop (%exact root-part))
      rational-part
      (make-instance 'root-two-number :rational-part rational-part :root-part root-part)))

(defmethod exact-rational-part ((number number))
  "The number itself."
  (%exact number))

(defmethod exact-root-part ((number number))
  "There is none."
  (%exact number)
  0)

(defmethod print-object ((number root-two-number) stream)
  "Print the sum, with SQRT(2) for the root."
  (print-unreadable-object (number stream)
    (let ((p (exact-rational-part number))
          (q (exact-root-part number)))
      (unless (eql p 0)
        (format stream "~S~:[~;+~]" p (or (complexp q) (plusp q))))
      (format stream "~S*sqrt(2)" q))))

(defmethod make-load-form ((number root-two-number) &optional environment)
  "The two parts say everything."
  (declare (ignore environment))
  `(make-root-two-number ,(exact-rational-part number) ,(exact-root-part number)))

;;; Sums and products

(defmethod exact-sum ((x number) (y number))
  "The sum of Common Lisp."
  (+ (%exact x) (%exact y)))

(defun %sum-of-parts (x y sign)
  "X + SIGN Y, part by part, for SIGN 1 or -1."
  (make-root-two-number (+ (exact-rational-part x) (* sign (exact-rational-part y)))
                        (+ (exact-root-part x) (* sign (exact-root-part y)))))

(defmethod exact-sum ((x root-two-number) y)
  "Part by part."
  (%sum-of-parts x y 1))

(defmethod exact-sum (x (y root-two-number))
  "Part by part."
  (%sum-of-parts x y 1))

(defmethod exact-difference ((x number) (y number))
  "The difference of Common Lisp."
  (- (%exact x) (%exact y)))

(defmethod exact-difference ((x root-two-number) y)
  "Part by part."
  (%sum-of-parts x y -1))

(defmethod exact-difference (x (y root-two-number))
  "Part by part."
  (%sum-of-parts x y -1))

(defun %product-of-parts (x y)
  "(p + q r) (s + t r) = p s + 2 q t + (p t + q s) r."
  (let ((p (exact-rational-part x))
        (q (exact-root-part x))
        (s (exact-rational-part y))
        (u (exact-root-part y)))
    (make-root-two-number (+ (* p s) (* 2 q u))
                          (+ (* p u) (* q s)))))

(defmethod exact-product ((x number) (y number))
  "The product of Common Lisp."
  (* (%exact x) (%exact y)))

(defmethod exact-product ((x root-two-number) y)
  "Multiply out."
  (%product-of-parts x y))

(defmethod exact-product (x (y root-two-number))
  "Multiply out."
  (%product-of-parts x y))

(defmethod exact-quotient ((x number) (y number))
  "The quotient of Common Lisp."
  (/ (%exact x) (%exact y)))

(defmethod exact-quotient ((x root-two-number) (y number))
  "Divide both parts."
  (make-root-two-number (/ (exact-rational-part x) (%exact y))
                        (/ (exact-root-part x) y)))

(defmethod exact-quotient (x (y root-two-number))
  "Make the denominator p + q r rational with p - q r. The product p p - 2 q q of both is not 0,
since 2 is no square of a complex rational."
  (let* ((p (exact-rational-part y))
         (q (exact-root-part y))
         (norm (- (* p p) (* 2 q q))))
    (exact-quotient (exact-product x (make-root-two-number p (- q))) norm)))

(defmethod exact-conjugate ((x number))
  "The conjugate of Common Lisp."
  (conjugate (%exact x)))

(defmethod exact-conjugate ((x root-two-number))
  "The root of 2 is real."
  (make-root-two-number (conjugate (exact-rational-part x)) (conjugate (exact-root-part x))))

;;; Order

(defmethod exact-equal-p ((x number) (y number))
  "= of Common Lisp."
  (= (%exact x) (%exact y)))

(defun %equal-parts-p (x y)
  "True when both parts of X are those of Y. The root of 2 is no complex rational, so only then
the numbers are equal."
  (and (= (exact-rational-part x) (exact-rational-part y))
       (= (exact-root-part x) (exact-root-part y))))

(defmethod exact-equal-p ((x root-two-number) y)
  "Compare both parts."
  (%equal-parts-p x y))

(defmethod exact-equal-p (x (y root-two-number))
  "Compare both parts."
  (%equal-parts-p x y))

(defmethod exact-sign ((x number))
  "SIGNUM of a rational."
  (check-type x rational)
  (signum x))

(defmethod exact-sign ((x root-two-number))
  "The sign of the part with the larger square, when the two have different signs."
  (let ((p (exact-rational-part x))
        (q (exact-root-part x)))
    (check-type p rational "a real number")
    (check-type q rational "a real number")
    (cond ((minusp (* p q))
           (if (> (* p p) (* 2 q q)) (signum p) (signum q)))
          (t (signum q)))))

(defmethod exact-less-p ((x number) (y number))
  "< of Common Lisp."
  (check-type x rational)
  (check-type y rational)
  (< x y))

(defmethod exact-less-p ((x root-two-number) y)
  "Look at the sign of the difference."
  (minusp (exact-sign (exact-difference x y))))

(defmethod exact-less-p (x (y root-two-number))
  "Look at the sign of the difference."
  (minusp (exact-sign (exact-difference x y))))

(defmethod exact-floor ((x number))
  "FLOOR of Common Lisp."
  (check-type x rational)
  (floor x))

(defmethod exact-floor ((x root-two-number))
  "For x = (a + b r) / d with integers a, b and d > 0, the floor of x is that of
(a + floor(b r)) / d, and b r is no integer."
  (let ((p (exact-rational-part x))
        (q (exact-root-part x)))
    (check-type p rational "a real number")
    (check-type q rational "a real number")
    (let* ((d (lcm (denominator p) (denominator q)))
           (a (* d p))
           (b (* d q))
           (root (isqrt (* 2 b b)))
           (floor (floor (+ a (if (plusp b) root (- -1 root))) d)))
      (values floor (exact-difference x floor)))))

;;; Floats

(defun %real-float (x prototype)
  "The real number X as a float of the format of PROTOTYPE."
  (let ((digits (+ 2 (float-digits prototype)))
        (sign (exact-sign x)))
    (if (zerop sign)
        (float 0 prototype)
        ;; Whole numbers of a unit so small that DIGITS binary digits are left, though the two
        ;; parts may nearly cancel.
        (loop with size = (exact-product sign x)
              for shift = digits then (* 2 shift)
              for whole = (values (exact-floor (exact-product size (expt 2 shift))))
              when (>= (integer-length whole) digits)
                return (* sign (float (/ whole (expt 2 shift)) prototype))))))

(defmethod exact-float ((x number) &optional (prototype 1d0))
  "COERCE of Common Lisp."
  (if (complexp (%exact x))
      (complex (float (realpart x) prototype) (float (imagpart x) prototype))
      (float x prototype)))

(defmethod exact-float ((x root-two-number) &optional (prototype 1d0))
  "Take as many digits as the difference of the two parts needs."
  (let ((p (exact-rational-part x))
        (q (exact-root-part x)))
    (if (or (complexp p) (complexp q))
        (complex (%real-float (make-root-two-number (realpart p) (realpart q)) prototype)
                 (%real-float (make-root-two-number (imagpart p) (imagpart q)) prototype))
        (%real-float x prototype))))
