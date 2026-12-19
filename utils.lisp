(defpackage #:aoc.utils
  (:documentation "Utilities for Advent of Code.")
  (:use #:cl)
  (:local-nicknames (#:a #:alexandria) (#:q #:queue))
  (:export
   #:count-digits
   #:detect-cycle
   #:power-of-2-p
   #:with-memoization
   #:define-memo-function
   #:position-2d
   #:2d-array->list
   #:list->queue
   #:parse-all-integers
   #:transpose
   #:arithmetic-sum
   #:moebius
   #:bit-vector->integer
   #:extended-gcd
   #:modular-inverse
   #:modular-expt
   #:number-not-invertible-in-modulo
   #:chinese-remainder-theorem
   #:define-test))

(in-package #:aoc.utils)

(defun count-digits (number &optional (base 10))
  "Return the number of digits needed to represent NUMBER in base BASE."
  (declare (type (integer 0) number)
           (type (integer 2) base))
  (cond ((zerop number) 1)
        ((= base 2) (integer-length number))
        (t (loop until (zerop number)
                 do (setf number (floor number base))
                 count 1))))

(defun detect-cycle (function initial-value &key (test #'eql))
  "Find a cycle in the sequence of iterated FUNCTION values, starting at
INITIAL-VALUE using Brent's algorithm. Equality is checked by the
function TEST. Return as multiple values the length of the cycle, the
index at which the cycle starts and the first value in the cycle."
  (let (power lambda mu tortoise hare start-value)
    (loop initially (setf power 1
                          lambda 1
                          tortoise initial-value
                          hare (funcall function initial-value))
          until (funcall test tortoise hare)
          when (= power lambda)
            do (setf tortoise hare
                     power (ash power 1)
                     lambda 0)
          do (setf hare (funcall function hare))
             (incf lambda))
    (loop initially (setf tortoise initial-value
                          hare initial-value)
          repeat lambda
          do (setf hare (funcall function hare)))
    (loop initially (setf mu 0)
          until (funcall test tortoise hare)
          do (setf tortoise (funcall function tortoise)
                   hare (funcall function hare))
             (incf mu)
          finally (setf start-value tortoise))
    (values lambda mu start-value)))

(defun power-of-2-p (n)
  "Check if N is equal to 2 to the power of some natural number."
  (declare (type (integer 0) n))
  (= 1 (logcount n)))

(defmacro with-memoization ((hash-table &rest key-forms) &body body)
  "Memoize the results of BODY into HASH-TABLE under the key obtained by
 evaluating KEY-FORMS (directly if a single form, or as a list if
 multiple). If BODY exits by means of a non-local transfer of control,
 nothing is cached."
  (assert key-forms () "WITH-MEMOIZATION requires at least one key form.")
  (a:with-gensyms (table key value found-p)
    (let ((key-expr (if (rest key-forms)
                        `(list ,@key-forms)
                        (first key-forms))))
      `(let ((,table ,hash-table)
             (,key ,key-expr))
         (multiple-value-bind (,value ,found-p)
             (gethash ,key ,table)
           (if ,found-p
               ,value
               (setf (gethash ,key ,table)
                     (progn ,@body))))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun lambda-list-variables (lambda-list)
    "Return the parameter variables bound by ordinary LAMBDA-LIST."
    (multiple-value-bind (required optional rest keys allow-other-keys aux)
        (a:parse-ordinary-lambda-list lambda-list)
      (declare (ignore allow-other-keys))
      (append required
              (mapcar #'first optional)
              (when rest (list rest))
              (mapcar #'cadar keys)
              (mapcar #'first aux)))))

(defmacro define-memo-function ((name lambda-list &rest key-forms) &body body)
  "Define a memoized function NAME. If KEY-FORMS are provided, they form
the cache key; otherwise all parameters in LAMBDA-LIST are used.
Re-evaluating this form resets the memoization table."
  (multiple-value-bind (forms declarations docstring)
      (a:parse-body body :documentation t)
    (let ((keys (or key-forms (lambda-list-variables lambda-list))))
      (a:with-gensyms (table)
        `(let ((,table (make-hash-table :test #'equal)))
           (defun ,name ,lambda-list
             ,@(when docstring (list docstring))
             ,@declarations
             (with-memoization (,table ,@keys)
               ,@forms)))))))

(defun position-2d (item array &key (test #'eql))
  "Find the first position in ARRAY which is equal to ITEM as defined by
TEST. ARRAY is a two-dimensional array. Return the two indices of the
occurrence as multiple values."
  (declare (type (array * (* *)) array))
  (destructuring-bind (m n) (array-dimensions array)
    (dotimes (i m)
      (dotimes (j n)
        (when (funcall test item (aref array i j))
          (return-from position-2d (values i j)))))))

(defun 2d-array->list (array)
  "Convert a two-dimensional array into a list of lists by rows."
  (declare (type (array * (* *)) array))
  (destructuring-bind (m n) (array-dimensions array)
    (loop for i below m
          collect (loop for j below n
                        collect (aref array i j)))))

(defun list->queue (list)
  "Create a queue with the elements of LIST."
  (let ((q (q:make-queue (length list))))
    (dolist (item list q)
      (q:enqueue q item))))

(defun parse-all-integers (string &key (start 0) (end (length string)) (radix 10))
  "Parse all the integers in STRING ignoring other contents and return
them in a list."
  (declare (type string string))
  (loop while (< start end)
        for (parse next-start) = (multiple-value-list
                                  (parse-integer
                                   string
                                   :start start
                                   :end end
                                   :radix radix
                                   :junk-allowed t))
        if parse
          collect it and do (setf start next-start)
        else
          do (incf start)))

(defun transpose (matrix)
  "Return the transpose of the list of lists MATRIX."
  (apply #'mapcar #'list matrix))

(defun arithmetic-sum (start end &optional (step 1))
  "Compute the sum of the arithmetic series from START to END with common
difference STEP."
  (declare (type integer start end step))
  (assert (/= step 0) (step) "STEP must be non-zero.")
  (if (or (and (plusp step) (> start end))
          (and (minusp step) (< start end)))
      0
      (let* ((count (1+ (truncate (- end start) step)))
             (last-term (+ start (* (1- count) step))))
        (/ (* count (+ start last-term)) 2))))

(defun moebius (n)
  "Compute the Moebius function of N."
  (declare (type (integer 1) n))
  (loop with sign = 1
        for d from 2 while (<= (* d d) n)
        when (zerop (mod n d))
          do (setf n (/ n d)
                   sign (- sign))
             (when (zerop (mod n d))
               (return 0))
        finally (return (if (> n 1) (- sign) sign))))

(defun bit-vector->integer (bit-vector &key (start 0) (end (length bit-vector)))
  "Convert the bit-vector BIT-VECTOR from START to END (not included) to
the corresponding integer."
  (declare (type bit-vector bit-vector))
  (loop with result = 0
        for i from start below end
        do (setf result (+ (* 2 result) (bit bit-vector i)))
        finally (return result)))

(defun modular-expt (base power modulus)
  "Return BASE raised to the POWER modulo MODULUS."
  (declare (type integer base power modulus))
  (cond ((= modulus 1) 0)
        ((minusp power)
         (modular-expt (modular-inverse base modulus) (- power) modulus))
        (t
         (loop with result = 1
               with base = (mod base modulus)
               while (plusp power)
               when (oddp power)
                 do (setf result (mod (* result base) modulus))
               do (setf power (ash power -1)
                        base (mod (* base base) modulus))
               finally (return result)))))

(defun extended-gcd (a b)
  "Compute the greatest common divisor and the coefficients of Bezout's
identity for two numbers A and B using the Extended Euclidean
Algorithm."
  (declare (type integer a b))
  (loop with old-rem = a
        with rem = (abs b)
        with old-bez-s = 1
        with bez-s = 0
        with bez-t = 0
        with quotient
        with new-rem
        until (zerop rem) do
          (multiple-value-setq (quotient new-rem) (floor old-rem rem))
          (psetf old-rem rem
                 rem new-rem
                 old-bez-s bez-s
                 bez-s (- old-bez-s (* quotient bez-s)))
        finally (unless (zerop b)
                  (setf bez-t (floor (- old-rem (* a old-bez-s)) b)))
                (return (values old-rem old-bez-s bez-t))))

(defun modular-inverse (number modulus)
  "Compute the inverse of NUMBER modulo MODULUS."
  (declare (type integer number modulus))
  (multiple-value-bind (gcd a-coeff m-coeff) (extended-gcd number modulus)
    (declare (ignorable m-coeff))
    (if (= gcd 1)
        (mod a-coeff modulus)
        (error 'number-not-invertible-in-modulo
               :number number
               :modulus modulus))))

(define-condition number-not-invertible-in-modulo (arithmetic-error)
  ((number
    :initarg :number
    :reader number-not-invertible-in-modulo-number)
   (modulus
    :initarg :modulus
    :reader number-not-invertible-in-modulo-modulus))
  (:default-initargs
   :number (a:required-argument :number)
   :modulus (a:required-argument :modulus))
  (:report
   (lambda (condition stream)
     (with-slots (number modulus) condition
       (format stream "~a is not invertible modulo ~a." number modulus)))))

(defun chinese-remainder-theorem (terms moduli)
  "Apply the Chinese Remainder Theorem to solve the system of
congruences given by TERMS and MODULI and return the smallest positive
integer solution."
  (declare (type vector terms moduli))
  (assert
   (= (length terms) (length moduli)) (terms moduli)
   "TERMS vector ~a and MODULI vector ~a have different lengths." terms moduli)
  (let* ((n (reduce #'* moduli))
         (m (map 'vector (lambda (r) (/ n r)) moduli))
         (y (map 'vector #'modular-inverse m moduli)))
    (loop with result = 0
          for b across terms
          for k across m
          for i across y
          do (setf result (mod (+ result (mod (* b k i) n)) n))
          finally (return result))))

(defmacro define-test (&body comparators)
  "Define a test with expected results for parts of the problem.
The day and hence the name of said day's function are inferred from
the name of the current package as per convention."
  (let* ((package-name (package-name *package*))
         (dotloc (position #\. package-name))
         (year-string (subseq package-name (- dotloc 4) dotloc))
         (day-string (subseq package-name (1+ dotloc)))
         (test-name (format nil "~a.~a" year-string day-string))
         (day-function-symbol (find-symbol (format nil "DAY~a" day-string))))
    `(parachute:define-test ,test-name
       ,(if (rest comparators)
            `(parachute:is-values (,day-function-symbol)
               ,@comparators)
            ;; Extract COMP and EXPECT from ((COMP EXPECT)).
            `(parachute:is ,(caar comparators) ,(cadar comparators)
                           (,day-function-symbol))))))

(defclass timing-report (parachute:plain) ())

(defmethod parachute:summarize :after ((report timing-report))
  (let* ((test-results (remove-if-not
                        (lambda (r)
                          (and (typep r 'parachute:test-result)
                               (parachute:duration r)))
                        (parachute:results report)))
         (slowest (sort test-results #'> :key #'parachute:duration)))
    (format t "~&~%;; Top 5 slowest tests:~%")
    (dotimes (i (min 5 (length slowest)))
      (let* ((r (aref slowest i))
             (test (parachute:expression r)))
        (format t "  ~,3fs  ~a::~a~%"
                (parachute:duration r)
                (package-name (parachute:home test))
                (parachute:name test))))))
