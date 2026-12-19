(defpackage #:aoc2025.02
  (:documentation "Gift Shop.")
  (:use #:cl #:aoc.utils))

(in-package #:aoc2025.02)

(defun read-intervals (&optional (path #p"2025/inputs/day02.txt"))
  (let ((filename (asdf:system-relative-pathname :advent-of-code path))
        result)
    (ppcre:do-register-groups ((#'parse-integer a b))
        ("(\\d+)-(\\d+)" (uiop:read-file-string filename) result)
      (push (list a b) result))))

(defun sum-periodic (lo hi len d)
  (let* ((mult (/ (1- (expt 10 len)) (1- (expt 10 d))))
         (p-lo (max (expt 10 (1- d)) (ceiling lo mult)))
         (p-hi (min (1- (expt 10 d)) (floor hi mult))))
    (* mult (arithmetic-sum p-lo p-hi))))

(defun interval-sum-exactly-two-repeats (a b)
  (loop for len from (count-digits a) to (count-digits b)
        when (evenp len)
          sum (sum-periodic a b len (/ len 2))))

(defun interval-sum-any-repeats (a b)
  (loop for len from (count-digits a) to (count-digits b)
        sum (loop for k from 2 to len
                  when (zerop (mod len k))
                    sum (* (- (moebius k)) (sum-periodic a b len (/ len k))))))

(defun sum-invalid (interval-fn intervals)
  (loop for (a b) in intervals
        sum (funcall interval-fn a b)))

(defun day02 (&aux (intervals (read-intervals)))
  (values (sum-invalid #'interval-sum-exactly-two-repeats intervals)
          (sum-invalid #'interval-sum-any-repeats intervals)))

(define-test (= 15873079081) (= 22617871034))
