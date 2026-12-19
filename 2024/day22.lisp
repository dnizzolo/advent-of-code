(defpackage #:aoc2024.22
  (:documentation "Monkey Market.")
  (:local-nicknames (#:a #:alexandria))
  (:use #:cl #:aoc.utils))

(in-package #:aoc2024.22)

(defun read-initial-numbers (&optional (path #p"2024/inputs/day22.txt"))
  (let ((filename (asdf:system-relative-pathname :advent-of-code path)))
    (mapcar #'parse-integer (uiop:read-file-lines filename))))

(declaim (inline tick))
(defun tick (number)
  (declare (type fixnum number))
  (setf number (logand #xffffff (logxor number (ash number 6)))
        number (logand #xffffff (logxor number (ash number -5)))
        number (logand #xffffff (logxor number (ash number 11)))))

(defun day22 (&aux
                (numbers (read-initial-numbers))
                (totals (make-array 130321
                                    :element-type 'fixnum
                                    :initial-element 0))
                (seen (make-array 130321
                                  :element-type 'fixnum
                                  :initial-element 0))
                (part-1 0))
  (loop for initial in numbers
        for buyer-id from 1
        do (let ((secret initial)
                 (previous-price (mod initial 10))
                 (pattern 0))
             (declare (type fixnum secret previous-price pattern buyer-id))
             (dotimes (step 2000)
               ;; Generate the next secret number.
               (setf secret (tick secret))
               ;; Calculate the new price and its change.
               (let* ((price (mod secret 10))
                      (change (+ (- price previous-price) 9)))
                 (declare (type fixnum price change))
                 ;; Update the rolling four-change pattern.
                 (setf pattern
                       (mod (+ (* pattern 19) change) 130321))
                 ;; After four changes, record the price
                 ;; if this buyer hasn't encountered the pattern.
                 (when (>= step 3)
                   (unless (= (aref seen pattern) buyer-id)
                     (setf (aref seen pattern) buyer-id)
                     (incf (aref totals pattern) price)))
                 (setf previous-price price)))
             ;; Part 1: the 2000th secret number.
             (incf part-1 secret)))
  ;; Return both answers.
  (values part-1 (reduce #'max totals)))

(define-test (= 15303617151) (= 1727))
