(defpackage #:aoc2021.18
  (:documentation "Snailfish.")
  (:use #:cl #:aoc.utils))

(in-package #:aoc2021.18)

(defun read-snailfish-numbers (&optional (path #p"2021/inputs/day18.txt"))
  (let ((filename (asdf:system-relative-pathname :advent-of-code path)))
    (mapcar #'parse-snailfish-number (uiop:read-file-lines filename))))

(defun parse-snailfish-number (string)
  (loop with depth = 0
        with i = 0
        with len = (length string)
        while (< i len)
        for ch = (char string i)
        if (char= ch #\[)
          do (incf depth) (incf i)
        else if (char= ch #\])
               do (decf depth) (incf i)
        else if (digit-char-p ch)
               collect (multiple-value-bind (num next-i)
                           (parse-integer string :start i :junk-allowed t)
                         (setf i next-i)
                         (cons depth num))
        else
          do (incf i)))

(defun try-explode (snum)
  (loop for prev = nil then (car curr)
        for curr on snum
        for (d . left) = (car curr)
        when (>= d 5)
          do (let ((right (cdadr curr))
                   (next (cddr curr)))
               (when prev (incf (cdr prev) left))
               (when next (incf (cdar next) right))
               (setf (car curr) (cons (1- d) 0)
                     (cdr curr) next))
             (return t)))

(defun try-split (snum)
  (loop for curr on snum
        for (d . val) = (car curr)
        when (>= val 10)
          do (multiple-value-bind (q r) (floor val 2)
               (setf (car curr) (cons (1+ d) q)
                     (cdr curr) (cons (cons (1+ d) (+ q r)) (cdr curr))))
             (return t)))

(defun sreduce (snum)
  (loop while (or (try-explode snum) (try-split snum))
        finally (return snum)))

(defun s+ (n1 n2)
  (sreduce (nconc (loop for (d . v) in n1 collect (cons (1+ d) v))
                  (loop for (d . v) in n2 collect (cons (1+ d) v)))))

(defun smagnitude (snum)
  (let ((stack '()))
    (dolist (cell snum (cdar stack))
      (push cell stack)
      (loop while (and (cdr stack) (= (caar stack) (caadr stack)))
            do (let ((right (pop stack))
                     (left (pop stack)))
                 (push (cons (1- (car left))
                             (+ (* 3 (cdr left)) (* 2 (cdr right))))
                       stack))))))

(defun day18 (&aux (snums (read-snailfish-numbers)))
  (values (smagnitude (reduce #'s+ snums))
          (loop for (n1 . remaining) on snums
                maximize (loop for n2 in remaining
                               maximize (smagnitude (s+ n1 n2))
                               maximize (smagnitude (s+ n2 n1))))))

(define-test (= 4235) (= 4659))
