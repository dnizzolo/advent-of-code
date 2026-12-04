(defpackage #:aoc2026.03
  (:documentation "Foggy Forest.")
  (:use #:cl #:aoc.utils))

(in-package #:aoc2026.03)

(defun read-trees (&optional (relative-pathname #p"2026/inputs/day03.txt"))
  (let* ((filename (asdf:system-relative-pathname :advent-of-code relative-pathname))
         (lines (uiop:read-file-lines filename)))
    (make-array (list (length lines) (length (first lines)))
                :initial-contents lines)))

(defun count-squares (grid &optional aligned-only-p &aux (squares 0))
  (destructuring-bind (rows cols) (array-dimensions grid)
    (dotimes (i rows squares)
      (dotimes (j cols)
        (when (char= (aref grid i j) #\#)
          (loop for l from i below (if aligned-only-p (1+ i) rows)
                do (loop for k from (1+ j) below cols
                         when (char= (aref grid l k) #\#)
                           do (let* ((di (- l i)) (dj (- k j))
                                     (x (+ i dj)) (y (- j di))
                                     (z (+ x di)) (w (+ y dj)))
                                (when (and
                                       (array-in-bounds-p grid x y)
                                       (array-in-bounds-p grid z w)
                                       (char= (aref grid x y) #\#)
                                       (char= (aref grid z w) #\#))
                                  (incf squares))))))))))

(defun day03 (&aux (grid (read-trees)))
  (values (count-squares grid t) (count-squares grid)))

(define-test (= 281) (= 944))
