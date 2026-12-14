(defpackage #:aoc2025.04
  (:documentation "Printing Department.")
  (:local-nicknames (#:s #:serapeum))
  (:use #:cl #:aoc.utils))

(in-package #:aoc2025.04)

(defun read-diagram (&optional (relative-pathname #p"2025/inputs/day04.txt"))
  (let ((filename (asdf:system-relative-pathname :advent-of-code relative-pathname)))
    (with-open-file (in filename)
      (loop with grid = (make-hash-table :test #'equal)
            for line = (read-line in nil)
            for i from 0
            while line
            do (loop for j from 0
                     for c across line
                     when (char= c #\@)
                       do (setf (gethash (cons i j) grid) t))
            finally (return grid)))))

(defun tick (grid)
  (loop with new-grid = (make-hash-table :test #'equal)
        for (i . j) being the hash-keys of grid
        when (>= (loop for (ni nj) in (list (list (1+ i) j) (list (1- i) j)
                                            (list i (1+ j)) (list i (1- j))
                                            (list (1+ i) (1+ j)) (list (1+ i) (1- j))
                                            (list (1- i) (1+ j)) (list (1- i) (1- j)))
                       count (gethash (cons ni nj) grid))
                 4)
          do (setf (gethash (cons i j) new-grid) t)
        finally (return new-grid)))

(defun find-stable (grid)
  (- (hash-table-count grid)
     (hash-table-count
      (s:repeat-until-stable
       #'tick grid :test (lambda (a b) (= (hash-table-count a)
                                          (hash-table-count b)))))))

(defun day04 (&aux (diagram (read-diagram)))
  (values (- (hash-table-count diagram) (hash-table-count (tick diagram)))
          (find-stable diagram)))

(define-test (= 1320) (= 8354))
