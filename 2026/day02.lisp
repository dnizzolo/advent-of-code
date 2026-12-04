(defpackage #:aoc2026.02
  (:documentation "Fulminating Farmland.")
  (:use #:cl #:aoc.utils))

(in-package #:aoc2026.02)

(defun read-program (&optional (relative-pathname #p"2026/inputs/day02.txt"))
  (let ((filename (asdf:system-relative-pathname :advent-of-code relative-pathname)))
    (uiop:read-file-line filename)))

(defun count-steps (program)
  (loop with pattern = "roygbv"
        with steps = 0
        for w across program
        do (loop do (incf steps) while (char/= w (char pattern (mod steps 6))))
        finally (return steps)))

(defun modify-program (program)
  (loop with counter = (make-counter program)
        for c across "rvbgyo"
        collect (make-string (gethash c counter 0) :initial-element c)
          into chunks
        finally (return (apply #'concatenate 'string chunks))))

(defun day02 (&aux (program (read-program)))
  (values (count-steps program) (count-steps (modify-program program))))

(define-test (= 3660) (= 6067))
