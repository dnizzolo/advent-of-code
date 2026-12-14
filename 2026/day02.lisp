(defpackage #:aoc2026.02
  (:documentation "Fulminating Farmland.")
  (:local-nicknames (#:s #:serapeum))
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
  (with-output-to-string (out)
    (loop with counter = (s:frequencies program :test #'eql)
          for c across "rvbgyo"
          do (loop repeat (gethash c counter 0) do (write-char c out)))))

(defun day02 (&aux (program (read-program)))
  (values (count-steps program) (count-steps (modify-program program))))

(define-test (= 3660) (= 6067))
