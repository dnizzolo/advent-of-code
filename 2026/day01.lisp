(defpackage #:aoc2026.01
  (:documentation "Dusty Shed.")
  (:local-nicknames (#:a #:alexandria) (#:s #:serapeum))
  (:use #:cl #:aoc.utils))

(in-package #:aoc2026.01)

(defun read-ids (&optional (path #p"2026/inputs/day01.txt"))
  (let* ((filename (asdf:system-relative-pathname :advent-of-code path))
         (ids (mapcar #'parse-integer (uiop:read-file-lines filename))))
    (s:frequencies ids :test #'eql)))

(defun day01 (&aux (freqs (read-ids)))
  (let* ((n (hash-table-count freqs))
         (ids (coerce (a:hash-table-keys freqs)
                      '(simple-array (unsigned-byte 16) (*))))
         (sorted (sort ids #'< :key (s:op (gethash _ freqs)))))
    (values (* (aref sorted (- n 1)) (aref sorted (- n 2)) (aref sorted (- n 3)))
            (* (aref sorted 0) (aref sorted 1) (aref sorted 2)))))

(define-test (= 108962172) (= 7919340))
