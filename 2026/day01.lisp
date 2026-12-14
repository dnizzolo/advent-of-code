(defpackage #:aoc2026.01
  (:documentation "Dusty Shed.")
  (:local-nicknames (#:pq #:min-priority-queue) (#:s #:serapeum))
  (:use #:cl #:aoc.utils))

(in-package #:aoc2026.01)

(defun read-ids (&optional (relative-pathname #p"2026/inputs/day01.txt"))
  (let ((filename (asdf:system-relative-pathname :advent-of-code relative-pathname)))
    (mapcar #'parse-integer (uiop:read-file-lines filename))))

(defun common-3 (counter kind)
  (let ((heap (pq:make-min-priority-queue)))
    (maphash (lambda (k v)
               (pq:insert heap k (ecase kind
                                   (:min v)
                                   (:max (- v)))))
             counter)
    (* (pq:extract-min heap)
       (pq:extract-min heap)
       (pq:extract-min heap))))

(defun day01 (&aux (counter (s:frequencies (read-ids) :test #'eql)))
  (values (common-3 counter :max)
          (common-3 counter :min)))

(define-test (= 108962172) (= 7919340))
