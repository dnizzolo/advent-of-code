(defpackage #:aoc2026.04
  (:documentation "Perilous Pier.")
  (:use #:cl #:aoc.utils))

(in-package #:aoc2026.04)

(defun read-barcodes (&optional (relative-pathname #p"2026/inputs/day04.txt"))
  (let ((filename (asdf:system-relative-pathname :advent-of-code relative-pathname)))
    (uiop:read-file-lines filename)))

(defun cost (barcode &aux (n (length barcode)))
  (flet ((valid-period-p (l)
           (loop for r below l
                 always (loop with seen = nil
                              for i from r below n by l
                              for c = (char barcode i)
                              always (or (char= c #\?)
                                         (if seen
                                             (char= c seen)
                                             (setf seen c)))))))
    (loop for l from 1 to n
          when (valid-period-p l)
            return l)))

(defun day04 (&aux (barcodes (read-barcodes)))
  (values (reduce #'+ barcodes :key #'cost)
          (cost (with-output-to-string (out)
                  (dolist (b barcodes)
                    (write-string b out))))))

(define-test (= 7897) (= 1589))
