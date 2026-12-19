(defpackage #:aoc2022.20
  (:documentation "Grove Positioning System.")
  (:use #:cl #:aoc.utils))

(in-package #:aoc2022.20)

(defun read-encrypted (&optional (relative-pathname #p"2022/inputs/day20.txt"))
  (let ((filename (asdf:system-relative-pathname :advent-of-code relative-pathname)))
    (mapcar #'parse-integer (uiop:read-file-lines filename))))

(defstruct ring
  (values #() :type simple-vector)
  (prev (make-array 0 :element-type 'fixnum) :type (simple-array fixnum (*)))
  (next (make-array 0 :element-type 'fixnum) :type (simple-array fixnum (*))))

(defun build-ring (numbers)
  (let* ((values (coerce numbers 'simple-vector))
         (n (length values))
         (prev (make-array n :element-type 'fixnum))
         (next (make-array n :element-type 'fixnum)))
    (dotimes (i n)
      (setf (aref prev i) (mod (1- i) n)
            (aref next i) (mod (1+ i) n)))
    (make-ring :values values :prev prev :next next)))

(defun mix (ring &optional (key 1) (times 1))
  (declare (type fixnum times))
  (let* ((values (ring-values ring))
         (prev (ring-prev ring))
         (next (ring-next ring))
         (n (length values))
         (m (1- n)))
    (declare (type fixnum n m))
    (when (plusp m)
      (let ((shifts (make-array n :element-type 'fixnum))
            (key-mod (mod key m))
            (half (ash m -1)))
        (declare (type fixnum half))
        (dotimes (i n)
          (setf (aref shifts i) (mod (* (svref values i) key-mod) m)))
        (dotimes (rep times)
          (dotimes (i n)
            (let ((steps (aref shifts i)))
              (declare (type fixnum steps))
              (unless (zerop steps)
                (let ((p (aref prev i))
                      (nx (aref next i))
                      (target 0)
                      (after 0))
                  (declare (type fixnum p nx target after))
                  (setf (aref next p) nx
                        (aref prev nx) p)
                  (if (<= steps half)
                      (let ((curr i))
                        (declare (type fixnum curr))
                        (dotimes (k steps)
                          (setf curr (aref next curr)))
                        (setf target curr
                              after (aref next curr)))
                      (let ((curr i))
                        (declare (type fixnum curr))
                        (dotimes (k (- m steps))
                          (setf curr (aref prev curr)))
                        (setf after curr
                              target (aref prev curr))))
                  (setf (aref next target) i
                        (aref prev i) target
                        (aref next i) after
                        (aref prev after) i)))))))))
  ring)

(defun grove-sum (ring &optional (key 1))
  (let* ((values (ring-values ring))
         (next (ring-next ring))
         (curr (position 0 values)))
    (* key
       (loop for i from 1 to 3000
             do (setf curr (aref next curr))
             when (or (= i 1000) (= i 2000) (= i 3000))
               sum (svref values curr)))))

(defun day20 (&aux (numbers (read-encrypted)))
  (values (grove-sum (mix (build-ring numbers) 1 1) 1)
          (grove-sum (mix (build-ring numbers) 811589153 10) 811589153)))

(define-test (= 1591) (= 14579387544492))
