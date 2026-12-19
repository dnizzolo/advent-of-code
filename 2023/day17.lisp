(defpackage #:aoc2023.17
  (:documentation "Clumsy Crucible.")
  (:local-nicknames (#:pq #:min-priority-queue))
  (:use #:cl #:aoc.utils))

(in-package #:aoc2023.17)

(defun read-map (&optional (path #p"2023/inputs/day17.txt"))
  (let* ((filename (asdf:system-relative-pathname :advent-of-code path))
         (lines (mapcar (lambda (s) (map 'list #'digit-char-p s))
                        (uiop:read-file-lines filename))))
    (make-array (list (length lines) (length (first lines)))
                :initial-contents lines
                :element-type '(unsigned-byte 8))))

(defun minimize-heat-loss (grid min-step max-step)
  (declare (type (simple-array (unsigned-byte 8) (* *)) grid))
  (let* ((rows (array-dimension grid 0))
         (cols (array-dimension grid 1))
         (nstates (* 2 rows cols))
         (dist (make-array nstates :element-type 'fixnum
                                   :initial-element most-positive-fixnum))
         (visited (make-array nstates :element-type 'bit :initial-element 0))
         (heap (pq:make-min-priority-queue)))
    (flet ((encode (i j axis)
             (+ axis (* 2 (+ j (* i cols)))))
           (enqueue (state cost)
             (when (< cost (aref dist state))
               (setf (aref dist state) cost)
               (pq:insert heap state cost))))
      ;; Start at (0, 0) ready to move either vertically (0) or
      ;; horizontally (1).
      (enqueue (encode 0 0 0) 0)
      (enqueue (encode 0 0 1) 0)
      (loop until (pq:empty-p heap)
            for state = (pq:extract-min heap)
            when (zerop (sbit visited state))
              do (setf (sbit visited state) 1)
                 (multiple-value-bind (pos axis) (floor state 2)
                   (multiple-value-bind (i j) (floor pos cols)
                     (let ((d (aref dist state)))
                       (when (and (= i (1- rows)) (= j (1- cols)))
                         (return d))
                       (flet ((try-dir (di dj)
                                (loop with cost = d
                                      for step from 1 to max-step
                                      for ni = (+ i di) then (+ ni di)
                                      for nj = (+ j dj) then (+ nj dj)
                                      while (array-in-bounds-p grid ni nj)
                                      do (incf cost (aref grid ni nj))
                                         (when (>= step min-step)
                                           (enqueue (encode ni nj (- 1 axis))
                                                    cost)))))
                         (if (zerop axis)
                             (progn (try-dir -1 0) (try-dir 1 0))
                             (progn (try-dir 0 -1) (try-dir 0 1)))))))))))

(defun day17 (&aux (grid (read-map)))
  (values (minimize-heat-loss grid 1 3)
          (minimize-heat-loss grid 4 10)))

(define-test (= 1039) (= 1201))
