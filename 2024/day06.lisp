(defpackage #:aoc2024.06
  (:documentation "Guard Gallivant.")
  (:use #:cl #:aoc.utils))

(in-package #:aoc2024.06)

(defun read-map (&optional (path #p"2024/inputs/day06.txt"))
  (let* ((filename (asdf:system-relative-pathname :advent-of-code path))
         (lines (uiop:read-file-lines filename))
         (height (length lines))
         (width (length (first lines)))
         (map (make-array (* width height) :element-type 'character)))
    (loop for line in lines
          for y from 0
          do (loop for char across line
                   for x from 0
                   do (setf (schar map (+ (* y width) x)) char)))
    (values map width height)))

(defun build-forward-table (width height)
  (let* ((cells (* width height))
         (forward (make-array (* cells 4)
                              :element-type 'fixnum
                              :initial-element -1)))
    (loop for pos below cells
          for row = (floor pos width)
          for col = (mod pos width)
          for base = (* pos 4)
          do (when (> row 0)
               (setf (aref forward base) (- pos width)))
             (when (< col (1- width))
               (setf (aref forward (+ base 1)) (1+ pos)))
             (when (< row (1- height))
               (setf (aref forward (+ base 2)) (+ pos width)))
             (when (> col 0)
               (setf (aref forward (+ base 3)) (1- pos))))
    forward))

(defun trace-path (map forward start)
  (let* ((cells (length map))
         (visited (make-array cells
                              :element-type 'bit
                              :initial-element 0))
         (state-count (* cells 4))
         (visited-states (make-array state-count
                                     :element-type 'bit
                                     :initial-element 0))
         (candidates nil)
         (state (* start 4))
         (count 0))
    (loop
      (setf (sbit visited-states state) 1)
      (let ((pos (ash state -2)))
        (unless (= (sbit visited pos) 1)
          (setf (sbit visited pos) 1)
          (incf count)
          (unless (= pos start)
            (push pos candidates)))
        (let ((next (aref forward state)))
          (when (= next -1)
            (return (values count candidates)))
          (cond
            ((char= (schar map next) #\#)
             ;; Turn right.
             (setf state (+ (* pos 4)
                            (logand 3 (1+ (logand state 3))))))
            (t
             ;; Move forward.
             (setf state (+ (* next 4)
                            (logand state 3))))))))))

(defun loops-with-obstruction-p (map forward obstruction stamps run-id start)
  (declare (type simple-string map)
           (type (simple-array fixnum (*)) forward stamps)
           (type fixnum obstruction run-id start))
  (let ((state (* start 4)))
    (loop
      ;; Has this position/direction combination been visited?
      (when (= (aref stamps state) run-id)
        (return t))
      (setf (aref stamps state) run-id)
      (let* ((pos (ash state -2))
             (next (aref forward state))
             (direction (logand state 3)))
        ;; Leaving the map means no loop.
        (when (= next -1)
          (return nil))
        (cond
          ;; Either the map contains a wall or this is our
          ;; hypothetical obstruction.
          ((or (= next obstruction)
               (char= (schar map next) #\#))
           (setf state (+ (* pos 4)
                          (logand 3 (1+ direction)))))
          ;; Otherwise move forward.
          (t
           (setf state (+ (* next 4) direction))))))))

(defun day06 ()
  (multiple-value-bind (map width height) (read-map)
    (let ((start (position #\^ map))
          (forward (build-forward-table width height)))
      (multiple-value-bind (part1 candidates)
          (trace-path map forward start)
        (let* ((stamps (make-array (* width height 4)
                                   :element-type 'fixnum
                                   :initial-element 0))
               (run-id 0)
               (part2
                 (loop for obstruction in candidates
                       count
                       (loops-with-obstruction-p
                        map forward obstruction stamps
                        (incf run-id) start))))
          (values part1 part2))))))

(define-test (= 4988) (= 1697))
