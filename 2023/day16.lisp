(defpackage #:aoc2023.16
  (:documentation "The Floor Will Be Lava.")
  (:use #:cl #:aoc.utils))

(in-package #:aoc2023.16)

;; Tile codes: 0='.', 1='|', 2='-', 3='\', 4='/', 5=wall sentinel.
;; Directions: 0=north, 1=south, 2=west, 3=east.
(defun read-cavern (&optional (path #p"2023/inputs/day16.txt"))
  (let* ((filename (asdf:system-relative-pathname :advent-of-code path))
         (lines (uiop:read-file-lines filename))
         (n (length lines))
         (m (length (first lines)))
         (stride (+ m 2))
         (grid (make-array (* (+ n 2) stride)
                           :element-type '(unsigned-byte 8)
                           :initial-element 5)))
    (loop for i below n
          for line in lines
          for row-off = (* (1+ i) stride)
          do (loop for j below m
                   for ch character = (char line j)
                   do (setf (aref grid (+ row-off (1+ j)))
                            (ecase ch
                              (#\. 0)
                              (#\| 1)
                              (#\- 2)
                              (#\\ 3)
                              (#\/ 4)))))
    (values grid n m stride)))

(defun count-energized (grid stride seen stack deltas start-pos start-dir)
  (declare (type (simple-array (unsigned-byte 8) (*)) grid seen)
           (type (simple-array fixnum (*)) stack)
           (type (simple-array fixnum (4)) deltas)
           (type fixnum stride start-pos)
           (type (integer 0 3) start-dir))
  (fill seen 0)
  (let ((count 0) (sp 1))
    (declare (type fixnum count sp))
    (setf (aref stack 0) (logior (ash start-pos 2) start-dir))
    (loop while (plusp sp)
          do (decf sp)
             (let* ((entry (aref stack sp))
                    (pos (ash entry -2))
                    (dir (logand entry 3)))
               (declare (type fixnum entry pos)
                        (type (integer 0 3) dir))
               (loop
                 (let ((tile (aref grid pos)))
                   (when (= tile 5) (return))
                   (let ((prev (aref seen pos))
                         (bit (ash 1 dir)))
                     (when (logtest prev bit) (return))
                     (when (zerop prev) (incf count))
                     (setf (aref seen pos) (logior prev bit)))
                   (case tile
                     (0) ; '.'
                     (1  ; '|'
                      (when (logtest dir 2) ; entered E or W
                        (setf (aref stack sp) (logior (ash (+ pos stride) 2) 1))
                        (incf sp)
                        (setf dir 0)))
                     (2  ; '-'
                      (unless (logtest dir 2) ; entered N or S
                        (setf (aref stack sp) (logior (ash (+ pos 1) 2) 3))
                        (incf sp)
                        (setf dir 2)))
                     (3  ; '\'
                      (setf dir (logxor dir 2)))
                     (4  ; '/'
                      (setf dir (logxor dir 3))))
                   (incf pos (aref deltas dir))))))
    count))

(defun day16 ()
  (multiple-value-bind (grid n m stride) (read-cavern)
    (let ((seen (make-array (length grid)
                            :element-type '(unsigned-byte 8)
                            :initial-element 0))
          ;; At most 2 perpendicular entry pushes per interior cell +
          ;; 1 initial.
          (stack (make-array (1+ (* 2 n m))
                             :element-type 'fixnum
                             :initial-element 0))
          (deltas (make-array 4
                              :element-type 'fixnum
                              :initial-contents (list (- stride) stride -1 1))))
      (values
       (count-energized grid stride seen stack deltas (+ stride 1) 3)
       (max
        (loop for i below n
              for row = (* (1+ i) stride)
              maximize (max (count-energized
                             grid stride seen stack deltas (+ row 1) 3)
                            (count-energized
                             grid stride seen stack deltas (+ row m) 2)))
        (loop for j below m
              for col = (1+ j)
              maximize (max (count-energized
                             grid stride seen stack deltas (+ stride col) 1)
                            (count-energized
                             grid stride seen stack deltas (+ (* n stride) col) 0))))))))

(define-test (= 8323) (= 8491))
