(defpackage #:aoc2021.20
  (:documentation "Trench Map.")
  (:use #:cl #:aoc.utils))

(in-package #:aoc2021.20)

(defstruct image
  (pixels #* :type bit-vector)
  (width 0 :type fixnum)
  (height 0 :type fixnum)
  (background 0 :type bit))

(defun read-algorithm-and-image (&optional (relative-path #p"2021/inputs/day20.txt"))
  (let ((filename (asdf:system-relative-pathname :advent-of-code relative-path)))
    (with-open-file (in filename)
      (let ((algorithm (map 'bit-vector (lambda (c) (if (char= c #\#) 1 0))
                            (read-line in))))
        (read-line in)
        (let* ((lines (loop for line = (read-line in nil)
                            while line
                            collect line))
               (height (length lines))
               (width (length (first lines)))
               (pixels (make-array (* width height)
                                   :element-type 'bit
                                   :initial-element 0)))
          (loop for line in lines
                for y from 0
                do (loop for char across line
                         for x from 0
                         do (setf (sbit pixels (+ (* y width) x))
                                  (if (char= char #\#) 1 0))))
          (values algorithm
                  (make-image :pixels pixels
                              :width width
                              :height height
                              :background 0)))))))

(defun enhance-image (algorithm image)
  (declare (type bit-vector algorithm)
           (type image image))
  (let* ((width (image-width image))
         (height (image-height image))
         (new-width (+ width 2))
         (new-height (+ height 2))
         ;; Two pixels of padding on every side.
         (stride (+ width 4))
         (padded-height (+ height 4))
         (padded (make-array (* stride padded-height)
                             :element-type 'bit
                             :initial-element (image-background image)))
         (new-pixels (make-array (* new-width new-height)
                                 :element-type 'bit
                                 :initial-element 0))
         (old-pixels (image-pixels image))
         (background (image-background image)))
    ;; Copy the old image into the padded array.
    (loop for y below height
          for old-row = (* y width)
          for new-row = (+ (* (+ y 2) stride) 2)
          do (replace padded old-pixels
                      :start1 new-row
                      :start2 old-row
                      :end2 (+ old-row width)))
    ;; Calculate each pixel of the enhanced image.
    (loop for y below new-height
          for output-row = (* y new-width)
          for padded-row = (* (+ y 1) stride)
          do
             (loop for x below new-width
                   for center = (+ padded-row x 1)
                   for index = 0
                   do ;; Build the 9-bit neighborhood index.
                      (setf index
                            (+ (ash index 1)
                               (aref padded (- center stride 1))))
                      (setf index
                            (+ (ash index 1)
                               (aref padded (- center stride))))
                      (setf index
                            (+ (ash index 1)
                               (aref padded (- center stride -1))))
                      (setf index
                            (+ (ash index 1)
                               (aref padded (1- center))))
                      (setf index
                            (+ (ash index 1)
                               (aref padded center)))
                      (setf index
                            (+ (ash index 1)
                               (aref padded (1+ center))))
                      (setf index
                            (+ (ash index 1)
                               (aref padded (+ center stride -1))))
                      (setf index
                            (+ (ash index 1)
                               (aref padded (+ center stride))))
                      (setf index
                            (+ (ash index 1)
                               (aref padded (+ center stride 1))))
                      (setf (sbit new-pixels (+ output-row x))
                            (aref algorithm index))))
    (make-image
     :pixels new-pixels
     :width new-width
     :height new-height
     ;; The infinite background is transformed independently.
     :background (aref algorithm (if (zerop background) 0 511)))))

(defun count-lit-pixels (image)
  (declare (type image image))
  (loop for bit across (image-pixels image) sum bit))

(defun day20 ()
  (multiple-value-bind (algorithm image)
      (read-algorithm-and-image)
    (loop with part1
          repeat 50
          for iteration from 1
          do (setf image (enhance-image algorithm image))
             (when (= iteration 2)
               (setf part1 (count-lit-pixels image)))
          finally (return (values part1 (count-lit-pixels image))))))

(define-test (= 5432) (= 16016))
