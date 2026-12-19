(defpackage #:aoc2021.15
  (:documentation "Chiton.")
  (:local-nicknames (#:pq #:min-priority-queue))
  (:use #:cl #:aoc.utils))

(in-package #:aoc2021.15)

(defun read-risk-levels (&optional (relative-path #p"2021/inputs/day15.txt"))
  (let* ((filename (asdf:system-relative-pathname :advent-of-code relative-path))
         (levels (mapcar (lambda (line) (map 'list #'digit-char-p line))
                         (uiop:read-file-lines filename))))
    (make-array (list (length levels) (length (first levels)))
                :element-type '(integer 0 9)
                :initial-contents levels)))

;; A modified Dijkstra's algorithm. The key insight is that all the
;; edges that end in a vertex have the same weight therefore
;; Dijkstra's algorithm would never relax a vertex by discovering a
;; better edge to get to the vertex after considering the neighbour of
;; said vertex which is closest to the source.
(defun risk-search (risk-levels orig-rows orig-cols rows cols)
  (let* ((size (* rows cols))
         (distances (make-array size :element-type 'fixnum
                                     :initial-element most-positive-fixnum))
         (visited (make-array size :element-type 'bit
                                   :initial-element 0))
         (frontier (pq:make-min-priority-queue)))
    (setf (aref distances 0) 0
          (sbit visited 0) 1)
    (pq:insert frontier 0 0)
    (loop until (pq:empty-p frontier)
          for vertex = (pq:extract-min frontier)
          for cost = (aref distances vertex)
          when (= vertex (1- size))
            return cost
          do (multiple-value-bind (i j) (floor vertex cols)
               (flet ((relax (next)
                        (unless (= (sbit visited next) 1)
                          (multiple-value-bind (a b) (floor next cols)
                            (let* ((u (mod a orig-rows)) (v (mod b orig-cols))
                                   (du (floor a orig-rows)) (dv (floor b orig-cols))
                                   (risk (1+ (mod (+ (aref risk-levels u v) du dv -1) 9)))
                                   (next-cost (+ cost risk)))
                              (setf (aref distances next) next-cost
                                    (sbit visited next) 1)
                              (pq:insert frontier next next-cost))))))
                 (when (> i 0) (relax (- vertex cols)))
                 (when (< i (1- rows)) (relax (+ vertex cols)))
                 (when (> j 0) (relax (1- vertex)))
                 (when (< j (1- cols)) (relax (1+ vertex))))))))

(defun day15 (&aux (risk-levels (read-risk-levels)))
  (destructuring-bind (rows cols) (array-dimensions risk-levels)
    (values (risk-search risk-levels rows cols rows cols)
            (risk-search risk-levels rows cols (* 5 rows) (* 5 cols)))))

(define-test (= 487) (= 2821))
