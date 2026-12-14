(defpackage #:aoc2026.06
  (:documentation "Obscured Airfield.")
  (:local-nicknames (#:q #:queue) (#:s #:serapeum))
  (:use #:cl #:aoc.utils))

(in-package #:aoc2026.06)

(defun read-graph (&optional (relative-pathname #p"2026/inputs/day06.txt"))
  (let ((filename (asdf:system-relative-pathname :advent-of-code relative-pathname)))
    (with-open-file (in filename)
      (loop with graph = (make-hash-table)
            for line = (read-line in nil)
            while line
            do (destructuring-bind (current &rest others)
                   (parse-all-integers (substitute #\, #\- line))
                 (dolist (other others)
                   (push other (gethash current graph))
                   (push current (gethash other graph))))
            finally (return graph)))))

(defun breadth-first-search (graph start)
  (loop with queue = (q:make-queue)
        with distance = (make-hash-table)
        initially (q:enqueue queue start)
                  (setf (gethash start distance) 0)
        until (q:empty-p queue)
        for current = (q:dequeue queue)
        for next-distance = (1+ (gethash current distance))
        do (dolist (neighbor (gethash current graph))
             (unless (nth-value 1 (gethash neighbor distance))
               (q:enqueue queue neighbor)
               (setf (gethash neighbor distance) next-distance)))
        finally (return distance)))

(defun find-corners (graph)
  (loop for k being the hash-keys of graph using (hash-value v)
        when (= (length v) 2)
          collect k))

(defun local-coordinates (distance-00 distance-10 n vertex)
  (let* ((d00 (gethash vertex distance-00))
         (d10 (gethash vertex distance-10))
         (u (/ (+ (- d00 d10) (1- n)) 2))
         (v (- d00 u)))
    (values u v)))

(defun transform-coordinates (u v orientation)
  (ecase orientation
    (0 (values u v))
    (1 (values u (- v)))
    (2 (values (- u) v))
    (3 (values (- u) (- v)))
    (4 (values v u))
    (5 (values v (- u)))
    (6 (values (- v) u))
    (7 (values (- v) (- u)))))

(defun global-coordinates (distance-00 distance-10 n vertex orientation tx ty)
  (multiple-value-bind (u v)
      (local-coordinates distance-00 distance-10 n vertex)
    (multiple-value-bind (x y)
        (transform-coordinates u v orientation)
      (values (+ x tx) (+ y ty)))))

;; Determine the rotation, reflection and translation of the grid.
;; Returns the BFS distance tables, grid size, orientation and
;; translation.
(defun find-grid-orientation (graph)
  (let* ((n (isqrt (hash-table-count graph)))
         (corners (find-corners graph))
         (corner-distances
           (loop for corner in corners
                 collect (cons corner (breadth-first-search graph corner))))
         (reference-points '((1 47 30) (2 29 59) (3 56 35))))
    ;; Try every possible choice of origin and X axis.
    (dolist (corner-00 corners)
      (let ((distance-00 (cdr (assoc corner-00 corner-distances))))
        (dolist (corner-10 corners)
          (when (= (gethash corner-10 distance-00) (1- n))
            (let ((distance-10 (cdr (assoc corner-10 corner-distances))))
              ;; Try all eight rotations/reflections.
              (dotimes (orientation 8)
                (destructuring-bind (id1 x1 y1)
                    (first reference-points)
                  (multiple-value-bind (u1 v1)
                      (local-coordinates distance-00 distance-10 n id1)
                    (multiple-value-bind (rx1 ry1)
                        (transform-coordinates u1 v1 orientation)
                      ;; Light 1 determines the translation.
                      (let ((tx (- x1 rx1)) (ty (- y1 ry1)))
                        ;; Check all three reference lights.
                        (when (every (lambda (reference)
                                       (destructuring-bind
                                           (id expected-x expected-y)
                                           reference
                                         (multiple-value-bind (x y)
                                             (global-coordinates
                                              distance-00 distance-10 n
                                              id orientation tx ty)
                                           (and (= x expected-x) (= y expected-y)))))
                                     reference-points)
                          (return-from find-grid-orientation
                            (values distance-00 distance-10
                                    n orientation
                                    tx ty)))))))))))))
    (error "Could not determine the grid orientation.")))

(defun find-light-coordinates (graph light-id)
  (multiple-value-bind (distance-00 distance-10 n orientation tx ty)
      (find-grid-orientation graph)
    (multiple-value-list
     (global-coordinates distance-00 distance-10 n light-id orientation tx ty))))

(defun find-middle-point (graph)
  (loop with distances = (loop for corner in (find-corners graph)
                               collect (breadth-first-search graph corner))
        for k being the hash-keys of graph
        when (s:same (s:op (gethash k _)) distances) return k))

(defun day06 (&aux (graph (read-graph)))
  (values (find-middle-point graph)
          (format nil "~{~a~^,~}" (find-light-coordinates graph 2026))))

(define-test (= 1552) (string= "28,53"))
