(defpackage #:aoc2026.05
  (:documentation "Rhythmic Factory.")
  (:local-nicknames (#:a #:alexandria.2))
  (:use #:cl #:aoc.utils))

(in-package #:aoc2026.05)

(defun read-buttons (&optional (relative-pathname #p"2026/inputs/day05.txt"))
  (let ((filename (asdf:system-relative-pathname :advent-of-code relative-pathname)))
    (parse-buttons (uiop:read-file-line filename))))

(defun parse-buttons (string)
  (loop with chunks = (uiop:split-string string)
        for chunk in chunks
        collect (cond
                  ((string= "[bksp]" chunk)
                   (make-instance 'bksp-button))
                  ((string= "[oct]" chunk)
                   (make-instance 'octal-button))
                  ((char= (char chunk 1) #\*)
                   (make-instance
                    'multiply-button
                    :factor (parse-integer chunk :start 2 :junk-allowed t)))
                  ((char= (char chunk 1) #\/)
                   (make-instance
                    'divide-button
                    :divisor (parse-integer chunk :start 2 :junk-allowed t)))
                  ((find #\> chunk)
                   (make-instance
                    'replace-button
                    :target (char chunk 1)
                    :replacement (char chunk (- (length chunk) 2))))
                  (t
                   (make-instance
                    'append-button :value (subseq chunk 1 (1- (length chunk))))))))

(defclass append-button ()
  ((value :initarg :value :reader value))
  (:default-initargs
   :value (a:required-argument :value)))

(defclass multiply-button ()
  ((factor :initarg :factor :reader factor))
  (:default-initargs
   :factor (a:required-argument :factor)))

(defclass divide-button ()
  ((divisor :initarg :divisor :reader divisor))
  (:default-initargs
   :divisor (a:required-argument :divisor)))

(defclass replace-button ()
  ((target :initarg :target :reader target)
   (replacement :initarg :replacement :reader replacement))
  (:default-initargs
   :target (a:required-argument :target)
   :replacement (a:required-argument :replacement)))

(defclass octal-button () ())

(defclass bksp-button () ())

(defgeneric press (object display))

(defmethod press ((object append-button) (display integer))
  (parse-integer
   (if (zerop display)
       (value object)
       (concatenate 'string (write-to-string display) (value object)))))

(defmethod press ((object multiply-button) (display integer))
  (* display (factor object)))

(defmethod press ((object divide-button) (display integer))
  (floor display (divisor object)))

(defmethod press ((object replace-button) (display integer))
  (parse-integer
   (substitute (replacement object) (target object) (write-to-string display))))

(defmethod press ((object octal-button) (display integer))
  (parse-integer (write-to-string display :base 8)))

(defmethod press ((object bksp-button) (display integer))
  (floor display 10))

(defun search-at-most-3-presses (buttons)
  (loop with reachable = (make-hash-table)
        with stack = (list (list 0 0))
        while stack
        for (display depth) = (pop stack)
        do (setf (gethash display reachable) t)
           (when (< depth 3)
             (loop for button in buttons
                   do (push (list (press button display) (1+ depth)) stack)))
        finally (return (loop for k being the hash-keys of reachable sum k))))

(defun search-all (buttons)
  (loop with reachable = (make-hash-table)
        with stack = (list 0)
        while stack
        for display = (pop stack)
        do (setf (gethash display reachable) t)
           (loop for button in buttons
                 for new-display = (press button display)
                 when (and (< new-display 10000)
                           (not (gethash new-display reachable)))
                   do (push new-display stack))
        finally (return (loop for k being the hash-keys of reachable sum k))))

(defun day05 (&aux (buttons (read-buttons)))
  (values (search-at-most-3-presses buttons)
          (search-all buttons)))

(define-test (= 27045) (= 40365486))
