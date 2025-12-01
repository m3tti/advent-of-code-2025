(defpackage core
  (:use :cl))

(in-package core)

(defparameter *lower-bound* 0)
(defparameter *upper-bound* 100)

(defparameter *data*
  (uiop:read-file-lines "data"))

(defparameter *initial-position* '(50))

(defun get-direction (line)
  (subseq line 0 1))

(defun get-rotation-count (line)
  (parse-integer (subseq line 1)))

(defun move (res)
  (cond
    ((> res (- *upper-bound* 1)) (move (- res *upper-bound*)))
    ((< res *lower-bound*) (move (+ *upper-bound* res)))
    (t res)))

(defun move-position (positions line)
  (let* ((current-position (first positions))
         (direction (get-direction line))
         (rotation-count (get-rotation-count line)))
    
    (push
     (cond
       ((string= direction "L") (move (- current-position rotation-count)))
       ((string= direction "R") (move (+ current-position rotation-count)))
       (t (princ "don't know")))
     positions)))

(defun get-code ()
  (let ((end-positions (reduce #'move-position *data* :initial-value *initial-position*)))
    (length
     (loop for e in end-positions
           when (= e 0)
             collect e))))

(get-code)
