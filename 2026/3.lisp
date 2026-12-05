(load "prick.lisp")

(defpackage aoc-3
  (:use :cl :prick))

(in-package :aoc-3)

(defparameter *grid* (mapcar (prick:$<< (coerce 'list)) (uiop:read-file-lines "3.txt")))

(defun at (x y)
  (nth x (nth y *grid*)))

(defun valid (x y)
  (and
   (<= 0 x (1- (length *grid*)))
   (<= 0 y (1- (length *grid*)))))

(defun is-tree (x y)
  (and (valid x y)
       (char= #\# (at x y))))

(defun row-candidates (y)
  (loop for x_ below (length *grid*)
        if (is-tree x_ y) collect x_))

(defun r1-makes-square (x-start x-end y)
  (let ((distance (- x-end x-start)))
    (and
     (is-tree x-start y)
     (is-tree x-end y)
     (is-tree x-start (+ y distance))
     (is-tree x-end (+ y distance)))))

(format t "Round 1: ~a~%"
        (loop for y below (length *grid*)
              sum (loop for (x-cand . rest) on (row-candidates y)
                        sum
                        (prick:-<<
                         (lambda (x-other) (r1-makes-square x-cand x-other y))
                         (count-if rest)))))

(defun r2-makes-square (top-left top-right)
  (destructuring-bind ((x-start y-start) (x-end y-end)) (list top-left top-right)
    (let* ((x-diff (- x-end x-start))
           (y-diff (- y-end y-start))
           (corners (list top-left top-right
                          (list (- x-start y-diff) (+ y-start x-diff))
                          (list (- x-end y-diff) (+ y-end x-diff)))))
      (if (and (<= x-start x-end) (<= y-start y-end)
               (every (lambda (pos-tree) (is-tree (car pos-tree) (cadr pos-tree))) corners))
          (sort corners (lambda (x y) (< (+ (car x) (cadr x)) (+ (car y) (cadr y)))))
          nil))))

(format t "Round 2: ~a~%" 
        (loop
          ;; we need to avoid overcounting, so I took the dumb way and just made
          ;; a list of all the squares lol.
          with confirmed-squares := nil
          for (top-left . rest)
            on (loop for y below (length *grid*)
                     appending (mapcar (lambda (x) (list x y)) (row-candidates y)))
          for (x-start y-start) := top-left
          sum
          (loop for possible-corner in rest
                for possible-square := (r2-makes-square top-left possible-corner)
                if (not (or (null possible-square)
                            (member possible-square confirmed-squares :test #'equalp)))
                  sum 1
                  and collect possible-square into squares
                finally (setf confirmed-squares (append confirmed-squares squares)))))
