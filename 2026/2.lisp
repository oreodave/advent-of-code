(defparameter *line* (map 'list (lambda (c) (position c "roygbv"))
                          (uiop:read-file-line "2.txt")))

(defun compute-total (code)
  (loop :with current := 0
        :with total := 0

        :for c :in code
        :for diff := (mod (- c current) 6)
        :do (incf total (if (zerop diff) 6 diff))
        :do (setf current c)

        :finally (return total)))

(format t "Round 1: ~a~%" (compute-total *line*))

(let* ((sack (sort *line* #'<))
       (breakpoint (position-if-not #'zerop sack))
       (newcode (append (subseq sack 0 breakpoint) (reverse (nthcdr breakpoint sack)))))
  (format t "Round 2: ~a~%" (compute-total newcode)))
