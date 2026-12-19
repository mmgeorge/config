(defparameter *row-limit* 10)

(defun passing-count (scores)
  (count-if (lambda (score) (>= score 60)) scores)
