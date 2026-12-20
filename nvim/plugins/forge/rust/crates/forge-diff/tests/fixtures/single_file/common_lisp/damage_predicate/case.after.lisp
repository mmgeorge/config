(defparameter *row-limit* 20)

(defun passing-count (scores)
  (count-if (lambda (score) (>= score 60)) scores))
