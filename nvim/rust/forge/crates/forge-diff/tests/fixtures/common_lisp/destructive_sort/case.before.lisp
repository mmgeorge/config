(defun fastest-laps (times count)
  (let ((ranked (sort times #'<)))
    (subseq ranked 0 (min count (length times)))))
