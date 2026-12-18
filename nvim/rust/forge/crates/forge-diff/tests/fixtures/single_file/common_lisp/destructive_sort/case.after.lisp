(defun fastest-laps (times count)
  (let ((ranked (sort (copy-list times) #'<)))
    (subseq ranked 0 (min count (length times)))))
