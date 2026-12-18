(defun report-depth (stream depth &key (precision 2) (unit :meter))
  (format stream "~,vF ~A~%"
          precision depth
          (ecase unit
            (:meter "m")
            (:foot "ft"))))
