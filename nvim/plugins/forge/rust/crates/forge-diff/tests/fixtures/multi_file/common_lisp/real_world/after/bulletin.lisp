(in-package #:seed-library)

(defun bulletin (&key crop (stream *standard-output*) (include-held nil))
  "Print current stock for the front desk, optionally including quarantined lots."
  (let ((desk (active-desk)))
    (format stream "~&~A · ~D~%" (library-name desk) (library-season desk))
    (labels ((print-row (lot)
               (let ((count (available lot)))
                 (when (or include-held (plusp count))
                   (format stream "~&~VA ~3D  ~A~%"
                           *label-width* (lot-code lot) count (describe-lot lot))
                   (dolist (note (lot-notes lot))
                     (format stream "    ~A~%" note))))))
      (map-lots #'print-row :crop crop))
    (values)))

(defun print-allocation (stream item quantity)
  (format stream "~&~A  ~D × ~A~%"
          (allocation-code item) quantity (allocation-label item)))

(defun issue-receipt (person allocations &optional (stream *standard-output*))
  (format stream "~&~A · ~A~%" (grower-name person) (grower-district person))
  (loop for item in allocations
        for quantity = (allocation-quantity item)
        sum quantity into total
        do (print-allocation stream item quantity)
        finally (format stream "~&Issued ~D packet~:P.~%" total)
                (return total)))
