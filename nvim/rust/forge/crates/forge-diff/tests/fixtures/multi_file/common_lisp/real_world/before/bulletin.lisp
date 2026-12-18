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

(defun print-receipt (person allocations &optional (stream *standard-output*))
  (format stream "~&~A · ~A~%" (grower-name person) (grower-district person))
  (loop for item in allocations
        for quantity = (allocation-quantity item)
        sum quantity into total
        do (format stream "~&~A  ~D × ~A~%"
                   (allocation-code item) quantity (allocation-label item))
        finally (format stream "~&Issued ~D packet~:P.~%" total)
                (return total)))

(defun season-summary (&optional (library (active-desk)))
  "Return counts by operation, plus the number of distinct participating growers."
  (let ((growers (make-hash-table :test #'equal))
        (issued 0)
        (deposited 0))
    (dolist (entry (library-journal library))
      (setf (gethash (movement-grower entry) growers) t)
      (ecase (movement-operation entry)
        (:issue (incf issued (movement-quantity entry)))
        (:deposit (incf deposited (movement-quantity entry)))))
    (values issued deposited (hash-table-count growers))))
