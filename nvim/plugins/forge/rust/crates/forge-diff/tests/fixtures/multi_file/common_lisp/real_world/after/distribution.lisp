(in-package #:seed-library)

(defstruct (request (:constructor make-request (code quantity &key partial)))
  (code "" :type string :read-only t)
  (quantity 1 :type (integer 1 *) :read-only t)
  (partial nil :type boolean))

(defstruct (allocation
             (:include movement)
             (:constructor make-allocation (code grower quantity label)))
  (label "" :type string))

(define-condition short-supply (error)
  ((code :initarg :code :reader shortage-code)
   (requested :initarg :requested :reader requested)
   (remaining :initarg :remaining :reader remaining))
  (:report
   (lambda (condition stream)
     (format stream "~A has ~D packets available, requested ~D."
             (shortage-code condition)
             (remaining condition)
             (requested condition)))))

(defun quantity-for (lot request)
  "Allow an interactive desk to offer a smaller quantity or skip the request."
  (let ((wanted (request-quantity request))
        (left (available lot)))
    (cond
      ((<= wanted left) wanted)
      (t
       (restart-case
           (error 'short-supply :code (lot-code lot)
                                :requested wanted
                                :remaining left)
         (take-available ()
           :report "Accept the remaining packets."
           :test (lambda (condition)
                   (declare (ignore condition))
                   (plusp left))
           left)
         (skip-request ()
           :report "Leave the stock unchanged."
           0))))))

(defgeneric transfer (lot grower operation quantity)
  (:documentation "Apply a stock movement and retain the branch journal entry."))

(defmethod transfer :around ((lot seed-lot) (person grower) operation quantity)
  (with-stock-change (lot)
    (call-next-method)))

(defmethod transfer :before ((lot seed-lot) (person grower) operation quantity)
  (declare (ignore lot person operation))
  (check-type quantity (integer 1 *)))

(defmethod transfer ((lot seed-lot) (person grower) (operation (eql :issue)) quantity)
  (when (> quantity (available lot))
    (error "Cannot release protected packets of ~A." (lot-code lot)))
  (decf (packets lot) quantity)
  (make-allocation (lot-code lot) (grower-id person) quantity (describe-lot lot)))

(defmethod transfer ((lot seed-lot) (person grower) (operation (eql :deposit)) quantity)
  (incf (packets lot) quantity))

(defmethod transfer :after ((lot seed-lot) (person grower) operation quantity)
  (record-change lot person operation quantity))

(defun require-lot (code)
  (multiple-value-bind (lot present) (find-lot code)
    (unless present
      (error "Unknown seed lot ~S." code))
    lot))

(defun distribute (person &rest requests)
  "Return the filled allocations and the skipped requests, both in input order."
  (let ((filled '())
        (skipped '()))
    (dolist (request requests)
      (let ((lot (require-lot (request-code request))))
        (flet ((accept-partial (condition)
                 (when (request-partial request)
                   (let ((restart (or (find-restart 'take-available condition)
                                      (find-restart 'skip-request condition))))
                     (when restart (invoke-restart restart))))))
          (handler-bind ((short-supply #'accept-partial))
            (let ((amount (quantity-for lot request)))
              (if (zerop amount)
                  (push request skipped)
                  (push (transfer lot person :issue amount) filled)))))))
    (values (nreverse filled) (nreverse skipped))))

(defun replenish (person code quantity)
  "Return the new packet count and the amount available after reserve rules."
  (let ((lot (require-lot code)))
    (values (transfer lot person :deposit quantity)
            (available lot))))
