(defun delivery-channel (score)
  (cond
    ((>= score 50) :standard)
    ((>= score 90) :express)
    ((plusp score) :deferred)
    (t :manual)))
