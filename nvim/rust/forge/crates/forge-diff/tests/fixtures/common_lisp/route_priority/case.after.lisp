(defun delivery-channel (score)
  (cond
    ((>= score 90) :express)
    ((>= score 50) :standard)
    ((plusp score) :deferred)
    (t :manual)))
