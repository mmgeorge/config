(defun estimate (price quantity discount)
  (let* ((price (- price discount))
        (tax (* price 0.07)))
    (* quantity (+ price tax))))
