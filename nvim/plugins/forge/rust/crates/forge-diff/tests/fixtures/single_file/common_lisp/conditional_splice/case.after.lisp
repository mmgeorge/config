(defmacro when-ready (state &body actions)
  `(let ((current ,state))
     (when (eq current :ready)
       ,@actions)))

(when-ready :ready (print :open) (print :close))
