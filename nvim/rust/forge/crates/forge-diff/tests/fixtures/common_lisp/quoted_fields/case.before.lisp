(defun export-plot (area region)
  (list (cons 'area area)
        (cons 'region region)
        (cons 'unit 'hectare)))

(defparameter *plot-fields* '(area region unit))
