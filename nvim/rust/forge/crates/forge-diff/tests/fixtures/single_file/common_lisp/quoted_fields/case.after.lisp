(defun export-plot (hectares region)
  (list (cons 'area hectares)
        (cons 'region region)
        (cons 'unit 'hectare)))

(defparameter *plot-fields* '(area region unit))
