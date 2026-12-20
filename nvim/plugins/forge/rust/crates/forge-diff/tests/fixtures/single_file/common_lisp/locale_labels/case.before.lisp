(defparameter *menu*
  '((:fr . "Cafe noir")
    (:en . "Cafe menu")
    (:it . "Caffè nero")))

(defun menu-title (locale)
  (cdr (assoc locale *menu*)))
