(defclass bookmark ()
  ((volume :initarg :volume
           :reader bookmark-volume)
   (page :initarg :page
         :reader bookmark-page)))
