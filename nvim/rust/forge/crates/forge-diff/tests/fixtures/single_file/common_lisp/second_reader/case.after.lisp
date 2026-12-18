(defclass bookmark ()
  ((volume :initarg :volume
           :reader bookmark-volume)
   (chapter :initarg :chapter
            :reader bookmark-chapter)
   (page :initarg :page
         :reader bookmark-page)))
