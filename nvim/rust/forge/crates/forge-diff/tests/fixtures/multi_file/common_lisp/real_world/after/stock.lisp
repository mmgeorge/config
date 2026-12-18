(in-package #:seed-library)

(defstruct (library (:constructor make-library (name season)))
  (name "" :type string)
  (season 0 :type integer)
  (lots (make-hash-table :test #'equal) :read-only t)
  (journal nil :type list))

(defvar *desk* nil
  "The active branch for a single shift, dynamically bound by WITH-DESK.")

(defparameter *label-width* 14
  "Width of the code column in the printed stock bulletin.")

(defmacro with-desk ((library &key (width '*label-width*)) &body body)
  "Make LIBRARY the branch for nested operations, restoring the previous desk on exit."
  `(let ((*desk* ,library)
         (*label-width* ,width))
     (check-type *label-width* (integer 1 *))
     (check-type *desk* library)
     ,@body))

(defun active-desk ()
  (or *desk* (error "No seed library is open for this shift.")))

(defun normalize-code (code)
  (string-upcase (string-trim '(#\Space #\Tab) code)))

(defun find-lot (code &optional (library (active-desk)))
  "Return the matching lot and the hash table's presence flag."
  (gethash (normalize-code code) (library-lots library)))

(defun add-lot (lot &optional (library (active-desk)))
  (check-type lot seed-lot)
  (let ((key (normalize-code (lot-code lot))))
    (when (zerop (length key))
      (error "A lot code cannot be blank."))
    (when (find-lot key library)
      (error "The branch already carries ~A." key))
    (setf (gethash key (library-lots library)) lot)))

(defun map-lots (function &key (library (active-desk)) crop)
  "Visit matching lots in a stable order even when the table grows during the visit."
  (let ((selected
          (loop for lot being the hash-values of (library-lots library)
                when (or (null crop) (string-equal crop (crop-name lot)))
                  collect lot)))
    (mapcar function (sort selected #'string< :key #'lot-code))))

(defstruct (movement (:constructor make-movement (code grower operation quantity)))
  (code "" :type string)
  (grower "" :type string)
  (operation :issue :type (member :issue :deposit))
  (quantity 0 :type packet-count))

(defmacro with-stock-change ((lot) &body body)
  "Commit counts and journal entries together for one lot at the active desk."
  (let ((item (gensym "LOT-"))
        (desk (gensym "DESK-"))
        (before (gensym "COUNT-"))
        (entries (gensym "JOURNAL-"))
        (done (gensym "COMMITTED-")))
    `(let* ((,item ,lot)
            (,desk (active-desk))
            (,before (packets ,item))
            (,entries (library-journal ,desk))
            (,done nil))
       (unwind-protect
            (multiple-value-prog1 (progn ,@body)
              (setf ,done t))
         (unless ,done
           (setf (packets ,item) ,before
                 (library-journal ,desk) ,entries))))))

(defun record-change (lot grower operation quantity)
  (let ((entry (make-movement (lot-code lot) (grower-id grower) operation quantity)))
    (push entry (library-journal (active-desk)))
    entry))

(defun season-summary (&optional (library (active-desk)))
  "Return counts by operation, plus the number of distinct participating growers."
  (let ((growers (make-hash-table :test #'equal))
        (issued 0)
        (deposited 0))
    (dolist (entry (library-journal library))
      (setf (gethash (movement-grower entry) growers) t)
      (ecase (movement-operation entry)
        (:issue (incf issued (movement-quantity entry)))
        (:deposit (incf deposited (movement-quantity entry)))))
    (values issued deposited (hash-table-count growers))))
