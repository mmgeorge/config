(defgeneric fee (member))

(defmethod fee ((member (eql :guest)))
  5)

(defmethod fee ((member (eql :student)))
  2)
