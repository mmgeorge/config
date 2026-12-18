(in-package #:seed-library)

(deftype packet-count () '(integer 0 *))
(deftype percentage () '(integer 0 100))

(defconstant +minimum-germination+ 65
  "Hold back seed that needs a fresh germination test.")

(defclass seed-lot ()
  ((code :initarg :code :reader lot-code :type string)
   (crop :initarg :crop :reader crop-name :type string)
   (variety :initarg :variety :reader variety-name :type string)
   (packets :initarg :packets :accessor packets :initform 0 :type packet-count)
   (germination :initarg :germination :accessor germination-rate
                :initform 100 :type percentage)
   (notes :initarg :notes :reader lot-notes :initform nil))
  (:documentation "One named variety from one harvest and germination trial."))

(defclass heritage-lot (seed-lot)
  ((steward :initarg :steward :reader steward-name)
   (reserve :initarg :reserve :reader reserve-count :type packet-count))
  (:default-initargs :reserve 2)
  (:documentation "Keep a restoration reserve for the original grower."))

(defclass trial-lot (seed-lot)
  ((trial :initarg :trial :reader trial-name)
   (limit :initarg :limit :reader trial-limit :type (integer 1 *)))
  (:default-initargs :limit 1)
  (:documentation "Each distribution offers only a small trial sample."))

(defmethod initialize-instance :after ((lot seed-lot) &key)
  (check-type (packets lot) packet-count)
  (check-type (germination-rate lot) percentage)
  (dolist (label (list (lot-code lot) (crop-name lot) (variety-name lot)))
    (unless (and (stringp label) (plusp (length label)))
      (error "Missing seed lot label."))))

(defmethod initialize-instance :after ((lot heritage-lot) &key)
  (unless (typep (reserve-count lot) 'packet-count)
    (error "Restoration reserve must be a nonnegative packet count."))
  (unless (plusp (length (steward-name lot)))
    (error "Heritage lots need a steward.")))

(defmethod initialize-instance :after ((lot trial-lot) &key)
  (unless (typep (trial-limit lot) '(integer 1 *))
    (error "Trial distributions need a positive packet limit."))
  (unless (plusp (length (trial-name lot)))
    (error "Trial lots need a trial name.")))

(defmethod (setf packets) :before (value (lot seed-lot))
  (declare (ignore lot))
  (check-type value packet-count))

(defmethod (setf germination-rate) :before (value (lot seed-lot))
  (declare (ignore lot))
  (check-type value percentage))

(defgeneric available (lot)
  (:documentation "Packets that can be released in one distribution."))

(defmethod available ((lot seed-lot))
  (packets lot))

(defmethod available ((lot heritage-lot))
  (max 0 (- (call-next-method) (reserve-count lot))))

(defmethod available ((lot trial-lot))
  (min (call-next-method) (trial-limit lot)))

(defmethod available :around ((lot seed-lot))
  (if (< (germination-rate lot) +minimum-germination+)
      0
      (call-next-method)))

(defgeneric describe-lot (lot)
  (:documentation "Produce a public catalog label, including any restrictions."))

(defmethod describe-lot ((lot seed-lot))
  (format nil "~A ‘~A’" (crop-name lot) (variety-name lot)))

(defmethod describe-lot ((lot heritage-lot))
  (format nil "~A · steward ~A" (call-next-method) (steward-name lot)))

(defmethod describe-lot ((lot trial-lot))
  (format nil "~A · trial ~A" (call-next-method) (trial-name lot)))

(defmethod print-object ((lot seed-lot) stream)
  (print-unreadable-object (lot stream :type t :identity nil)
    (format stream "~A ~A (~D)"
            (lot-code lot) (variety-name lot) (packets lot))))

(defstruct (grower
             (:constructor make-grower (id name &key (district "central"))))
  (id "" :type string :read-only t)
  (name "" :type string)
  (district "" :type string))
