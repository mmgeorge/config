(in-package #:seed-library.demo)

(defun spring-collection ()
  "Create a fresh lending desk for the spring seed exchange."
  (let ((library (make-library "Bibliothèque des semences" 2026)))
    (with-desk (library)
      (add-lot (make-instance 'seeds:heritage-lot
                              :code "B-04" :crop "Bean" :variety "Cœur de pigeon"
                              :packets 7 :reserve 3 :steward "Élodie Noël"
                              :notes '("Save the first dry pods for seed.")))
      (add-lot (make-instance 'seeds:trial-lot
                              :code "B-11" :crop "Bean" :variety "Blue Lake"
                              :packets 9 :trial "Salt spray tolerance" :limit 2))
      (add-lot (make-instance 'seeds:seed-lot
                              :code "T-12" :crop "Tomato" :variety "Sungold"
                              :packets 8 :germination 92))
      (add-lot (make-instance 'seeds:seed-lot
                              :code "T-15" :crop "Tomato" :variety "Brandywine"
                              :packets 5 :germination 52
                              :notes '("Retest before distribution."))))
    library))

(defun run (&optional (stream *standard-output*))
  "Issue a mixed order, collect saved seed and print the closing bulletin."
  (let ((person (make-grower "G-205" "Agnès Roy" :district "Rive Gauche")))
    (with-desk ((spring-collection) :width 10)
      (bulletin :stream stream :include-held t)
      (multiple-value-bind (allocations deferred)
          (distribute person
                      (make-request "b-04" 6 :partial t)
                      (make-request "B-11" 4 :partial t)
                      (make-request "T-12" 2)
                      (make-request "T-15" 1 :partial t))
        (issue-receipt person allocations stream)
        (when deferred
          (format stream "~&Deferred ~D request~:P.~%" (length deferred))))
      (multiple-value-bind (total free) (replenish person "B-04" 5)
        (format stream "~&Bean stock: ~D total, ~D available.~%" total free))
      (bulletin :crop "Bean" :stream stream)
      (multiple-value-bind (issued deposited participants) (season-summary)
        (format stream "~&~D issued · ~D deposited · ~D grower~:P~%"
                issued deposited participants)))))
