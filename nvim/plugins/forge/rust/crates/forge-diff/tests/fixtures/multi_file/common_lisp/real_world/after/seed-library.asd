(asdf:defsystem "seed-library"
  :description "Seasonal packet lending for a community seed library"
  :version "0.1.0"
  :depends-on ()
  :serial t
  :components ((:file "package")
               (:file "catalog")
               (:file "stock")
               (:file "distribution")
               (:file "bulletin")
               (:file "demo")))
