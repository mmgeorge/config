(defpackage #:seed-library
  (:use #:cl)
  (:nicknames #:seeds)
  (:export
   ;; Catalog and seasonal stock.
   #:make-library #:add-lot #:find-lot #:map-lots
   #:seed-lot #:heritage-lot #:trial-lot #:lot-code #:crop-name #:variety-name
   #:packets #:available #:describe-lot #:germination-rate
   #:grower #:grower-id #:make-grower #:grower-name
   ;; Distribution and returns.
   #:make-request #:distribute #:replenish #:request-quantity
   #:short-supply #:requested #:remaining #:take-available #:skip-request
   #:allocation #:allocation-quantity #:allocation-code #:allocation-grower
   #:with-desk #:with-stock-change
   ;; Reports.
   #:bulletin #:issue-receipt #:season-summary))

(defpackage #:seed-library.demo
  (:use #:cl)
  (:import-from #:seed-library
                #:make-library #:make-grower #:add-lot #:make-request
                #:with-desk #:distribute #:replenish #:bulletin
                #:issue-receipt #:season-summary)
  (:export #:run))
