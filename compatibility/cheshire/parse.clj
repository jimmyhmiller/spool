;; cheshire.parse for spool. See cheshire.core.
;;
;; cheshire is Copyright (c) 2011 Matthew Lee Hinman, under the MIT License
;; (licenses/MIT-cheshire.txt).

(ns cheshire.parse
  "What changes how cheshire.core reads.")

(def ^:dynamic *use-bigdecimals?* "Read numbers with a fraction as BigDecimal." false)
(def ^:dynamic *chunk-size* "How many elements of an array cheshire reads at a time. Has no effect here." 32)
