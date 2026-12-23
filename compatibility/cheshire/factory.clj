;; cheshire.factory for spool, implementing the public API of cheshire
;; (github.com/dakrone/cheshire) without Jackson.
;;
;; cheshire is Copyright (c) 2011 Matthew Lee Hinman, under the MIT License
;; (licenses/MIT-cheshire.txt).

(ns cheshire.factory
  "The options of cheshire's factories. A factory is a map of options here. The binary
  formats Smile and CBOR, and options for text that is not JSON, are not supported and
  say so.")

(def default-date-format "yyyy-MM-dd'T'HH:mm:ss'Z'")

(defonce default-factory-options
  {:auto-close-source false :allow-comments false :allow-unquoted-field-names false :allow-single-quotes false
   :allow-unquoted-control-chars true :allow-backslash-escaping false :allow-numeric-leading-zeros false
   :allow-non-numeric-numbers false :allow-trailing-comma false :intern-field-names false :canonicalize-field-names false
   :escape-non-ascii false :quote-field-names true :strict-duplicate-detection false
   :max-input-document-length nil :max-input-token-count nil :max-input-name-length 50000 :max-input-nesting-depth 1000
   :max-input-number-length 1000 :max-input-string-length 20000000 :max-output-nesting-depth 1000})

(defn make-json-factory
  "A factory, which *json-factory* can be bound to."
  [opts]
  (doseq [k [:auto-close-source :allow-comments :allow-unquoted-field-names :allow-single-quotes :allow-unquoted-control-chars
             :allow-backslash-escaping :allow-numeric-leading-zeros :allow-non-numeric-numbers :allow-trailing-comma :quote-field-names
             :strict-duplicate-detection]
          :when (and (contains? opts k) (not= (boolean (k opts)) (k default-factory-options)))]
    (throw (UnsupportedOperationException. (str "cheshire.factory: the option " k " " (k opts) " is not supported"))))
  (merge default-factory-options opts))
(defn make-smile-factory [_] (throw (UnsupportedOperationException. "cheshire: the binary format Smile is not supported")))
(defn make-cbor-factory [_] (throw (UnsupportedOperationException. "cheshire: the binary format CBOR is not supported")))

(defonce json-factory (make-json-factory default-factory-options))
(def ^:dynamic *json-factory* "The factory to use instead of json-factory." nil)
(def ^:dynamic *smile-factory* nil)
(def ^:dynamic *cbor-factory* nil)
