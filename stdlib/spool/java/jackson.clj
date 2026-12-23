(ns spool.java.jackson
  "The exceptions of Jackson and what they need, for programs that catch those
  of Cheshire and jsonista. The classes of the library itself come first, if it
  is on the class path."
  (:require [spool.java :refer [defclass! defstatics!]]
            [spool.json.diagnosis :as diagnosis])
  (:import (com.fasterxml.jackson.core JsonLocation JsonParser)))

(defclass! "com.fasterxml.jackson.core.JsonLocation" ["java.lang.Object" "java.io.Serializable"]
  (fn [_source ^long offset ^long line ^long column]
    (proxy [Object] []
      (getLineNr [] line) (getColumnNr [] column) (getCharOffset [] offset) (getByteOffset [] -1) (getSourceRef [] nil)
      (offsetDescription [] (str "line: " line ", column: " column))
      (toString [] (diagnosis/source line column)))))

(defclass! "com.fasterxml.jackson.core.JsonParser" ["java.lang.Object" "java.io.Closeable"])
(defclass! "com.fasterxml.jackson.core.JsonGenerator" ["java.lang.Object" "java.io.Closeable" "java.io.Flushable"])
(defclass! "com.fasterxml.jackson.databind.JavaType" ["java.lang.Object" "java.io.Serializable" "java.lang.reflect.Type"])

(defn- failure
  "A proxy with a message, the place, which can be nil, and the exception that it stands for."
  [message place ^Throwable cause processor]
  (proxy [java.io.IOException] [message cause]
    (getMessage [] (let [m (or message "N/A")] (if place (str m "\n at " place) m)))
    (getOriginalMessage [] message) (getLocation [] place) (clearLocation [] nil) (getProcessor [] processor)))
(defn- place-of [parser] (when parser (.currentLocation ^JsonParser parser)))

(doseq [[name base] [["core.JacksonException" "java.io.IOException"]
                     ["core.JsonProcessingException" "com.fasterxml.jackson.core.JacksonException"]
                     ["core.exc.StreamReadException" "com.fasterxml.jackson.core.JsonProcessingException"]
                     ["core.exc.StreamWriteException" "com.fasterxml.jackson.core.JsonProcessingException"]
                     ["databind.DatabindException" "com.fasterxml.jackson.core.JsonProcessingException"]]]
  (defclass! (str "com.fasterxml.jackson." name) [base]))
(defclass! "com.fasterxml.jackson.core.JsonParseException" ["com.fasterxml.jackson.core.exc.StreamReadException"]
  (fn ([parser message] (failure message (place-of parser) nil parser))
    ([parser message x] (if (instance? Throwable x) (failure message (place-of parser) x parser) (failure message x nil parser)))
    ([parser message place cause] (failure message place cause parser))))
(defclass! "com.fasterxml.jackson.core.io.JsonEOFException" ["com.fasterxml.jackson.core.JsonParseException"]
  (fn [parser _token message] (failure message (place-of parser) nil parser)))
(defclass! "com.fasterxml.jackson.core.JsonGenerationException" ["com.fasterxml.jackson.core.exc.StreamWriteException"]
  (fn ([x] (if (instance? Throwable x) (failure (str x) nil x nil) (failure x nil nil nil)))
    ([message x] (if (instance? Throwable x) (failure message nil x nil) (failure message nil nil x)))
    ([message cause generator] (failure message nil cause generator))))

(defn- mapping
  "What makes an exception of databind from a parser or a generator."
  [processor message cause]
  (failure message (when (instance? JsonParser processor) (place-of processor)) cause processor))
(defmacro ^:private defmapping [name base]
  `(do (defclass! ~name [~base] (fn ([processor# message#] (mapping processor# message# nil)) ([processor# message# cause#] (mapping processor# message# (when (instance? Throwable cause#) cause#)))))
       (defstatics! ~name {"from" (fn ([processor# message#] (new ~(symbol name) processor# message#))
                                    ([processor# message# x#] (new ~(symbol name) processor# message# x#)))})))
(defmapping "com.fasterxml.jackson.databind.JsonMappingException" "com.fasterxml.jackson.databind.DatabindException")
(defmapping "com.fasterxml.jackson.databind.exc.MismatchedInputException" "com.fasterxml.jackson.databind.JsonMappingException")
(defmapping "com.fasterxml.jackson.databind.exc.InvalidDefinitionException" "com.fasterxml.jackson.databind.JsonMappingException")
