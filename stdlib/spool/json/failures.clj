(ns spool.json.failures
  "The exceptions of Cheshire and jsonista, which are those of Jackson: its own
  if the library is there, and otherwise those of spool.java.jackson."
  (:require [spool.json.diagnosis :refer [diagnosis]])
  (:import (com.fasterxml.jackson.core JsonGenerationException JsonGenerator JsonLocation JsonParseException JsonParser)
           (com.fasterxml.jackson.core.io JsonEOFException)
           (com.fasterxml.jackson.databind JavaType JsonMappingException)
           (com.fasterxml.jackson.databind.exc InvalidDefinitionException MismatchedInputException)))

(defn- parser-at ^JsonParser [line column]
  (let [place (JsonLocation. nil -1 (int line) (int column))]
    (proxy [JsonParser] []
      (currentLocation [] place) (getCurrentLocation [] place) (currentTokenLocation [] place) (getTokenLocation [] place))))

(defn of-stream
  "The exception for E, which the parser threw for a text that is not known any
  more. That is E itself if it is not about the text."
  [e]
  (cond (not (.startsWith (str (ex-message e)) "JSON error")) e
        (instance? java.io.EOFException e) (JsonEOFException. nil nil (ex-message e))
        :else (JsonParseException. nil ^String (ex-message e) ^Throwable e)))
(defn of-text
  "The exception for a text that the parser refused with E. That is E itself if
  nothing is wrong with the text, as when a function for the keys threw it."
  [text strict e]
  (let [{:keys [kind message line column]} (diagnosis text strict)]
    (cond (nil? kind) e
          (= :eof kind) (JsonEOFException. (parser-at line column) nil message)
          (= :empty kind) (MismatchedInputException/from (parser-at line column) ^String message)
          :else (JsonParseException. (parser-at line column) ^String message))))

(defn unwritable "A value has no JSON form, for Cheshire." [message] (JsonGenerationException. ^String message))
(defn undefined "A class has no JSON form, for jsonista." [message]
  (InvalidDefinitionException/from ^JsonGenerator (cast JsonGenerator nil) ^String message ^JavaType (cast JavaType nil)))
(defn unmappable "A value within a map or a list has none, for jsonista."
  ([message] (unmappable message nil))
  ([message cause] (JsonMappingException. nil ^String message ^Throwable cause)))
