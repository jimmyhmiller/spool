;; Optional data import. Run with the reference JDK once. Both the
;; compiler and AOT applications link the resulting immutable tables.
(ns character-data
  (:import (java.io ByteArrayOutputStream DataOutputStream FileOutputStream)
           (java.util.zip Deflater DeflaterOutputStream)
           (java.nio.charset StandardCharsets)))
(set! *warn-on-reflection* true)
(assert (= 21 (.feature (Runtime/version))) "Use JDK 21 for the Jolt Unicode profile")
(defn word [^DataOutputStream out x] (.writeInt out (Integer/reverseBytes (int x))))
(defmacro flags [cp & names]
  (reduce (fn [a [idx sym]]
            `(bit-or ~a (if (~(symbol "Character" (name sym)) (int ~cp)) ~(bit-shift-left 1 idx) 0)))
          0 (map-indexed vector names)))
(defn properties [^long cp]
  [(flags cp isDefined isLetter isDigit isLetterOrDigit isLowerCase isUpperCase isTitleCase
          isWhitespace isSpaceChar isISOControl isAlphabetic isIdeographic isIdentifierIgnorable
          isJavaIdentifierStart isJavaIdentifierPart isUnicodeIdentifierStart isUnicodeIdentifierPart
          isMirrored isEmoji isEmojiPresentation isEmojiModifier isEmojiModifierBase
          isEmojiComponent isExtendedPictographic)
   (Character/getType (int cp))
   (Character/getDirectionality (int cp))
   (- (Character/toLowerCase (int cp)) cp)
   (- (Character/toUpperCase (int cp)) cp)
   (- (Character/toTitleCase (int cp)) cp)
   (Character/getNumericValue (int cp))
   (Character/digit (int cp) 36)])
(defn name-row [^long cp]
  (when-let [^String s (Character/getName (int cp))]
    (let [suffix (str " " (.toUpperCase (Integer/toHexString (int cp)) java.util.Locale/ROOT))]
      (if (.endsWith s suffix)
        [true (subs s 0 (- (.length s) (.length suffix)))]
        [false s]))))
(let [runs (ByteArrayOutputStream.)
      names (ByteArrayOutputStream.)
      os (DataOutputStream. runs)
      ns-out (DataOutputStream. names)]
  (loop [cp 0 prev nil last-name nil]
    (when (<= cp Character/MAX_CODE_POINT)
      (let [props (properties cp)
            nm (name-row cp)]
        (when (not= props prev) (word os cp) (doseq [x props] (word os x)))
        (when (not= nm last-name)
          (let [[prefix? ^String text] nm
                bytes (.getBytes (or text "") StandardCharsets/US_ASCII)]
            (word ns-out cp)
            (word ns-out (if prefix? (- (alength bytes)) (alength bytes)))
            (.write ns-out bytes)))
        (recur (inc cp) props nm))))
  (with-open [out (DataOutputStream. (FileOutputStream. ^String (first *command-line-args*)))]
    (word out 0x31484343)
    (word out (quot (.size runs) 36))
    (word out (.size names))
    (.writeTo runs out)
    (with-open [compressed (DeflaterOutputStream. out (Deflater. 9))] (.writeTo names compressed))))
