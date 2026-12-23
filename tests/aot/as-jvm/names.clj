;; Names of locales, the normal forms of Unicode, and bean.
;; tests/aot/as-jvm-run compares what this prints with names.out, which a JVM has printed.
(import '(java.util Locale) '(java.io File) '(java.text Normalizer Normalizer$Form))
(defmacro t [& fs] `(do ~@(map (fn [f] `(println '~f "=>" (try (pr-str ~f) (catch Throwable e# (pr-str (class e#)))))) fs)))
(t (for [l [Locale/US Locale/GERMANY Locale/JAPANESE Locale/ROOT (Locale. "" "FR") (Locale. "xx" "YY")]
         in [Locale/US Locale/FRENCH Locale/GERMAN]]
     [(.getDisplayName l in) (.getDisplayLanguage l in) (.getDisplayCountry l in) (.getDisplayScript l in) (.getDisplayVariant l in)])
   (.getDisplayName Locale/UK) (.getDisplayName Locale/UK nil)
   (map (fn [l] [(.getISO3Language l) (.getISO3Country l)]) [Locale/US Locale/GERMANY Locale/ROOT])
   (into (sorted-map) (bean Locale/US))
   (= (.getTotalSpace (File. "/")) (.getTotalSpace (java.nio.file.Files/getFileStore (.toPath (File. "/"))))) (< 0 (.getUsableSpace (File. "/")) (.getTotalSpace (File. "/"))) (.getFreeSpace (File. "/nope"))
   (select-keys (bean (File. "a")) [:path :name :parent]))
(t (.getISO3Country (Locale. "xx" "YY")))
(def texts ["" "abc" "é" "e\u0301" "ﬁ①Å" "\ud55c\uae00" "각" "😀é" "ẛ̣" "a\u0323\u0302"])
(t (for [f [Normalizer$Form/NFC Normalizer$Form/NFD Normalizer$Form/NFKC Normalizer$Form/NFKD] s texts] [(vec (.toArray (.codePoints (Normalizer/normalize s f)))) (Normalizer/isNormalized s f)])
 (Normalizer/normalize (StringBuilder. "é") Normalizer$Form/NFD) (Normalizer/normalize nil Normalizer$Form/NFD) (Normalizer/normalize "a" nil) (Normalizer/isNormalized nil Normalizer$Form/NFD))
