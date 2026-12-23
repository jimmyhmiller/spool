(import 'java.net.IDN)
(doseq [s ["bücher.de" "BÜCHER.DE" "a.b" "例え.テスト" "faß.de" "München-Ost.de" "例え。テスト" "" "." "a." "a..b" "pročprostěnemluvíčesky" "ليهمابتكلموشعربي؟" "3年B組金八先生" "xn--bcher-kva.de" "XN--BCHER-KVA.de" "xn--zzz" "xn--a" "a_b" "-a" "ﬁx.com" (apply str (repeat 64 "a")) (apply str (repeat 40 "ü")) "xn--ü" "a b"]]
  (println (pr-str s) (for [f [#(IDN/toASCII s) #(IDN/toUnicode s) #(IDN/toUnicode (IDN/toASCII s)) #(IDN/toASCII s IDN/USE_STD3_ASCII_RULES)]] (try (f) (catch Exception e (str (class e) (ex-message e)))))))
