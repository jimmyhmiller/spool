;; Write a class containing only a static initializer. This lets each test
;; change a single instruction or header field without depending on javac's
;; choice of bytecode or constant-pool order.
(ns fixture.reject
  (:import [java.io DataOutputStream FileOutputStream]))

(defn emit [name major code]
  (with-open [out (DataOutputStream. (FileOutputStream. (str "classes/" name ".class")))]
    (.writeInt out (unchecked-int 0xcafebabe))
    (.writeShort out 0)
    (.writeShort out major)
    (.writeShort out 8)
    (doseq [s [name "java/lang/Object" "<clinit>" "()V" "Code"]]
      (.writeByte out 1)
      (.writeUTF out s))
    (doseq [i [1 2]]
      (.writeByte out 7)
      (.writeShort out i))
    ;; Class, super, interfaces, fields, and one static ()V method
    ;; with one Code attribute.
    (doseq [v [0x21 6 7 0 0 1 8 3 4 1 5]]
      (.writeShort out v))
    (.writeInt out (+ 12 (count code)))
    (.writeShort out 1)
    (.writeShort out 0)
    (.writeInt out (count code))
    (doseq [op code] (.writeByte out op))
    (dotimes [_ 3] (.writeShort out 0))))

(defn result [name major code]
  (emit name major code)
  (try
    (Class/forName name)
    :ok
    (catch Throwable e (.getName (class e)))))

(assert (= :ok (result "ValidInitializer" 52 [0xb1])))
(assert (= "java.lang.UnsupportedClassVersionError" (result "TooNew" 999 [0xb1])))
(assert (= "java.lang.VerifyError" (result "Underflow" 52 [0x57 0xb1])))
(assert (= "java.lang.VerifyError" (result "BadBranch" 52 [0xa7 0 1 0xb1])))
(assert (= "java.lang.VerifyError" (result "WrongReturn" 52 [0x04 0xac])))
(with-open [out (DataOutputStream. (FileOutputStream. "classes/Truncated.class"))]
  (.writeInt out (unchecked-int 0xcafebabe)))
(assert (= :rejected (try (Class/forName "Truncated")
                          (catch ClassFormatError _ :rejected))))
(println "Class format and bytecode checks passed")
