;; Calls with arguments that they are not for, and other cases where Jolt, which Spool
;; comes from, and the JVM differ.
(defmacro t [& fs] `(do ~@(map (fn [f] `(println '~f "=>" (try (pr-str ~f) (catch Throwable e# (pr-str (class e#) (some-> (ex-message e#) (clojure.string/replace #" \(.*" ""))))))) fs)))
(def n (identity nil))
(t (+ n) (* n) (+ "a") (+ \a) (name 1) (bytes n) (ints n) 
   (alength n) (alength [1]) (alength "a") (aget (int-array 3) 5) (aget (object-array 2) -1) (aset (int-array 2) 2 1) (aset (object-array 1) 7 nil) (aget (long-array 1) 3)
   (unchecked-long \a) (unchecked-int \a) (find-var 'nope-ns/x) (find-var 'clojure.core/nope) (find-var 'x)
   (coll? (eduction (map inc) [1])) (sequential? (eduction (map inc) [1])) (vec (eduction (halt-when (fn [x] (> x 2))) [1 1 2 3])) (into [] (halt-when (fn [x] (> x 2))) [1 1 2 3])
   (.formatted "%s!" (to-array ["x"])) (.formatted "%s-%d" (to-array ["x" 2])) 
   (str (java.net.URL. "FILE:/a")) (str (java.net.URL. "file:////any/x")) (java.net.URL. "bogus://x") (java.net.URL. "x") (str (java.net.URL. "HTTP://A.com/b"))
   (vec (keys [1 2])) (vec (keys ["ab"])) (vec (vals [[:a 1 2]]))
   (let [m (reify java.util.Map (get [_ k] 42) (containsKey [_ k] true) (size [_] 7) (entrySet [_] #{(first {1 2})}))] [(get m :x) (:x m) (get m :x 5) (contains? m 1) (count m) (seq m)])
   (try (throw "boom") (catch Throwable e (class e))) (mapv str (seq (java.nio.file.Paths/get "a/b" (into-array String [])))) (map str (.toPath (java.io.File. "/x/y")))
   
   
   (mapv int (String. (byte-array (map unchecked-byte [0x80 0x81 0x41])) "windows-1252")) (mapv int (String. (byte-array (map unchecked-byte [0x82 0x41])) "Shift_JIS")) (mapv int (String. (byte-array (map unchecked-byte [0x82 0xA0 0x82])) "Shift_JIS")) (mapv int (String. (byte-array (map unchecked-byte [0xFF 0x41])) "GBK")) (mapv int (String. (byte-array (map unchecked-byte [0xe2 0x82])) "UTF-8")) (mapv int (String. (byte-array (map unchecked-byte [0xff 0xd8 0x41])) "UTF-16"))
   (enumeration-seq (.keys (java.util.Hashtable. {1 2}))) (enumeration-seq (.elements (java.util.Hashtable. {1 2}))))
(defn class-of-error [f] (try (f) :none (catch Throwable e (class e))))
(println (map class-of-error [#(- n) #(var-get n) #(name n) #(namespace n) #(parse-uuid n) #(parse-long n) #(bigdec n) #(bigint n) #(subvec n 0) #(aclone n) #(aget n 0)
                              #(throw nil) #(n 1) #(update {} :a nil) #(apply n []) #(reduce n [1 2]) #(nth [1] 5) #(nth '(1) 5) #([1] 2)]))
