(require '[spool.ffi :as ffi])
(ffi/defcfn byte-count "strlen" [:string] :size_t)
(ffi/defcfn sort-bytes "qsort" [:pointer :size_t :size_t :pointer] :void)
(def point (ffi/layout [:struct [[:x :double] [:y :int32]]]))
(defn roundtrip []
  (assert (= 4 (byte-count "λπ")))
  (ffi/with-layout [p point]
    (ffi/write-field p point :x 3.25)
    (ffi/write-field p point :y -7)
    (assert (= [3.25 -7] [(ffi/read-field p point :x) (ffi/read-field p point :y)])))
  (let [a (byte-array [3 -2 4 3 0])
        cmp (ffi/foreign-callable
             (fn [x y] (- (ffi/read x :int8) (ffi/read y :int8)))
             [:pointer :pointer] :int32)]
    (try
      (ffi/with-byte-array-pointer a (fn [ptr size] (sort-bytes ptr size 1 cmp)))
      (assert (= [-2 0 3 3 4] (vec a)))
      (finally (ffi/free-callable cmp))))
  ;; Without the files for compiling, only names with a version are there on Linux.
(let [names (ffi/system-library-candidates "z")]
  (assert (= 2 (count (remove #(re-find #"\.so\.\d" %) names))))
  (when (= "Linux" (System/getProperty "os.name"))
    (assert (some #{"libz.so.1"} names))
    (assert (= {:path "libz.so.1"} (ffi/load-library (drop 2 names)))))
  (assert (:path (ffi/load-system-library "z"))))
(println "FFI OK"))
(roundtrip)
