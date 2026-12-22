(require '[spool.ffi :as ffi])
(ffi/load-library (System/getenv "COIL_TEST_ABI"))

(ffi/defcfn words "words8" [:long :long :long :long :long :long :long :long] :long)
(ffi/defcfn echo-word "identity_word" [:long] :long)
(ffi/defcfn fail-with "with_errno" [:int] :long {:capture-native-error true})
(ffi/defcfn promoted "promoted" [:int :& :int8 :float :uint16] :int)
(ffi/defcfn formatted "snprintf" [:pointer :size_t :string :&] :int)
(assert (ffi/stack-args-correct?))
(dotimes [_ 3]
  (assert (= 204 (words 1 2 3 4 5 6 7 8)))
  (assert (= -1 (echo-word -1)))
  (assert (= 9223372036854775807 (echo-word 9223372036854775807)))
  (assert (= -9223372036854775808 (echo-word -9223372036854775808))))
(assert (try (echo-word "bad") false (catch Throwable _ true)))
(assert (= [-1 34] (fail-with 34)))
(assert (= 65542 (promoted 2 -2 1.75 65535)))
(ffi/with-alloc [p 64]
  (assert (= 6 (formatted p 64 "%ld/%.1f" 17 1.5)))
  (assert (= "17/1.5" (ffi/ptr->string p)))
  (assert (= 3 (formatted p 64 "%s" "abc")))
  (assert (= "abc" (ffi/ptr->string p))))

(def triple (ffi/layout [:struct [[:x :float] [:y :float] [:z :float]]]))
(def pair (ffi/layout [:struct [[:x :long] [:y :long]]]))
(def big (ffi/layout [:struct [[:x :long] [:y :long] [:z :long]]]))
(defn set-xyz [p layout x y z]
  (ffi/write-field p layout :x x)
  (ffi/write-field p layout :y y)
  (ffi/write-field p layout :z z))
(defn xyz [p layout] (mapv #(ffi/read-field p layout %) [:x :y :z]))
(ffi/defcfn rotate "rotate"
  [[:by-value [:struct [[:x :float] [:y :float] [:z :float]]]]]
  [:by-value [:struct [[:x :float] [:y :float] [:z :float]]]])
(ffi/defcfn adjust "adjust"
  [[:by-value [:struct [[:x :long] [:y :long] [:z :long]]]]]
  [:by-value [:struct [[:x :long] [:y :long] [:z :long]]]])
(ffi/defcfn spill "spill"
  [:long :long :long :long :long :long :long
   [:by-value [:struct [[:x :long] [:y :long]]]] :int8 :int16 :long] :long)
(ffi/defcfn spill-fp "spill_fp"
  [:float :float :float :float :float :float :float
   [:by-value [:struct [[:x :float] [:y :float] [:z :float]]]] :float :double] :double)
(ffi/with-layout [p pair]
  (ffi/write-field p pair :x 2)
  (ffi/write-field p pair :y -3)
  (assert (= 239 (spill 1 2 3 4 5 6 7 p -3 200 19))))
(ffi/with-layout [a triple]
  (ffi/with-layout [b triple]
    (set-xyz a triple 1.0 2.0 3.0)
    (assert (= 42.5 (spill-fp 1 2 3 4 5 6 7 a 8 0.5)))
    (assert (= b (rotate b a)))
    (assert (= [2.0 3.0 1.0] (mapv double (xyz b triple))))))
(ffi/with-layout [a big]
  (ffi/with-layout [b big]
    (set-xyz a big 23 42 -7)
    (assert (= b (adjust b a)))
    (assert (= [24 42 -8] (xyz b big)))
    (assert (= [23 42 -7] (xyz a big)))))

(ffi/defcfn roundtrip "roundtrip" [:pointer] :double)
(ffi/defcfn callback-big "callback_big" [:pointer] :long)
(ffi/defcfn worker "call_worker" [:pointer] :long :blocking)
(let [f (ffi/foreign-callable
          (fn [out in] (rotate out in))
          [[:by-value [:struct [[:x :float] [:y :float] [:z :float]]]]]
          [:by-value [:struct [[:x :float] [:y :float] [:z :float]]]])
      g (ffi/foreign-callable
          (fn [out in] (adjust out in))
          [[:by-value [:struct [[:x :long] [:y :long] [:z :long]]]]]
          [:by-value [:struct [[:x :long] [:y :long] [:z :long]]]])]
  (try
    (assert (= 132.0 (roundtrip f)))
    (assert (= -476 (callback-big g)))
    (finally (ffi/free-callable f) (ffi/free-callable g))))
(def through-pointer (ffi/pointer-fn [:long] :long))
(dotimes [i 5]
  (let [f (ffi/foreign-callable (fn [x] (System/gc) (+ x i)) [:long] :long :collect-safe)]
    (try
      (assert (= (+ i 41) (worker f)))
      (assert (= (+ i 9) (through-pointer f 9)))
      (finally (ffi/free-callable f)))))
(let [f (ffi/foreign-callable (fn [_] (throw (ex-info "from callback" {}))) [:long] :long)]
  (try
    (assert (= "from callback" (try (through-pointer f 9) (catch Exception ex (ex-message ex)))))
    (finally (ffi/free-callable f))))
(println "Native ABI OK")
