;; Keep eight native threads active in the same twenty size classes.
;; Each round allocates only a few KiB per thread. Charging a full page
;; per class against a fixed small budget can force GC on every round.
(import '[java.util.concurrent CyclicBarrier TimeUnit])
(let [n 8 sizes 20 rounds 48
      gate (CyclicBarrier. n)
      results (object-array n)
      worker (fn [i]
               (let [slots (object-array sizes)]
                 (dotimes [turn rounds]
                   (.await gate 10 TimeUnit/SECONDS)
                   (dotimes [j sizes]
                     (let [b (byte-array (* 16 (inc j)))]
                       (aset-byte b 0 (byte (+ turn i)))
                       (aset slots j b))))
                 (aset results i slots)))
      threads (mapv (fn [i] (Thread. #(worker i))) (range n))]
  (doseq [^Thread t threads] (.start t))
  (doseq [^Thread t threads] (.join t))
  (System/gc)
  (dotimes [i n]
    (dotimes [j sizes]
      (let [^bytes b (aget ^objects (aget results i) j)]
        (assert (= (* 16 (inc j)) (alength b)))
        (assert (= (+ (dec rounds) i) (aget b 0)))))))
(println "Allocation caches OK")
