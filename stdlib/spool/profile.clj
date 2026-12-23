(ns spool.profile
  "Shows where a program spends its time.

    (profile (my.app/run))                 the value, after a report is printed
    (profile {:flame \"out.html\"} (run))    and a flame graph to look at

  or for a whole program, spool profile FILE | -m NAMESPACE.

  A thread looks at the stacks of all others about a thousand times a second. That
  needs no preparation of the code, and what it finds includes clojure.core and
  libraries. A look takes some hundredths of a millisecond, for which all threads
  stop. Only what runs is counted, not what waits, unless :waiting is given.

  A function that was compiled into its caller has no frame of its own, so its
  time is the caller's. Lines are known for code that was compiled with them."
  (:require [clojure.java.io :as io]
            [clojure.main :as main]
            [clojure.string :as str]
            [spool.host :as host])
  (:import (java.lang.management ManagementFactory)))

(defonce ^:private running (atom nil))

(defn- function-name
  "What the source calls the function of a class: ns/name, and ns/name/fn for one in it."
  [class-name]
  (-> (main/demunge class-name)
      (str/replace #"(--|__)\d+" "")
      (str/replace #"/eval\d+" "/eval")
      ;; A version of a function for numbers in registers.
      (str/replace #"/(integer|floating|float|double|long|scalar)-[\w-]+$" "")))

(def ^:private frame-of
  (memoize (fn [class-name file line]
             (cond-> {:fn (function-name class-name)}
               file (assoc :file file)
               (pos? line) (assoc :line line)))))
(defn- frame [^StackTraceElement e] (frame-of (.getClassName e) (.getFileName e) (.getLineNumber e)))

(defn- look!
  "Adds a look at the threads to COUNTS, a map from [thread stack] to a number."
  [counts own waiting?]
  (reduce (fn [counts [_ fiber ^Thread thread state _ _ _ _ _ stack]]
            (if (and (not (identical? thread own)) (pos? (alength ^objects stack))
                     (or waiting? (= 1 state)))
              (update counts [(if fiber "fibers" (.getName thread)) (vec stack)] (fnil inc 0))
              counts))
          counts (host/task-snapshot true)))

(defn start!
  "Begins to look at what runs. Options:

    :interval-ms  the time between two looks, 1 if it is not given
    :waiting      true to count threads and fibers that wait, too"
  ([] (start! nil))
  ([{:keys [interval-ms waiting] :or {interval-ms 1}}]
   (when-not (pos? interval-ms) (throw (IllegalArgumentException. ":interval-ms must be more than 0")))
   (let [stop (promise) result (promise)
         me (Thread. (fn []
                       (let [began (System/nanoTime) own (Thread/currentThread)]
                         (deliver result
                                  (try
                                    (loop [counts {} looks 0]
                                      (if (realized? stop)
                                        {:counts counts :looks looks :nanos (- (System/nanoTime) began)}
                                        (let [counts (look! counts own waiting)]
                                          (Thread/sleep (long interval-ms) (int (* 1000000 (- interval-ms (long interval-ms)))))
                                          (recur counts (inc looks)))))
                                    (catch Throwable e {:error e})))))
                     "profiler")]
     (when-not (compare-and-set! running nil {:stop stop :result result})
       (throw (IllegalStateException. "The profiler runs already")))
     (.setDaemon me true)
     (.start me)
     nil)))

(defn- shown
  "The frames of a stack from the outermost to the innermost, without those that
  only started the profiler. nil if the profiler itself was at work."
  [stack]
  (let [frames (mapv frame (rseq stack))
        i (last (keep-indexed (fn [i f] (when (= "spool.profile/profile-call" (:fn f)) i)) frames))]
    (if-not i
      frames
      (let [own (subvec frames (inc i))]
        (when-not (or (empty? own) (str/starts-with? (str (:fn (first own))) "spool.profile/"))
          own)))))

(defn stop!
  "Ends what start! began. Returns a profile:

    :ms      how long it took
    :looks   how often the threads were looked at
    :stacks  maps of :thread, :stack from the outermost call to the innermost, each
             {:fn :file :line}, and :count, how often it was seen there"
  []
  (let [{:keys [stop result]} (or @running (throw (IllegalStateException. "The profiler does not run")))]
    (deliver stop true)
    (let [{:keys [counts looks nanos error]} @result]
      (reset! running nil)
      (when error (throw error))
      {:ms (/ nanos 1e6) :looks looks
       :stacks (->> counts
                    (keep (fn [[[thread stack] n]] (when-let [frames (seq (shown stack))] [{:thread thread :stack (vec frames)} n])))
                    (reduce (fn [m [k n]] (update m k (fnil + 0) n)) {})
                    (mapv (fn [[k n]] (assoc k :count n))))})))

;; -- what it says ----------------------------------------------------------------------

(defn- total [profile] (reduce + (map :count (:stacks profile))))
(defn- per-look
  "Milliseconds that one sighting stands for."
  [{:keys [ms looks]}] (if (pos? looks) (/ ms looks) 0.0))

(defn functions
  "Maps of :fn, :self-ms, the time in the function itself, and :total-ms, with what it
  called, the most time of its own first."
  [profile]
  (let [unit (per-look profile) add (fnil + 0)]
    (->> (:stacks profile)
         (reduce (fn [m {:keys [stack count]}]
                   (update-in (reduce (fn [m f] (update-in m [f :all] add count)) m (distinct (map :fn stack)))
                              [(:fn (peek stack)) :self] add count))
                 {})
         (map (fn [[f {:keys [self all] :or {self 0}}]] {:fn f :self-ms (* unit self) :total-ms (* unit all)}))
         (sort-by (juxt (comp - :self-ms) (comp - :total-ms) :fn)))))

(defn lines
  "Maps of :file, :line, :fn and :self-ms, the most time first. The line of a stack is
  the innermost one that is known."
  [profile]
  (->> (:stacks profile)
       (keep (fn [{:keys [stack count]}] (when-let [f (some #(when (:line %) %) (rseq stack))] [f count])))
       (reduce (fn [m [f n]] (update m f (fnil + 0) n)) {})
       (map (fn [[f n]] (assoc f :self-ms (* n (per-look profile)))))
       (sort-by (juxt (comp - :self-ms) :file :line))))

(defn report
  "Prints the functions and lines with the most time, :limit of them, 15 if it is not given."
  ([profile] (report profile nil))
  ([profile {:keys [limit] :or {limit 15}}]
   (let [n (total profile) all (* n (per-look profile))
         percent (fn [x] (format "%5.1f%%" (if (pos? all) (* 100.0 (/ x all)) 0.0)))]
     (println (format "%.0f ms, looked at %d times, %.0f ms of work" (double (:ms profile)) (:looks profile) (double all)))
     (when (pos? n)
       (println "\n    self   total  function")
       (doseq [{:keys [fn self-ms total-ms]} (take limit (functions profile))]
         (println (str "  " (percent self-ms) "  " (percent total-ms) "  " fn)))
       (when-let [ls (seq (take limit (lines profile)))]
         (println "\n    self  line")
         (doseq [{:keys [fn file line self-ms]} ls]
           (println (str "  " (percent self-ms) "  " file ":" line "  " fn)))))
     (flush))))

(defn write-folded
  "Writes the stacks as tools for flame graphs read them: a line for each, outermost
  call first, with the number of times it was seen."
  [profile file]
  (spit file (->> (:stacks profile)
                  (map (fn [{:keys [thread stack count]}] [(str/join ";" (cons thread (map :fn stack))) count]))
                  (reduce (fn [m [k n]] (update m k (fnil + 0) n)) (sorted-map))
                  (map (fn [[k n]] (str k " " n "\n")))
                  str/join)))

(defn- tree [profile]
  (reduce (fn [t {:keys [thread stack count]}]
            (loop [t (update t :n + count) path [] [f & more] (cons thread (map :fn stack))]
              (if f
                (let [path (conj path :kids f)] (recur (update-in t (conj path :n) (fnil + 0) count) path more))
                t)))
          {:n 0} (:stacks profile)))

(defn- as-json [label {:keys [n kids]}]
  (str "[" (pr-str label) "," n ",["
       (str/join "," (map (fn [[k v]] (as-json k v)) (sort-by (comp - :n val) kids))) "]]"))

(def ^:private page
  "<!doctype html><meta charset=utf-8><title>Flame graph</title>
<style>body{font:13px system-ui;margin:16px;background:Canvas;color:CanvasText;color-scheme:light dark}
#g{position:relative}#g div{position:absolute;box-sizing:border-box;height:19px;overflow:hidden;white-space:nowrap;padding:1px 4px;border:1px solid Canvas;border-radius:3px;cursor:pointer;color:#222}
#g div:hover{filter:brightness(1.12)}#g .dim{opacity:.25}#s{height:1.5em}input{font:inherit;padding:2px 6px}</style>
<p><input id=q placeholder='Find a function'> Click a call to see it alone, and one above it to go back.<p id=s>&nbsp;<div id=g></div>
<script>const root=/*DATA*/,ms=/*MS*/,g=document.getElementById('g'),s=document.getElementById('s'),q=document.getElementById('q');let top_=[root];
function hue(t){let h=0;for(const c of t.split('/')[0])h=(h*31+c.charCodeAt(0))%360;return h}
function show(){g.textContent='';let deep=0;const w=g.clientWidth,find=q.value.toLowerCase();
function bar(n,x,width,d){if(width<1)return;deep=Math.max(deep,d);const e=document.createElement('div');
e.style.left=x+'px';e.style.width=width+'px';e.style.top=d*20+'px';e.style.background=`hsl(${hue(n[0])} 65% ${70+d%2*5}%)`;e.textContent=n[0];
if(find&&!n[0].toLowerCase().includes(find))e.className='dim';
e.onmouseenter=()=>s.textContent=`${n[0]}: ${(n[1]*ms).toFixed(1)} ms, ${(100*n[1]/root[1]).toFixed(1)}%`;return e}
function put(n,x,width,d,path){const e=bar(n,x,width,d);if(!e)return;e.onclick=()=>{top_=path;show()};g.append(e);let at=x;for(const k of n[2]){const kw=width*k[1]/n[1];put(k,at,kw,d+1,[...path,k]);at+=kw}}
top_.slice(0,-1).forEach((n,i)=>{const e=bar(n,0,w,i);e.onclick=()=>{top_=top_.slice(0,i+1);show()};g.append(e)});
put(top_[top_.length-1],0,w,top_.length-1,top_);g.style.height=(deep+1)*20+'px'}
q.oninput=show;onresize=show;show()</script>")

(defn write-flame-graph
  "Writes a page that shows the calls as bars, as wide as the time that they took. It
  needs nothing else, and can be sent to somebody."
  [profile file]
  (spit file (-> page
                 (str/replace "/*DATA*/" (str/re-quote-replacement (str/replace (as-json "all" (tree profile)) "<" "\\u003c")))
                 (str/replace "/*MS*/" (str (double (per-look profile)))))))

(defn profile-call
  "Calls F while the profiler looks, and reports as `profile` does."
  [{:keys [flame folded quiet] :as options} f]
  (start! options)
  (let [p (volatile! nil)
        value (try (f) (finally (vreset! p (stop!))))]
    (when flame (write-flame-graph @p flame))
    (when folded (write-folded @p folded))
    (if quiet
      {:value value :profile @p}
      (do (report @p options) value))))

(defmacro profile
  "Evaluates BODY, prints where the time went, and returns the value. A map before it
  has options, those of start! and report, and

    :flame   a file for a flame graph, a page to open in a browser
    :folded  a file for the stacks as other tools read them
    :quiet   true to print nothing and return {:value :profile}"
  [& body]
  (let [[options body] (if (and (map? (first body)) (next body)) [(first body) (rest body)] [nil body])]
    `(profile-call ~options (fn [] ~@body))))

(defn measure-call [f]
  (let [bean (ManagementFactory/getThreadMXBean)
        cpu (.getCurrentThreadCpuTime bean) began (System/nanoTime)
        value (f)]
    {:value value :ms (/ (- (System/nanoTime) began) 1e6) :cpu-ms (/ (- (.getCurrentThreadCpuTime bean) cpu) 1e6)}))

(defmacro measure
  "A map of the :value of BODY, the :ms it took and the :cpu-ms that this thread worked."
  [& body] `(measure-call (fn [] ~@body)))
