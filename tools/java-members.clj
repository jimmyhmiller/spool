;; Writes src/host/java-members.coil, what java.lang.Class answers about the
;; classes of Java that this runtime has, from those of a JVM:
;;   SPOOL_HOME=$PWD build/spool -e '(run! println (sort (spool.host/known-classes)))' > build/known-classes
;;   java -cp CLOJURE-1.12-AND-SPEC clojure.main tools/java-members.clj build/known-classes > src/host/java-members.coil
;; A member whose name is nowhere in the sources of this runtime is left out, as
;; nothing implements it. If it is static, its name is in an entry N with those of all
;; the others, as the compiler refuses a member that the JVM doesn't have. An interface also has an entry I with all its methods,
;; as name/count, or name/count? for one with a body. The interfaces of Clojure
;; have nothing else. The modifiers of an interface are in its entry I, those of
;; another class in a last entry C, unless it is just public.
(require '[clojure.string :as str] '[clojure.java.io :as io])
(import '(java.lang.reflect Modifier))
(let [static? #(Modifier/isStatic (.getModifiers %))
      implemented (into #{} (for [dir ["src" "stdlib"] f (file-seq (io/file dir))
                                  :when (re-find #"\.(coil|clj)$" (.getName f))
                                  :when (not= "java-members.coil" (.getName f))
                                  :let [text (slurp f)]
                                  ;; and the methods of a deftype
                                  word (concat (str/split text #"[\s\"]+") (map second (re-seq #"\((\w+)\s+\[" text)))]
                              word))
      public? #(Modifier/isPublic (.getModifiers %))
      names #(str/join "," (map (fn [c] (.getName c)) (.getParameterTypes %)))
      implemented? #(implemented (.getName %))
      classes (for [n (str/split-lines (slurp (first *command-line-args*)))
                    :let [c (try (Class/forName n false (ClassLoader/getSystemClassLoader)) (catch Throwable _))]
                    :when (and c (public? c) (re-find #"^(javax?|org\.xml\.sax)\." n))]
                c)
      listed (set classes)
      unlisted-above (fn [c]
                       (let [above (take-while some? (iterate #(.getSuperclass %) (some-> c .getSuperclass)))]
                         ;; The nearest of those that override each other counts.
                         (reduce (fn [found m]
                                   (if (some #(and (= (.getName %) (.getName m)) (= (names %) (names m)))
                                             (concat (.getDeclaredMethods c) found))
                                     found
                                     (conj found m)))
                                 []
                                 (for [a (take-while (complement listed) above) :when (and (public? a) (not= Object a))
                                       m (.getDeclaredMethods a) :when (not (.isSynthetic m))]
                                   m))))
      interface (fn [c]
                  (when (.isInterface c)
                    [(str "I;" (.getModifiers c) ";"
                          (str/join " " (sort (distinct (for [m (.getMethods c) :let [mods (.getModifiers m)] :when (not (Modifier/isStatic mods))]
                                                          (str (.getName m) "/" (.getParameterCount m) (when-not (Modifier/isAbstract mods) "?"))))))
                          ";;")]))
      line (fn [c]
             (str/join "|"
               (concat [(.getName c)]
                       (interface c)
                       (for [k (sort-by names (.getDeclaredConstructors c)) :when (and (public? k) (not (Modifier/isAbstract (.getModifiers c))))]
                         (str "K;" (.getModifiers k) ";;;" (names k)))
                       (for [f (sort-by #(.getName %) (.getDeclaredFields c)) :when (and (public? f) (implemented? f))]
                         (str "F;" (.getModifiers f) ";" (.getName f) ";" (.getName (.getType f)) ";"))
                       (for [m (sort-by (juxt #(.getName %) names)
                                        ;; Those of an abstract class above that has no line of its own are its too.
                                        (concat (.getDeclaredMethods c) (unlisted-above c)))
                             :when (and (public? m) (implemented? m)
                                        ;; A synthetic one counts when it stands for the method of a hidden class above.
                                        (or (not (.isSynthetic m))
                                            (not-any? #(and (not (.isSynthetic %)) (= (.getName %) (.getName m)))
                                                      (.getDeclaredMethods c))))]
                         (str "M;" (.getModifiers m) ";" (.getName m) ";" (.getName (.getReturnType m)) ";" (names m)))
                       [(str "N;0;;;" (str/join "," (sort (distinct (for [m (concat (.getFields c) (.getMethods c))
                                                                         :when (and (static? m) (or (not (implemented? m)) (not= c (.getDeclaringClass m))))]
                                                                     (.getName m))))))]
                       (when-not (or (.isInterface c) (= 1 (.getModifiers c))) [(str "C;" (.getModifiers c) ";;;")]))))]
  (println ";;; Generated by tools/java-members.clj. Do not edit.")
  (println ";;; A line for each class: its name, then its constructors (K), fields (F) and")
  (println ";;; methods (M) as kind;modifiers;name;type;parameters. N has the names of the")
  (println ";;; static members that are not listed.")
  (println "(module clj.java-members)")
  (println "(defn table [] (-> String)")
  (print "\"")
  (doseq [c classes :let [l (line c)] :when (re-find #"\|[^N]" l)] (println l))
  (with-open [jar (java.util.jar.JarFile. (io/file (.getLocation (.getCodeSource (.getProtectionDomain clojure.lang.RT)))))]
    (doseq [entry (sort (map #(.getName %) (enumeration-seq (.entries jar))))
            :when (re-matches #"clojure/lang/[^/]+\.class" entry)
            :let [c (Class/forName (str/replace (subs entry 0 (- (count entry) 6)) "/" ".") false (ClassLoader/getSystemClassLoader))]
            :when (.isInterface c)]
      (println (str/join "|" (cons (.getName c) (interface c))))))
  (println "\")")
  (println ";;; The public abstract classes of Clojure itself, which the table lacks.")
  (print "(defn abstract [] (-> String) \" ")
  (with-open [jar (java.util.jar.JarFile. (io/file (.getLocation (.getCodeSource (.getProtectionDomain clojure.lang.RT)))))]
    (doseq [entry (sort (map #(.getName %) (enumeration-seq (.entries jar))))
            :when (re-matches #"clojure/lang/[^/]+\.class" entry)
            :let [c (Class/forName (str/replace (subs entry 0 (- (count entry) 6)) "/" ".") false (ClassLoader/getSystemClassLoader))]
            :when (and (public? c) (not (.isInterface c)) (Modifier/isAbstract (.getModifiers c)))]
      (print (str (.getName c) " "))))
  (println "\")"))
