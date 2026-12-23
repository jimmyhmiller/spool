(ns spool.deps.settings
  "What ~/.m2/settings.xml says of repositories: the users and passwords of
  servers, and mirrors. A repository is known by its name in :mvn/repos, which is
  the id of its server, as for the Clojure CLI."
  (:require [clojure.string :as str]
            [grenadine.xml :as xml]
            [spool.deps.io :refer [home-dir warn-once]])
  (:import (java.security MessageDigest)
           (java.util Arrays Base64)
           (javax.crypto Cipher)
           (javax.crypto.spec IvParameterSpec SecretKeySpec)))

(defn- children [node tag] (filter #(and (map? %) (= tag (:tag %))) (:content node)))
(defn- child [node & tags] (reduce (fn [n tag] (first (children n tag))) node tags))
(defn- text [node]
  (when node (not-empty (str/trim (apply str (filter string? (:content node)))))))

(defn- interpolated
  "S with what the environment and the properties of the system have for ${env.NAME}
  and ${name}. Others stay, as in Maven."
  [s]
  (when s
    (str/replace s #"\$\{([^}]+)\}"
                 (fn [[whole name]]
                   (or (if (str/starts-with? name "env.") (System/getenv (subs name 4)) (System/getProperty name)) whole)))))

(defn- parsed [path]
  (when (.exists (java.io.File. ^String path))
    (try (xml/parse (slurp path))
         (catch Exception e (throw (ex-info (str path ": " (ex-message e)) {:path path} e))))))

(defn- folder [] (str (or (home-dir) ".") "/.m2"))
(defn path "The settings of the user." [] (str (folder) "/settings.xml"))

(defn- read-settings []
  (let [root (parsed (path))
        field (fn [node tag] (interpolated (text (child node tag))))]
    {:servers (into {} (for [s (children (child root :servers) :server)]
                         [(field s :id) {:username (field s :username) :password (field s :password)}]))
     :mirrors (vec (for [m (children (child root :mirrors) :mirror)]
                     {:id (field m :id) :url (field m :url) :of (field m :mirrorOf)}))}))
(def ^:private settings (delay (read-settings)))

;; --- encrypted passwords --------------------------------------------------
;; `mvn --encrypt-password` writes {base64}: 8 bytes of salt, the length of a
;; padding, the text by AES in CBC mode, and the padding. The key and the first
;; block are the SHA-256 of the passphrase and the salt. The passphrase is the
;; master password, which settings-security.xml has in the same form.
(defn- sealed "What is between braces in S, or nil." [s]
  (second (re-find #"(?s)(?<!\\)\{(.*?)(?<!\\)\}" (or s ""))))

(defn- unseal [^String text ^String passphrase]
  (let [all (.decode (Base64/getMimeDecoder) text)
        salt (Arrays/copyOfRange all 0 8)
        end (- (alength all) (bit-and 0xff (aget all 8)))
        digest (doto (MessageDigest/getInstance "SHA-256") (.update (.getBytes passphrase "UTF-8")) (.update salt))
        made (.digest digest)
        cipher (doto (Cipher/getInstance "AES/CBC/PKCS5Padding")
                 (.init Cipher/DECRYPT_MODE (SecretKeySpec. (Arrays/copyOfRange made 0 16) "AES")
                        (IvParameterSpec. (Arrays/copyOfRange made 16 32))))]
    (String. (.doFinal cipher (Arrays/copyOfRange all 9 end)) "UTF-8")))

(defn- master []
  (let [file (or (System/getProperty "settings.security") (str (folder) "/settings-security.xml"))
        root (or (parsed file) (throw (ex-info (str "there is no " file " with the master password") {:path file})))]
    (if-let [to (text (child root :relocation))]
      (throw (ex-info (str file " refers to " to ", which Spool does not follow") {:path file}))
      (unseal (or (sealed (text (child root :master))) (throw (ex-info (str file " has no master password") {:path file})))
              "settings.security"))))

(defn- opened
  "The PASSWORD of the server ID, decrypted, or nil if it can't be: most
  repositories need none, so that is no reason to stop, as in Maven."
  [id password]
  (if-let [text (sealed password)]
    (try (unseal text (master))
         (catch Exception e
           (warn-once "The password of the server " id " in " (path) " can't be decrypted, so " id " is asked without it: " (ex-message e))
           nil))
    (or password "")))

;; --- answers ----------------------------------------------------------------
(defn- external? [url] (not (re-find #"^file:|^https?://(localhost|127\.0\.0\.1)([:/]|$)" url)))
(defn- mirrors?
  "Whether the mirrorOf pattern OF includes the repository ID at URL."
  [of id url]
  (let [parts (map str/trim (str/split (or of "") #","))]
    (and (not-any? #{(str "!" id)} parts)
         (boolean (some #(case % "*" true "external:*" (external? url)
                           "external:http:*" (and (external? url) (str/starts-with? url "http:"))
                           (= id %))
                        parts)))))

(defn route
  "Where to ask for the repository ID at URL, and as whom: {:id, :url, :username,
  :password}. A mirror takes the place of a repository, with a server of its own."
  [id url]
  (let [{:keys [servers mirrors]} @settings
        mirror (or (some #(when (= id (:of %)) %) mirrors)
                   (some #(when (mirrors? (:of %) id url) %) mirrors))
        id (if mirror (:id mirror) id)
        {:keys [username password]} (get servers id)
        password (when username (opened id password))]
    (cond-> {:id id :url (str/replace (if mirror (:url mirror) url) #"/+$" "")}
      password (assoc :username username :password password))))
