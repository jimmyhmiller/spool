;; Copyright (c) 2014-2018 Andrey Antukh <niwi@niwi.nz>
;;
;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;
;;     http://www.apache.org/licenses/LICENSE-2.0
;;
;; Unless required by applicable law or agreed to in writing, software
;; distributed under the License is distributed on an "AS IS" BASIS,
;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
;; See the License for the specific language governing permissions and
;; limitations under the License.
;;
;; Modified in 2026 for Jolt: retained the PEM, JWK, and AES-wrap API using
;; tagged keys and OpenSSL.

(ns spool.crypto.keys
  "PEM and JWK key conversion, key predicates, and AES key wrapping."
  (:require [spool.crypto.internal.openssl :as openssl]
            [spool.crypto.keys.pem :as pem]
            [spool.crypto.keys.jwk.proto :as jwk]
            [spool.crypto.keys.jwk.okp]
            [spool.crypto.keys.jwk.ec]
            [spool.crypto.keys.jwk.rsa]
            [spool.crypto.keys.jwk.eddsa])
  (:import java.io.StringReader))

(defn private-key
  "Private key constructor from a file path or reader."
  ([path]
   (private-key path nil))
  ([path passphrase]
   (pem/read-privkey path passphrase)))

(defn public-key
  "Public key constructor from a file path or reader."
  [path]
  (pem/read-pubkey path))

(defn str->public-key
  "Public key constructor from a PEM string."
  [keydata]
  (with-open [reader (StringReader. ^String keydata)]
    (pem/read-pubkey reader)))

(defn str->private-key
  "Private key constructor from a PEM string."
  ([keydata]
   (str->private-key keydata nil))
  ([keydata passphrase]
   (with-open [reader (StringReader. ^String keydata)]
     (pem/read-privkey reader passphrase))))

(defn jwk->private-key
  "Convert a JWK map to a tagged Spool PrivateKey."
  [value]
  (jwk/jwk->private-key value))

(defn jwk->public-key
  "Convert a JWK map to a tagged Spool PublicKey."
  [value]
  (jwk/jwk->public-key value))

(defn jwk
  "Convert tagged Spool private and public keys to a JWK map."
  [private public]
  (jwk/jwk private public))

(defn public-key->jwk
  "Convert a tagged Spool PublicKey to a JWK map."
  [public]
  (jwk/public-key->jwk public))

(defn jwk-thumbprint
  "Calculate the RFC 7638 SHA-256 thumbprint of a JWK."
  [value]
  (jwk/thumbprint value))

(defn- key-of-type? [tag value]
  (and (spool.host/table? value)
       (= tag (spool.host/ref-get value :spool/type))))

(defn public-key?
  "Return true when value is a Spool tagged PublicKey."
  [value]
  (boolean (key-of-type? :spool.crypto/public-key value)))

(defn private-key?
  "Return true when value is a Spool tagged PrivateKey."
  [value]
  (boolean (key-of-type? :spool.crypto/private-key value)))

(defmulti wrap
  "Wrap key bytes using the selected algorithm (:aes by default)."
  (fn [& [_ _ algorithm]] algorithm)
  :default :aes)

(defmulti unwrap
  "Unwrap key bytes using the selected algorithm (:aes by default)."
  (fn [& [_ _ algorithm]] algorithm)
  :default :aes)

(defmethod wrap :aes
  [input secret & _]
  (openssl/aes-wrap input secret))

(defmethod unwrap :aes
  [input secret & _]
  (openssl/aes-unwrap input secret))
