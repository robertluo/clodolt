(ns robertluo.clodolt.wire
  "What the server and every client of live editing and subscriptions
  share, on the JVM and in the browser: the wire handlers for what the
  API's data holds besides plain data, and the layout of a live change."
  #?(:cljs (:require [goog.crypt.base64 :as b64])))

(def handlers
  "Wire handlers: an asset's bytes travel as `#clodolt/bytes`, base64.
  Bytes are a byte array on the JVM, a Uint8Array in the browser."
  {'clodolt/bytes #?(:clj {:type (Class/forName "[B")
                           :write #(.encodeToString (java.util.Base64/getEncoder) ^bytes %)
                           :read #(.decode (java.util.Base64/getDecoder) ^String %)}
                     :cljs {:type js/Uint8Array
                            :write #(b64/encodeByteArray %)
                            :read #(b64/decodeStringToUint8Array %)})})

(def id-keys
  "The collections of a live change and the id key of each."
  {:namespaces :ns/id :vars :var/id :definitions :definition/id :methods :method/id
   :extensions :extension/id :files :file/path :assets :asset/path
   :decisions :decision/id :platforms :platform/name :conflicts :conflict/id})

(def layout
  "The lww layout of a live change's code, the same on the server and every
  client: `(lww/replica (assoc layout :actor id))`."
  {:collections (into {} (for [[k id] id-keys] [[k] id]))})
