(ns app.err
  "Macros calling functions of the namespace they require (as on the JVM),
  that namespace chosen by a reader conditional."
  (:refer-clojure :exclude [try])
  #?(:cclj (:require [app.expand :as host])
     :clj (:require [app.expand :as host])))

(defn- clause-count [forms] (count (filter seq? forms)))

(defmacro try [& forms] (host/expand-try forms))

(defmacro loud [s] `(host/shout ~s))

(defmacro clauses [& forms] (clause-count forms))
