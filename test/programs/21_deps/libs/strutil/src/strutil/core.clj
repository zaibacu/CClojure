(ns strutil.core
  (:require [clojure.string :as str]))

(def ^:dynamic *separator* "-")

(defn slug [s]
  (->> (str/split (str/lower-case s) #"[^a-z0-9]+")
       (remove str/blank?)
       (str/join *separator*)))

(defmacro unless [test & body]
  `(if ~test nil (do ~@body)))
