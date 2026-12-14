(ns counter.api
  "Test library: state across calls, several C types, errors, GC under load."
  (:require [counter.impl :as impl]
            [clojure.string :as str]))

(println "init counter.api")

(defonce counts (atom {}))

(defn ^:export ^long incr
  "Increments counter k and returns its new value."
  [^String k]
  (get (swap! counts update k (fnil inc 0)) k))

(defn ^:export ^void reset-all [] (reset! counts {}))

(defn ^:export ^int count-keys [] (count @counts))

(defn ^:export ^String summary []
  (str/join "," (for [k (sort (keys @counts))] (str k "=" (@counts k)))))

(defn ^:export ^long churn
  "Allocates a lot of short-lived data; returns a checksum."
  [^long n]
  (impl/churn n))

(defn ^{:export "counter_version"} ^String version [] "1.0")

(defn ^:export ^int to-int [^long x] x)

(defn ^:export ^double ratio [^long a ^long b] (/ a b))

(defn ^:export ^String shout [^String s]
  (with-out-str (print (str/upper-case s) "")))

(defn ^:export ^boolean all-positive? [^long a ^long b ^long c] (every? pos? [a b c]))

(defn ^:export ^long fail [^String msg]
  (throw (ex-info msg {:code 7})))

(defn not-exported [] :hidden)
