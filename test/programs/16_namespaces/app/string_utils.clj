(ns app.string-utils
  (:require [clojure.string :as str]))

(println "loading app.string-utils")

(defn- capitalize-word [w]
  (if (empty? w) w (str (str/upper-case (subs w 0 1)) (subs w 1))))

(defn title-case [s]
  (str/join " " (map capitalize-word (str/split s #" "))))

(defn shout [s] (str (str/upper-case s) "!"))
