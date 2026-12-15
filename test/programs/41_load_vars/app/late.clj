(ns app.late
  (:require [app.main :as m]))

(println "app.late loaded")

(def ^:private n (atom 0))

(defn greet [who] (str "hello " who ", twice 4 is " (m/twice 4)))

(defn counted [] (swap! n inc))
