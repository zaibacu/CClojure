(ns app.model.store)

(println "loading app.model.store")

(defonce ^:private state (atom {}))

(defn put! [k v] (swap! state assoc k v) nil)
(defn fetch [k] (get @state k))
(defn store-size [] (count @state))
