(ns app.model.account
  (:require [app.string-utils :as su]
            [app.triangles]))

(println "loading app.model.account")

(def open-count (atom 0))

(defn open [owner balance]
  (swap! open-count inc)
  {:owner owner :balance balance})

(defn account-id [a] (su/shout (:owner a)))

(defn deposit [a amount] (update a :balance + amount))

(defn withdraw [a amount]
  (when (> amount (:balance a))
    (throw (ex-info (str "insufficient funds for " (:owner a)) {:amount amount})))
  (update a :balance - amount))
