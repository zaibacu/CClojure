(ns app.main
  "Entry namespace of the multi-namespace test."
  (:require [app.string-utils :as su]
            [app.macros :as m :refer [unless]]
            [app.shapes :as shapes]
            (app.model [account :as acct]
                       [store :refer [put! fetch store-size]])
            [app.config :refer :all]
            [clojure.string :as str])
  (:use [app.platform :only [platform]]))

(println "loading app.main")

;; the same name as in app.string-utils
(defn shout [s] (str "main:" s))

(defn -main [& args]
  (println (su/shout "hello") (shout "hello"))
  (println (su/title-case "the quick brown fox"))
  (println (unless false :ran) (m/unless true :ran))
  (println (m/with-tag :p "para" "graph"))
  (println (m/defined-later 5))
  (println (map shapes/area [(shapes/->Circle 1) (shapes/->Rect 2 3) {:kind :tri :b 4 :h 5}]))
  (println (shapes/describe (shapes/->Rect 1 1)))
  (let [a (acct/open "alice" 100)]
    (println (acct/deposit a 50))
    (println (try (acct/withdraw a 500) (catch Exception e (ex-message e)))))
  (put! :x 1)
  (put! :y 2)
  (println (fetch :x) (fetch :z) (store-size))
  (println app-name (greeting "world") (config-value :retries))
  (println (binding [*verbose* true] (greeting "loud")))
  (println (with-redefs [su/shout (fn [s] (str s "?"))] (su/shout "redef")) (su/shout "back"))
  (println (platform))
  (println (str/join "," (map acct/account-id [(acct/open "a" 1) (acct/open "b" 2)])))
  (println @acct/open-count))
