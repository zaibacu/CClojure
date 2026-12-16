(ns my-app.crash
  "Run by the test runner, as a --debug build, once for each entry of
  crash.edn: what it prints on stderr must have these lines in this order."
  (:require [cclojure.c :as c]))
(c/include "crash.h")
(c/defn ^int boom "boom" [^long n])
(c/defn ^void die "die" [])
(defprotocol Area (area [s]))
(defrecord Sq [side] Area (area [_] (* side side)))
(defmulti cost :kind)
(defmethod cost :big [m] (inc (:n m)))
(defn price [item]
  (* (:qty item)
     (:price item)))
(defn total [items]
  (reduce + (map price
                 items)))
(defn deep [n] (+ 1 (deep (inc n))))
(defn touch [x]
  (let [f (fn [y] (boom y))]
    (f x)))
(defn -main [& [what]]
  (case what
    "exception" (println (total [{:qty 1 :price 2} {:qty 3}]))
    "caught" (do (try (total [{}]) (catch Exception _))
                 (inc nil))
    "cause" (try (total [{}]) (catch Exception e (throw (ex-info "wrapped" {:x 1} e))))
    "method" (area (->Sq nil))
    "multi" (cost {:kind :big})
    "thread" (.join (doto (Thread. (fn [] (total [{}]))) (.start)))
    "overflow" (deep 0)
    "segv" (touch 1)
    "abort" (die)))
