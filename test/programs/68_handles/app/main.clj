(ns app.main
  "Handles: Clojure values given to C as opaque pointers, kept alive while C
  holds them."
  (:require [cclojure.c :as c]))

(c/include "registry.h")
(c/source "registry.c")

(c/defcallback ^void listener [^handle state ^long event])

(c/defn ^int add-listener "add_listener" [^pointer f ^pointer data])
(c/defn ^void fire [^long event])
(c/defn ^handle listener-data "listener_data" [^int i])
(c/defn ^void keep! "keep" [^handle v])
(c/defn ^handle kept [])
(c/defn ^int drop-kept! "drop_kept" [])

(defn churn
  "Allocates enough for several collections."
  []
  (dotimes [_ 20] (count (reduce conj [] (range 50000)))))

(defn try* [f]
  (try (f) (catch Exception e (str (.getSimpleName (class e)) ": " (ex-message e)))))

;; user data: each listener's state lives only in the handle C keeps
(def on-event (c/callback listener (fn [state event] (swap! state conj event))))
(def handles (vec (for [tag [:a :b]] (c/handle (atom [tag])))))
(doseq [h handles] (add-listener on-event h))
(churn)
(fire 1)
(fire 2)
(churn)
(println "listener 0:" @(listener-data 0))
(println "listener 1:" @(listener-data 1))
(println "same value:" (identical? (listener-data 0) (c/handle-value (handles 0))))

;; handle?, handle-value, release
(let [v [1 2 3]
      h (c/handle v)]
  (println "handle?" (c/handle? h) (c/handle? (c/malloc 8)) (c/handle? 42))
  (println "pointer?" (c/pointer? h) "null?" (c/null? h))
  (println "value:" (c/handle-value h) (identical? v (c/handle-value h)))
  (c/release h)
  (println "after release, handle?" (c/handle? h))
  (println (try* #(c/handle-value h)))
  (println (try* #(c/release h))))
(println (try* #(c/handle nil)))
(let [hs (vec (for [i (range 1000)] (c/handle i)))]
  (doseq [h hs] (c/release h))
  (println "1000 handles reused:" (= (range 1000) (map #(c/handle-value (c/handle %)) (range 1000)))))

;; ^handle arguments: a new handle that C owns
(keep! {:name "kept" :xs (vec (range 5))})
(churn)
(println "kept:" (kept))
(println "dropped:" (drop-kept!) "then:" (kept))
(keep! nil)
(println "nil passes as NULL:" (kept) (drop-kept!))
