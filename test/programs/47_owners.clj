(ns owners
  (:require [cclojure.c :as c]))

;; unique and shared owners (cclojure.c): every deleter call is logged
(def log (atom []))
(defn deleter [tag] (fn [x] (swap! log conj [tag x])))
(defn take-log! [] (let [[l] (reset-vals! log [])] l))

(defn -main []
  (println "-- unique")
  (with-open [u (c/unique 1 (deleter :u))]
    (println "inside" @u (take-log!)))
  (println "after scope" (take-log!))
  (let [u (c/unique 2 (deleter :u))]
    (.close u) (.close u)
    (println "closed twice" @u (take-log!))
    (c/reset! u 3)
    (println "reset empty" @u (take-log!))
    (c/reset! u 4)
    (println "reset" @u (take-log!))
    (c/reset! u 4)
    (println "reset same" @u (take-log!))
    (let [v (c/move! u)]
      (println "moved" @u @v (take-log!))
      (println "disown" (c/disown! v) @v)
      (.close v)
      (println "nothing to delete" (take-log!)))
    (c/reset! u)
    (println "reset to nothing" @u (take-log!)))
  (try (with-open [u (c/unique 5 (deleter :u))]
         (throw (ex-info "boom" {})))
       (catch Exception e (println "on throw" (ex-message e) (take-log!))))
  (println "not an owner" (try (c/move! 7) (catch IllegalArgumentException e (ex-message e))))

  (println "-- shared")
  (let [a (c/shared :res (deleter :s))
        w (c/weak a)
        b (c/share a)]
    (println "count" (c/use-count a) @a @b)
    (.close a) (.close a)
    (println "a closed" (c/use-count b) @a @b (c/expired? w) (take-log!))
    (println "share closed" (try (c/share a) (catch IllegalStateException e (ex-message e))))
    (let [l (c/lock w)]
      (println "locked" (c/use-count w) @l)
      (.close l))
    (.close b)
    (println "last closed" (c/use-count w) (c/expired? w) @b (take-log!))
    (println "lock expired" (c/lock w)))

  (println "-- shared across threads")
  (let [s (c/shared :pool (deleter :t))
        owners (doall (for [_ (range 100)] (c/share s)))]
    (.close s)
    (run! deref (doall (for [o owners] (future (.close o)))))
    (println "deleted once" (take-log!)))

  (println "-- C memory")
  (with-open [p (c/unique (c/malloc 16))]
    (c/poke! :long @p 0 42)
    (println "peek" (c/peek :long @p 0)))
  (let [s (c/shared (c/malloc 8))
        t (c/share s)]
    (.close s)
    (c/poke! :long @t 0 7)
    (println "shared peek" (c/peek :long @t 0))
    (.close t)
    (println "freed" @t)))
