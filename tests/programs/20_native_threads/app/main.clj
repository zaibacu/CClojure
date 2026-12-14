(ns app.main
  "Threads and C: callbacks called from threads C started, and C calls that
  block while other Clojure threads allocate and collect."
  (:require [cclojure.c :as c]))

(c/include "workers.h")
(c/source "workers.c")

(c/defcallback ^long work-fn [^long x])
(c/defn ^long run-workers "run_workers" [^int nthreads ^int per-thread ^pointer f])
(c/defn ^long slow-identity "slow_identity" [^long x ^int ms])

(def calls (atom 0))

(defn work [x]
  (swap! calls inc)
  ;; allocates, so collections happen while C threads are inside callbacks
  (count (vec (map inc (range (mod x 50))))))

(let [cb (c/callback work-fn work)]
  (try
    (println "workers:" (run-workers 8 500 cb))
    (finally (c/release cb))))
(println "calls:" @calls)

;; a dynamic binding is not seen by threads C started
(def ^:dynamic *tag* :root)
(let [seen (atom #{})
      cb (c/callback work-fn (fn [x] (swap! seen conj *tag*) x))]
  (binding [*tag* :bound]
    (println "sum:" (run-workers 4 10 cb)))
  (c/release cb)
  (println "tags seen by C threads:" @seen))

;; one thread blocks in C while others allocate
(let [slow (future (slow-identity 42 200))
      busy (doall (for [i (range 4)]
                    (future (reduce + (map count (repeatedly 20000 #(vec (range 10))))))))]
  (println "slow:" @slow "busy:" (mapv deref busy)))
