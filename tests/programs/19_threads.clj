(ns threads)

;; futures and deref
(def f (future (+ 1 2)))
(println "future:" @f (realized? f) (future? f) (future-done? f))
(println "deref timeout:" (deref (future (Thread/sleep 2000) :late) 10 :timeout))

;; many threads updating one atom
(def counter (atom 0))
(run! deref (doall (for [_ (range 8)] (future (dotimes [_ 5000] (swap! counter inc))))))
(println "atom:" @counter)

;; pmap / pcalls / pvalues
(defn work [n] (reduce + (map #(* % %) (range n))))
(println "pmap:" (pmap work [10 100 1000 10000]))
(println "pmap 2 colls:" (pmap + [1 2 3] [10 20 30]))
(println "pcalls:" (pcalls #(work 5) #(work 6)))
(println "pvalues:" (pvalues (+ 1 1) (str "a" "b")))

;; work that allocates a lot on every thread (collections while threads run)
(defn churn [seed]
  (loop [i 0 acc {}]
    (if (= i 20000)
      (count acc)
      (recur (inc i) (assoc acc (mod (* i seed) 1000) (vec (range (mod i 7))))))))
(println "churn:" (vec (pmap churn (range 1 9))))

;; exceptions in futures
(try @(future (throw (ex-info "boom" {:a 1})))
     (catch Exception e
       (println "caught:" (ex-message e))
       (println "cause data:" (ex-data (ex-cause e)))))

;; promises
(def p (promise))
(future (Thread/sleep 20) (deliver p :delivered))
(println "promise:" @p (realized? p) (deliver p :again) @p)

;; dynamic bindings are per thread, and futures convey them
(def ^:dynamic *level* :root)
(binding [*level* :bound]
  (println "binding:" *level* @(future *level*))
  (let [t (Thread. (fn [] (println "plain thread sees:" *level*)))]
    (.start t) (.join t))
  (let [g (bound-fn [] *level*)
        t (Thread. (fn [] (println "bound-fn in thread:" (g))))]
    (.start t) (.join t)))
(println "after:" *level*)
(binding [*level* 1] (set! *level* 2) (println "set!:" *level*))
(try (set! *level* 3) (catch IllegalStateException e (println "root set!:" (ex-message e))))

;; locking
(def lock (Object.))
(def log (atom []))
(run! deref (doall (for [i (range 4)]
                     (future (locking lock
                               (let [v @log] (Thread/sleep 1) (reset! log (conj v i))))))))
(println "locking:" (count @log) (sort @log))

;; agents
(def a (agent 0))
(dotimes [i 100] (send a + i))
(await a)
(println "agent:" @a)
(def bad (agent 1))
(send bad (fn [_] (throw (ex-info "agent failed" {}))))
(Thread/sleep 50)
(println "agent error:" (ex-message (agent-error bad)))
(try (send bad inc) (catch Exception e (println "send to failed:" (ex-message e))))
(restart-agent bad 10)
(send bad inc)
(await bad)
(println "restarted:" @bad)

;; refs
(def from (ref 100))
(def to (ref 0))
(run! deref (doall (for [_ (range 10)] (future (dosync (alter from - 5) (alter to + 5))))))
(println "refs:" @from @to (+ @from @to))
(try (alter from inc) (catch IllegalStateException e (println "no tx:" (ex-message e))))

;; a delay forced by several threads runs once
(def runs (atom 0))
(def d (delay (swap! runs inc) (Thread/sleep 20) :value))
(println "delay:" (set (map deref (doall (for [_ (range 6)] (future @d))))) @runs)

;; Thread objects
(def results (atom []))
(def threads (mapv (fn [i] (Thread. (fn [] (swap! results conj (* i i))))) (range 5)))
(run! #(.start %) threads)
(run! #(.join %) threads)
(println "threads:" (sort @results) (some #(.isAlive %) threads))
(println "main thread:" (.getName (Thread/currentThread)))
(shutdown-agents)
