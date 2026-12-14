;; threads.clj - Clojure concurrency compiled to native threads.
;;
;;   clojure -M -m cclojure.main run examples/threads.clj
;;
;; Counts primes below 2,000,000 serially and in parallel, then shows the
;; other tools: atoms, agents, refs, promises, locking and dynamic bindings.

(ns threads)

(defn prime? [n]
  (and (> n 1)
       (or (= n 2) (odd? n))
       (loop [d 3]
         (cond (> (* d d) n) true
               (zero? (mod n d)) false
               :else (recur (+ d 2))))))

(defn count-primes [from to]
  (count (filter prime? (range from to))))

(defmacro timed
  "Runs body; returns [result milliseconds]."
  [& body]
  `(let [start# (System/nanoTime)
         result# (do ~@body)]
     [result# (quot (- (System/nanoTime) start#) 1000000)]))

;; --- the same work, serial and parallel --------------------------------

(def limit 2000000)
(def cores (.availableProcessors (Runtime/getRuntime)))
(def chunk-size (quot limit (* 4 cores)))

(def chunks
  (for [from (range 0 limit chunk-size)]
    [from (min limit (+ from chunk-size))]))

(let [[n ms] (timed (count-primes 0 limit))]
  (println (format "serial:   %d primes in %d ms" n ms)))

(let [[n ms] (timed (reduce + (pmap (fn [[from to]] (count-primes from to)) chunks)))]
  (println (format "pmap:     %d primes in %d ms (%d cores)" n ms cores)))

;; futures by hand: start them all, then wait for each
(let [[n ms] (timed (->> chunks
                         (mapv (fn [[from to]] (future (count-primes from to))))
                         (map deref)
                         (reduce +)))]
  (println (format "futures:  %d primes in %d ms" n ms)))

;; --- shared state ------------------------------------------------------

;; an atom: swap! retries when another thread changed it meanwhile
(def progress (atom 0))
(run! deref (for [[from to] chunks]
              (future (count-primes from to) (swap! progress inc))))
(println "chunks done:" @progress "of" (count chunks))

;; an agent serializes its actions: a log written from many threads
(def log (agent []))
(run! deref (for [i (range 5)]
              (future (send log conj (str "worker " i " finished")))))
(await log)
(println "log entries:" (count @log))

;; refs: a transfer between two accounts is all-or-nothing
(def checking (ref 1000))
(def savings (ref 0))
(run! deref (for [_ (range 100)]
              (future (dosync (alter checking - 10)
                              (alter savings + 10)))))
(println "accounts:" @checking @savings "total" (+ @checking @savings))

;; locking: one thread at a time in the critical section
(def out-lock (Object.))
(run! deref (for [i (range 3)]
              (future (locking out-lock (println "  hello from future" i)))))

;; a promise hands one value from one thread to another
(def answer (promise))
(future (Thread/sleep 100) (deliver answer 42))
(println "waiting for an answer...")
(println "answer:" @answer)
(println "with a timeout:" (deref (promise) 50 :no-answer))

;; --- dynamic bindings are per thread -------------------------------------

(def ^:dynamic *user* "nobody")

(binding [*user* "alice"]
  ;; futures see the bindings of the thread that started them...
  (println "future sees:" @(future *user*))
  ;; ...a plain Thread starts with the root values
  (doto (Thread. (fn [] (println "thread sees:" *user*)))
    (.start)
    (.join)))

;; exceptions travel from a future to whoever derefs it
(try
  @(future (throw (ex-info "worker failed" {:chunk 7})))
  (catch Exception e
    (println "caught:" (ex-message e))))

(shutdown-agents)
