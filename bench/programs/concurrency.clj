(ns concurrency
  "Threads: futures, pmap, atoms and agents under contention. Results
  depend on the cores, so compare these on one machine only.")

(defn work [n] (loop [i 0 s 0] (if (< i n) (recur (inc i) (+ s (mod (* i i) 7))) s)))

(defn benchmarks []
  [["4 futures of arithmetic" #(reduce + (map deref (doall (for [_ (range 4)] (future (work 300000))))))]
   ["4 futures allocating" #(reduce + (map deref (doall (for [_ (range 4)] (future (count (into {} (map (fn [i] [i i]) (range 30000)))))))))]
   ["pmap over 64 items" #(reduce + (pmap (fn [i] (work 10000)) (range 64)))]
   ["atom swap! from 4 threads" #(let [a (atom 0)
                                       fs (doall (for [_ (range 4)] (future (dotimes [i 20000] (swap! a inc)))))]
                                   (run! deref fs)
                                   @a)]
   ["promise handoff, 2000" #(reduce + (for [i (range 2000)] (let [p (promise)] (future (deliver p i)) @p)))]])
