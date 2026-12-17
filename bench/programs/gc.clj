(ns gc
  "The collector: garbage churned while a large structure stays live, which
  every collection marks, and pointer-free data (strings, doubles). The
  runner reports the collections' pauses for this program.")

(def live
  ;; about 100 MB that stays reachable throughout, as a server's data would:
  ;; a hash map of small maps holding vectors and strings
  (into {} (map (fn [i] [i {:id i :name (str "row-" i) :vals (vec (range (mod i 7)))}]) (range 300000))))

(defn benchmarks []
  [["churn small vectors, 200k, with a large live heap" #(count (mapv (fn [i] [i i]) (range 200000)))]
   ["churn small maps, 100k" #(reduce (fn [s i] (+ s (count (assoc {:a i} :b i :c i)))) 0 (range 100000))]
   ["build and drop a 100k hash map" #(count (into {} (map (fn [i] [i (str i)]) (range 100000))))]
   ["strings: build and drop 200k" #(reduce + (map (fn [i] (count (str "s" i "-" i))) (range 200000)))]
   ["boxed doubles: 300k" #(reduce + (map (fn [i] (* i 0.5)) (range 300000)))]
   ["update the live map, 20k" #(count (reduce (fn [m i] (update m i update :id inc)) live (range 20000)))]])
