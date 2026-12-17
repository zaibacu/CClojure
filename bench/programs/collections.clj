(ns collections
  "Persistent and transient maps, sets and vectors; nested updates.")

(defn benchmarks []
  (let [m100k (zipmap (range 100000) (range 100000))
        v100k (vec (range 100000))
        nested (reduce (fn [m i] (assoc-in m [(mod i 100) (mod i 37)] i)) {} (range 10000))]
    [["frequencies 300k, 1000 keys" #(count (frequencies (map (fn [x] (mod x 1000)) (range 300000))))]
     ["group-by 300k, 100 keys" #(count (group-by (fn [x] (mod x 100)) (range 300000)))]
     ["into {} 100k pairs" #(count (into {} (map (fn [i] [i i]) (range 100000))))]
     ["zipmap 100k" #(count (zipmap (range 100000) (range 100000)))]
     ["set of 200k" #(count (set (range 200000)))]
     ["persistent assoc 100k into a hash map" #(count (reduce (fn [m i] (assoc m i i)) {} (range 100000)))]
     ["get from a 100k hash map" #(reduce (fn [s i] (+ s (get m100k i))) 0 (range 100000))]
     ["dissoc half of a 100k hash map" #(count (reduce dissoc m100k (range 0 100000 2)))]
     ["small maps: assoc and keyword get" #(reduce (fn [s i] (+ s (:b (assoc {:a i :b (inc i) :c 3} :d i)))) 0 (range 200000))]
     ["vector conj 300k" #(count (reduce conj [] (range 300000)))]
     ["vector nth 100k" #(reduce (fn [s i] (+ s (nth v100k i))) 0 (range 100000))]
     ["vector assoc 2000 into 100k" #(count (reduce (fn [v i] (assoc v i 0)) v100k (range 0 100000 50)))]
     ["mapv and filterv 200k" #(count (filterv even? (mapv inc (range 200000))))]
     ["update-in a nested map, 50k" #(count (reduce (fn [m i] (update-in m [(mod i 100) (mod i 37)] (fnil inc 0))) nested (range 50000)))]
     ["merge-with maps" #(count (apply merge-with + (map (fn [i] {(mod i 50) i (+ 50 (mod i 7)) 1}) (range 20000))))]]))
