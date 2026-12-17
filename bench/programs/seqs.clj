(ns seqs
  "Lazy sequences, chunked and not, transducers, sorting.")

(defn lcg
  "n pseudo-random longs below m, the same on every platform"
  [n m]
  (loop [i 0 x 42 v (transient [])]
    (if (< i n)
      (let [x (mod (+ (* x 1103515245) 12345) 2147483648)]
        (recur (inc i) x (conj! v (mod x m))))
      (persistent! v))))

(defn sq [x] (* x x))

(defn benchmarks []
  (let [rnd (lcg 100000 1000000)
        words (mapv #(str "w" (mod % 5000)) rnd)]
    [["reduce map filter range, 1M" #(reduce + (map sq (filter odd? (range 1000000))))]
     ["for with :when, 300k" #(count (for [x (range 300000) :when (odd? x)] (* x 2)))]
     ["nested for, 400x400" #(reduce + (for [x (range 400) y (range 400)] (+ x y)))]
     ["mapcat and concat" #(count (concat (mapcat (fn [x] (range 10)) (range 20000)) (range 100000)))]
     ["unchunked: iterate take" #(reduce + (take 200000 (iterate inc 0)))]
     ["unchunked: lazy-seq by hand" #(count ((fn step [n] (lazy-seq (when (pos? n) (cons n (step (dec n)))))) 200000))]
     ["partition and interleave" #(count (partition 3 (interleave (range 100000) (range 100000))))]
     ["transducer comp into vector" #(count (into [] (comp (map inc) (filter even?) (take 100000)) (range 1000000)))]
     ["sort 100k longs" #(first (sort rnd))]
     ["sort-by strings 100k" #(first (sort-by identity words))]
     ["distinct 100k" #(count (distinct rnd))]
     ["doseq with :let, 300k" #(let [a (volatile! 0)] (doseq [x (range 300000) :let [y (* x 2)]] (vswap! a + y)) @a)]]))
