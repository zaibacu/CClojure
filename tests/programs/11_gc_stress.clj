(ns gc-stress)

;; allocates far more than the heap threshold; checks the collector keeps live data intact
(def kept (atom []))
(defn churn [n]
  (loop [i 0 acc 0]
    (if (< i n)
      (let [v (vec (range 50))
            m {:i i :v v :s (str "item-" i)}]
        (when (zero? (mod i 10000)) (swap! kept conj m))
        (recur (inc i) (+ acc (count (:v m)))))
      acc)))
(println (churn 300000))
(println (count @kept) (map :s @kept))
(println (reduce + (map (fn [m] (reduce + (:v m))) @kept)))
(def big (reduce (fn [m i] (assoc m i (str i))) {} (range 200000)))
(println (count big) (get big 123456) (get big 199999))
(println (count (reduce conj [] (range 1000000))))
(println (reduce + (take 1000000 (iterate inc 0))))
(println (last (take 500000 (map str (range)))))
