(ns counter.impl)

(println "init counter.impl")

(defn churn [n]
  (let [v (vec (map #(* % %) (range n)))
        m (frequencies (map #(mod % 7) v))]
    (+ (reduce + (filter even? v)) (count m) (count (str v)))))
