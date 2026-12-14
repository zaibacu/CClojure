(ns destructuring)

(let [[a b & more] [1 2 3 4]]
  (println a b more))
(let [[a [b c] :as all] [1 [2 3] 4]]
  (println a b c all))
(let [{:keys [x y] :or {y 10} :as m} {:x 1}]
  (println x y m))
(let [{a :a {b :b} :nested} {:a 1 :nested {:b 2}}]
  (println a b))
(let [{:strs [s] :syms [t]} {"s" 1 't 2}]
  (println s t))
(defn f [{:keys [name age]} [first-tag & _]]
  (str name " is " age ", tag " first-tag))
(println (f {:name "Ann" :age 3} [:x :y]))
(defn kw-args [& {:keys [a b] :or {a 1}}] [a b])
(println (kw-args :b 2) (kw-args :a 5 :b 6))
(doseq [[k v] {:a 1 :b 2}] (println k v))
(println (for [[a b] [[1 2] [3 4]]] (+ a b)))
(println (map (fn [[k v]] (str k "=" v)) (sort {:b 2 :a 1})))
(loop [[x & xs] [1 2 3] acc []]
  (if x (recur xs (conj acc (* x x))) (println acc)))
(let [[_ _ c] "xyz"] (println c))
(let [[a b] nil] (println a b))
