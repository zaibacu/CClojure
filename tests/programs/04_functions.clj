(ns functions)

(defn add
  "multi-arity"
  ([] 0)
  ([x] x)
  ([x y] (+ x y))
  ([x y & more] (reduce add (add x y) more)))
(println (add) (add 1) (add 1 2) (add 1 2 3 4))

(defn make-counter []
  (let [n (atom 0)]
    (fn [] (swap! n inc))))
(def c1 (make-counter))
(c1) (c1)
(println (c1))

(defn adder [n] (fn [x] (+ x n)))
(println ((adder 10) 5) (map (adder 100) [1 2]))

(println ((comp inc #(* 2 %)) 5) ((partial + 1 2) 3) ((juxt inc dec) 10))
(println ((complement even?) 3) ((constantly :k) 1 2 3) (identity 4))
(println ((fnil inc 0) nil) ((every-pred pos? even?) 2 4) ((some-fn neg? zero?) 1 0))

(def fact
  (fn fact [n] (if (zero? n) 1 (* n (fact (dec n))))))
(println (fact 20))

(defn sum-to [n]
  (loop [i 0 acc 0]
    (if (> i n) acc (recur (inc i) (+ acc i)))))
(println (sum-to 1000000))

(defn count-down [n] (when (pos? n) (recur (dec n))))
(println (count-down 100000))

(letfn [(ev? [n] (if (zero? n) true (od? (dec n))))
        (od? [n] (if (zero? n) false (ev? (dec n))))]
  (println (ev? 10) (od? 7)))

(def memo-fib
  (memoize (fn [n] (if (< n 2) n (+ (memo-fib (- n 1)) (memo-fib (- n 2)))))))
(println (memo-fib 80))

(defn variadic [a & rest] [a rest])
(println (variadic 1) (variadic 1 2 3))

(println (#(+ %1 %2) 3 4) (#(apply + %&) 1 2 3) (map #(str "<" % ">") ["a" "b"]))
(println (trampoline (fn f [n] (if (pos? n) #(f (dec n)) :done)) 100000))

;; closures capturing loop vars
(def fns (vec (for [i (range 3)] (fn [] i))))
(println (map #(%) fns))

;; higher order on keywords, maps, sets
(println (map :a [{:a 1} {:a 2}]) (filter #{1 3} [1 2 3 4]) (map {:x 1 :y 2} [:x :y :z]))
(println (apply map vector [[1 2 3] [4 5 6]]))
