(ns programs)

;; sieve of eratosthenes with a vector of booleans
(defn sieve [n]
  (loop [i 2 flags (vec (repeat (inc n) true))]
    (if (> (* i i) n)
      (filter #(nth flags %) (range 2 (inc n)))
      (recur (inc i)
             (if (nth flags i)
               (reduce #(assoc %1 %2 false) flags (range (* i i) (inc n) i))
               flags)))))
(println (sieve 60))

;; word frequencies
(def text "the quick brown fox jumps over the lazy dog the fox")
(println (take 3 (sort-by (fn [[w c]] [(- c) w]) (frequencies (clojure.string/split text #" ")))))

;; quicksort
(defn qsort [[p & xs]]
  (when p
    (concat (qsort (filter #(< % p) xs)) [p] (qsort (filter #(>= % p) xs)))))
(println (qsort [3 1 4 1 5 9 2 6 5 3 5]))

;; tree depth with nested maps
(defn depth [tree]
  (if (map? tree)
    (inc (reduce max 0 (map depth (vals tree))))
    0))
(println (depth {:a {:b {:c 1}} :d 2}))

;; game of life blinker
(defn neighbors [[x y]]
  (for [dx [-1 0 1] dy [-1 0 1] :when (not= [dx dy] [0 0])] [(+ x dx) (+ y dy)]))
(defn step [cells]
  (set (for [[loc n] (frequencies (mapcat neighbors cells))
             :when (or (= n 3) (and (= n 2) (cells loc)))]
         loc)))
(def blinker #{[1 0] [1 1] [1 2]})
(println (sort (step blinker)) (= blinker (step (step blinker))))

;; collatz
(defn collatz-len [n]
  (loop [n n c 1]
    (cond (= n 1) c
          (even? n) (recur (quot n 2) (inc c))
          :else (recur (inc (* 3 n)) (inc c)))))
(println (apply max-key collatz-len (range 1 10000)))

;; matrix multiply
(defn mmul [a b]
  (let [bt (apply map vector b)]
    (mapv (fn [row] (mapv (fn [col] (reduce + (map * row col))) bt)) a)))
(println (mmul [[1 2] [3 4]] [[5 6] [7 8]]))

;; string building
(println (apply str (map (fn [i] (if (zero? (mod i 15)) "FizzBuzz" (if (zero? (mod i 3)) "Fizz" (if (zero? (mod i 5)) "Buzz" i)))) (range 1 16))))
(doseq [i (range 1 4)] (println (apply str (repeat i "*"))))

;; -main is invoked with command line args
(defn -main [& args]
  (println "main called with" (count args) "args"))
