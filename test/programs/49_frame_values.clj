(ns frame-values)

;; Values the compiler builds in the frame (cclojure.escape): closures,
;; vector and map literals that never leave their function. The output is
;; the JVM's; these check the cases the analysis must get right.

(defn tuple [x y] (let [[a b] [x (inc y)]] (+ a b)))
(defn opts [i] (let [{:keys [a b] :or {b 0}} {:a i :b (* 2 i)}] [a b]))
(defn kw [i] (let [m {:x i :y 2}] (+ (:x m) (get m :y) (m :x) (count m) (if (contains? m :z) 100 0))))
(defn local-fn [xs k] (let [f (fn [x] (* x k))] (+ (f (first xs)) (f (count xs)))))
(defn nested [i] (let [[[a b] {:keys [c]}] [[i (inc i)] {:c (* i 10)}]] (+ a b c)))

;; must escape: returned, through an if, stored, captured, passed on, recur
(defn ret [i] (let [v [i i]] v))
(defn ret-if [i] (let [v [i] w (if (odd? i) v [0])] w))
(defn stored [i] (let [v [i]] {:v v}))
(defn captured [i] (let [v [i]] (fn [] v)))
(defn passed [i] (let [v [i (inc i)]] (vec (map inc v))))
(defn via-recur [n] (loop [i 0 acc [0]] (if (< i n) (recur (inc i) (let [v [i]] v)) acc)))
(defn rest-args [i] (let [[a & more] [i (inc i) (+ i 2)]] [a more]))
(defn thrown [i] (try (let [m {:a i}] (throw (ex-info "x" m))) (catch Exception e (ex-data e))))

;; in a loop: each pass builds its own
(defn loop-sum [n]
  (loop [i 0 acc 0]
    (if (< i n)
      (let [[a b] [i (* 2 i)] {:keys [c]} {:c 1}] (recur (inc i) (+ acc a b c)))
      acc)))

;; across an exception thrown from within
(defn throws-in [i]
  (try (let [[a b] [i 0] f (fn [x] (/ x b))] (f a))
       (catch ArithmeticException e (str "caught " (ex-message e)))))

;; with collections running meanwhile
(defn churn [i]
  (let [[a b] [i (str "s" i)]
        junk (reduce + (map count (map str (range 20000))))]
    [a b (pos? junk)]))

;; deep, not in tail position
(defn depth [n] (let [[a] [n]] (if (zero? a) 0 (inc (depth (dec a))))))

(defn -main []
  (println (tuple 1 2) (opts 5) (kw 4) (local-fn [3 4] 2) (nested 1))
  (println (ret 1) (ret-if 1) (ret-if 2) (stored 2) ((captured 3)) (passed 4) (via-recur 3) (rest-args 1) (thrown 7))
  (println (loop-sum 1000) (throws-in 5) (churn 9))
  (println (depth 3000))
  (println (count (pmap (fn [i] (let [[a b] [i i]] (+ a b))) (range 200))))
  (let [results (doall (for [i (range 8)] (future (reduce + (map tuple (range 2000) (range 2000))))))]
    (println (map deref results))))
