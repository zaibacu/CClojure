(ns chunked-seqs)
;; chunked seqs: range, map, filter, keep, concat, mapcat, for and doseq a
;; chunk of 32 at a time
(defn part1 []
  (println (take 5 (range 100)) (count (range 1000)) (range 0 10 3) (range 10 0 -2) (range 0 1 0.25) (take 3 (range 0 10 0)))
  (println (map inc [1 2 3]) (filter odd? (range 70)) (keep #(when (even? %) (* % %)) (range 10)))
  (println (reduce + (map inc (filter odd? (range 100000)))) (vec (map * (range 5) (range 5))) (nth (range 100) 77) (nth (map inc (range 100)) 50))
  (let [seen (atom 0)] (first (map (fn [x] (swap! seen inc) x) (range 100))) (println "realized" @seen))
  (let [seen (atom 0)] (first (map (fn [x] (swap! seen inc) x) (vec (range 100)))) (println "realized vec" @seen))
  (println (= (range 5) [0 1 2 3 4]) (= (map inc (range 3)) '(1 2 3)) (hash (range 5)) (hash [0 1 2 3 4]) (seq? (range 3)) (chunked-seq? (seq (range 3))) (chunked-seq? (seq [1])))
  (println (count (filter #(= % 999999) (range 1000000))) (first (filter #(> % 2000000) (range))) (into [] (range 40)) (apply str (map char (range 65 70))))
  (println (rest (range 3)) (next (range 1)) (drop 30 (range 35)) (reverse (range 5)) (last (range 100)) (butlast (range 4))))
(defn part2 []
  (doseq [x (range 5) :let [y (* x x)] :when (odd? x)] (print y " "))
  (println)
  (doseq [x (range 100) :while (< x 3) y [:a :b]] (print [x y]))
  (println)
  (doseq [x [1 2 3] y (map inc (range 2))] (print (+ x y)))
  (println)
  (doseq [x (list 1 2 3) :when (not= x 2)] (print x))
  (doseq [x nil] (print "never"))
  (doseq [[k v] {:a 1}] (print k v))
  (doseq [x (range 40) :while (< x 35)] (when (> x 30) (print x)))
  (println)
  (let [a (atom 0)] (doseq [x (range 1000000)] (swap! a + x)) (println @a)))
(defn part3 []
  (println (range 0 1 0.1) (range 1/2 3 1/3) (range 5 0 -1.5) (take 40 (range 3 3 0)) (take 35 (range 3 4 0)) (range 0 70 2))
  (println (range (- Long/MAX_VALUE 3) Long/MAX_VALUE) (range 4611686018427387900 4611686018427387910) (range -4611686018427387910 -4611686018427387900 3))
  (println (try (doall (range (- Long/MAX_VALUE 3) Long/MAX_VALUE 2)) (catch ArithmeticException e :overflow)) (range 0N 3) (range 2.5) (take 3 (range)) (range 0 0) (range 3 0)))

(defn part4 []
  (println (for [x (range 10) :when (odd? x)] (* x x)) (for [x [1 2 3] y "ab"] [x y]) (for [x (range 5) :let [y (inc x)] :while (< y 4)] y))
  (println (for [x (range 3) y (range x) :when (even? y) z [:a :b] :while (= z :a)] [x y z]) (for [[k v] {:a 1 :b 2}] (str k v)) (for [x nil] x) (for [x (range 40) :when false] x))
  (println (for [x (range 100) :while (< x 40)] x))
  (println (for [x (range 3) :while (< x 2) y (range 3) :while (< y 2)] [x y]) (for [x (list 1 2 3) :when (> x 1)] x) (for [x (range 5) y [] ] [x y]))
  (println (count (for [x (range 1000000) :when (= x 999999)] x)) (count (for [x (range 1000) y (range 1000)] 1)) (first (for [x (range) :when (> x 100000)] x)))
  (let [log (atom 0)] (first (for [x (range 100)] (swap! log inc))) (println "for realized" @log))
  (let [log (atom 0)] (first (mapcat (fn [x] (swap! log inc) [x x]) (range 100))) (println "mapcat realized" @log))
  (println (mapcat reverse [[3 2 1 0] [6 5 4] [9 8 7]]) (mapcat list [:a :b] [1 2]) (take 5 (mapcat (fn [x] (repeat x x)) (range))) (count (mapcat (fn [x] (when (= x 999999) [x])) (range 1000000))))
  (println (concat (range 3) (range 40 45)) (concat) (concat [1]) (concat nil [1] nil (range 2) [] (list 7) (range 33 35)) (count (apply concat (repeat 10000 []))) (count (concat (range 1000000) (range 10))))
  (println (chunked-seq? (seq (concat (range 3) [1]))) (chunked-seq? (seq (for [x (range 3)] x))) (= (for [x (range 70)] x) (range 70)) (into [] (comp (mapcat range) (take 7)) [3 4 5])))

(defn -main []
  (part4)
  (part3)
  (part1)
  (part2)
  (let [log (atom [])]
    ;; a chunk realizes in one go, as on the JVM; nested seqs too
    (dorun (take 1 (filter #(do (swap! log conj %) true) (map inc (range 100)))))
    (println "filter realized" (count @log)))
  (println (count (range 3000000)) (nth (range 3000000) 2999999) (count (filter even? (range 1000000))))
  (println (take 3 (map inc (concat (range 2) [10 11]))) (seq (map inc (chunk-cons (chunk (doto (chunk-buffer 2) (chunk-append 1) (chunk-append 2))) nil)))))
