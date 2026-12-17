(ns vectors
  "Vectors are a trie of 32-wide nodes and a tail: every operation across
  the sizes where the trie gains a level (32, 32 + 1024, 32 + 32768)")

(defn check [label v]
  ;; the same answers by every way of reading a vector
  (let [n (count v)]
    [label n (= (seq v) (map #(nth v %) (range n))) (= (vec (seq v)) v)
     (reduce (fn [s x] (if (number? x) (+ s x) s)) 0 v) (hash v) (when (pos? n) [(first v) (peek v) (get v (quot n 2))])
     (= v (into [] v)) (= (rseq v) (seq (reverse v)))]))

(defn -main []
  (doseq [n [0 1 31 32 33 64 65 1056 1057 1088 2000 33824 33825 40000]]
    (let [v (vec (range n))]
      (println (check (str "vec " n) v))
      (println (check "conj one by one" (reduce conj [] (range n))))
      (when (pos? n)
        (println (check "assoc every 7th" (reduce (fn [v i] (assoc v i (- i))) v (range 0 n 7))))
        (println (check "pop to half" (nth (iterate pop v) (quot n 2))))
        (println (check "subvec prefix" (subvec v 0 (quot (* 2 n) 3))))
        (println (check "subvec middle" (subvec v (quot n 3) (quot (* 2 n) 3))))
        (println (check "conj after subvec" (conj (subvec v 0 (quot n 2)) :x :y))))
      (println (check "transient conj!" (persistent! (reduce conj! (transient []) (range n)))))
      (println (check "transient assoc! and pop!"
                      (let [t (reduce (fn [t i] (assoc! t i (* 2 i))) (transient v) (range 0 n 3))
                            t (reduce (fn [t _] (pop! t)) t (range (quot n 3)))]
                        (persistent! (conj! t :end)))))))
  ;; versions share structure: each stays as it was
  (let [base (vec (range 1100))
        a (conj base :a)
        b (conj base :b)
        c (assoc base 5 :c)
        d (pop base)
        t (persistent! (-> (transient base) (assoc! 6 :t) (conj! :t2) (pop!) (pop!)))]
    (println (peek base) (peek a) (peek b) (nth c 5) (nth base 5) (count d) (peek d) (nth t 6) (nth base 6) (count t)))
  ;; into a large vector, many times: the tail is claimed, not copied
  (let [grown (reduce (fn [v i] (into v [i])) (vec (range 40000)) (range 40000 41000))]
    (println (count grown) (peek grown) (nth grown 39999) (= grown (vec (range 41000)))))
  (println (compare (vec (range 100)) (vec (range 100))) (compare (vec (range 100)) (assoc (vec (range 100)) 99 1000))
           (sort [(vec (range 40)) (vec (range 39)) (assoc (vec (range 40)) 35 -1)])))
