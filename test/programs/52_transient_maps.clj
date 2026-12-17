;; transient maps and sets change their own nodes in place: the maps they
;; came from, and those made of them, stay as they were
(ns transient-maps)
(deftype K [n] Object (hashCode [_] 42) (equals [_ o] (and (instance? K o) (= n (.-n ^K o)))) (toString [_] (str "K" n)))
(defn vectors []
  ;; a transient vector appends into the buffer it shares with its vector,
  ;; as conj does: other versions of that vector stay as they were
  (let [v (conj [1 2] 3)
        a (into v [4 5])
        b (into v [:x])
        c (conj v :y)
        t (transient a)
        t (conj! (pop! t) :p)
        d (persistent! t)
        e (into a (range 100))]
    (println v a b c d (count e) (nth e 5) (into v nil) (mapv inc v)))
  (let [base (vec (range 10))
        grown (reduce (fn [acc i] (into acc [i])) base (range 10 1000))]
    (println (count base) (count grown) (= grown (vec (range 1000))) (last base))))

(defn -main []
  (vectors)
  (let [base (zipmap (range 100) (range 100))
        t (transient base)
        t (reduce (fn [t i] (assoc! t i (- i))) t (range 50 150))
        after (persistent! t)]
    ;; the map the transient came from is unchanged
    (println (count base) (get base 60) (get base 120) (count after) (get after 60) (get after 120) (= base (zipmap (range 100) (range 100))))
    (let [t2 (transient after) t2 (assoc! t2 0 :x) a2 (persistent! t2)]
      (println (get after 0) (get a2 0) (count a2))))
  (let [t (transient {}) t (reduce #(assoc! %1 %2 %2) t (range 20)) t (dissoc! t 5) t (assoc! t 5 :five) t (dissoc! t 6) t (assoc! t nil :nil) t (assoc! t nil :nil2) m (persistent! t)]
    (println (count m) (get m 5) (get m 6) (get m nil) (sort (remove nil? (keys m)))))
  (let [ks (map ->K (range 6)) m (persistent! (reduce #(assoc! %1 %2 (str %2)) (transient {}) ks)) m2 (persistent! (reduce #(assoc! %1 %2 :y) (transient m) (take 3 ks)))]
    (println (count m) (map #(get m %) ks) (map #(get m2 %) ks) (count (into #{} ks))))
  (let [s (set (range 50)) t (transient s) t (reduce conj! t (range 40 80)) t (disj! t 3) t (conj! t 3) t (disj! t 4) u (persistent! t)]
    (println (count s) (contains? s 70) (count u) (contains? u 4) (contains? u 79) (= s (set (range 50)))))
  (println (frequencies (map #(mod % 7) (range 100))) (frequencies [nil nil 1 "a" "a" :k 1.0 1]))
  (println (group-by odd? (range 10)) (group-by count ["a" "bb" "c" "dd" "eee"]))
  (println (into {} [[1 2] [3 4]]) (into {:a 1} {:b 2}) (into #{} [1 2 1]) (into [] (range 5)) (into (list) [1 2]) (into (sorted-map) {:b 1 :a 2}) (into {} [nil]) (into [1] (map inc) [1 2]) (meta (into (with-meta [] {:m 1}) [1])))
  (println (mapv inc (range 5)) (filterv odd? (range 10)) (zipmap [:a :b :c] [1 2]) (update-vals {:a 1 :b 2} inc) (update-keys {:a 1} name) (meta (update-vals (with-meta {:a 1} {:x 1}) inc)))
  (let [big (frequencies (map #(mod % 5000) (range 200000)))] (println (count big) (get big 4999) (reduce + (vals big))))
  (let [m (into {} (map (fn [i] [i i]) (range 10000))) m2 (into m (map (fn [i] [i :new]) (range 5000 15000)))]
    (println (count m) (get m 7000) (count m2) (get m2 7000) (get m2 12000) (= (count (set (keys m2))) 15000))))
