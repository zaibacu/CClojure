(ns transients
  "Transients change in place: what a program that drops the result of
  conj! and the others sees, reading one, and the errors.")

(defmacro caught [& body]
  `(try ~@body (catch Throwable e# [(.getSimpleName (class e#)) (.getMessage e#)])))
(defmacro kind [& body]
  `(try ~@body (catch Throwable e# (.getSimpleName (class e#)))))

;; dropped results
(let [v (transient []) m (transient {}) hm (transient (hash-map)) s (transient #{})]
  (dotimes [i 100] (conj! v i) (assoc! hm i (* i i)) (conj! s (mod i 10)))
  (doseq [k [:a :b :c :d]] (assoc! m k (name k)))
  (assoc! v 3 :three)
  (pop! v) (pop! v)
  (dissoc! m :b)
  (dissoc! hm 1 2 3)
  (disj! s 4 5)
  (println (count v) (count m) (count hm) (count s))
  (println (nth v 3) (v 4) (get v 5) (get v 1000) (get v 1000 :none) (nth v 1000 :none) (m :a) (:c m) (get m :zz 1) (hm 9) (s 3) (get s 4))
  (println (contains? m :a) (contains? m :b) (contains? v 97) (contains? v 98) (contains? s 4) (find m :a))
  (prn (persistent! v)) (prn (persistent! m)) (prn (persistent! hm)) (prn (persistent! s))
  (println (caught (conj! v 1)) (caught (count v)) (caught (persistent! m)) (caught (get m :a)) (caught (:a hm)) (caught (disj! s 1))))

;; the collection a transient came from stays as it was
(let [v (vec (range 10)) t (transient v)]
  (conj! t :x) (assoc! t 0 :zero) (pop! t) (pop! t) (conj! t :y)
  (prn v (persistent! t) (conj v :after)))
(let [v [1 2 3] a (transient v) b (transient v)]
  (conj! a :a) (conj! b :b)
  (prn (persistent! a) (persistent! b) v))
(let [v (conj [1 2 3] 4) t (transient v)]
  (pop! t) (conj! t :new)
  (prn v (persistent! t)))
(let [m {:a 1 :b 2} t (transient m)]
  (assoc! t :a 10 :c 3)
  (prn m (persistent! t)))
(let [p (persistent! (conj! (transient [1]) 2)) q (conj p 3) r (conj p 4)] (prn p q r))

;; an array map that is full is left behind
(let [t (transient {:a 0}) u (reduce (fn [t i] (assoc! t i i)) t (range 8))]
  (prn (identical? t u) (count t) (count u) (class t) (class u) (count (persistent! u)) (persistent! t)))
(let [t (transient (array-map 1 1 2 2 3 3 4 4 5 5 6 6 7 7 8 8 9 9 10 10))]
  (dissoc! t 1) (assoc! t :x 1 :y 2) (prn (persistent! t)))

;; the usual way
(prn (persistent! (reduce conj! (transient []) (range 40))))
(prn (= (into {} (map (juxt identity str)) (range 1000))
        (persistent! (reduce (fn [m i] (assoc! m i (str i))) (transient {}) (range 1000)))))
(prn (persistent! (reduce conj! (transient {}) [[:a 1] {:b 2 :c 3} (first {:d 4}) nil])))
(prn (persistent! (dissoc! (transient {:a 1 :b 2 :c 3 :d 4}) :a)) (persistent! (dissoc! (transient {:a 1}) :a :b)))
(prn (persistent! (conj!)) (conj! [1]) (persistent! (conj! (transient #{}))) (persistent! (transient [])))
(prn (meta (persistent! (transient ^{:m 1} [1 2]))) (meta (with-meta (persistent! (transient [1])) {:x 1})))
(prn (class (transient [])) (class (transient {})) (class (transient (hash-map 1 2))) (class (transient #{})))
(prn (map #(instance? clojure.lang.ITransientCollection %) [(transient []) (transient {}) [] nil]) (counted? (transient [])))
(let [t (transient [1 2])] (prn (= t t) (= t (transient [1 2])) (= [1 2] t) (identical? t (conj! t 3)) (coll? t)))

;; errors
(println (kind (transient '(1 2))) (kind (conj! [1] 2)) (kind (persistent! {})))
(println (caught (pop! (transient []))) (kind (assoc! (transient [1]) 5 1)) (caught (assoc! (transient [1]) :a 1)))
(println (kind (seq (transient [1]))) (kind (nth (transient [1]) 4)) (kind (transient nil))
         (kind (dissoc! (transient [1]) 0)) (kind (pop! (transient {}))) (kind (assoc! (transient #{}) 1 2)) (kind (transient (sorted-map))))
(println (caught (slurp nil)))

;; a local that holds one across threads, and one in an atom
(let [t (transient [])]
  @(future (dotimes [i 5] (conj! t i)))
  (prn (persistent! t)))
