;; metadata: on literals, kept by the functions that keep it, never compared
(ns metadata
  (:require [clojure.set :as set]
            [clojure.walk :as walk]))

(defrecord Point [x y])
(deftype Plain [x])
(deftype Own [x m]
  clojure.lang.IObj
  (meta [_] m)
  (withMeta [_ m] (Own. x m)))

(defmacro show [& forms]
  `(do ~@(for [f forms] `(println '~f "=>" (try (pr-str ~f) (catch Exception e# (.getName (class e#))))))))

(defn m [x] (with-meta x {:m 1}))
(defn rule [f doc] (with-meta f {:doc doc}))

(defn -main [& args]
  (let [n (count args) big (zipmap (range 40) (range 40))]
    (println "literals" (meta ^{:a 1} [1 2]) (meta ^:b {:x n}) (meta ^{:c n} #{n}) (meta ^:d (fn [x] x)) (meta '^:e sym) (dissoc (meta '^{:f 2} (a b)) :line :column) (meta [1]))
    (println "kinds" (mapv (comp meta m) [[1] [] {} {:a 1} big #{} #{1} '(1 2) (cons 1 [2]) (seq [1 2]) (map inc [1 2]) 's (->Point 1 2) inc (fn [] n)
                                         clojure.lang.PersistentQueue/EMPTY (range 3) (rseq [1 2])]))
    (println "same values" (mapv #(= % (m %)) [[1] {:a 1} big #{1} '(1 2) 's (->Point 1 2)]) (= (hash 's) (hash (m 's))) (get {(m 's) 1} 's) (get {'s 1} (m 's))
             (pr-str (m [1 {:a 's}])) ((m inc) 1) ((m (fn [a & r] [a r n])) 1 2 3) (= inc (m inc)))
    (println "kept" (mapv meta [(conj (m [1]) 2) (assoc (m [1]) 0 2) (pop (m [1 2])) (conj (m {}) [1 2]) (assoc (m {}) 1 2) (assoc (m big) 100 2) (dissoc (m big) 3)
                                (dissoc (m {1 2}) 1) (conj (m #{}) 1) (disj (m #{1 2}) 1) (conj (m '(1)) 2) (assoc (m (->Point 1 2)) :x 5) (assoc (m (->Point 1 2)) :z 5)
                                (into (m []) (range 50)) (into (m {}) {1 2}) (into (m #{}) (map inc) [1 2]) (empty (m [1])) (empty (m {1 2})) (merge (m {1 2}) {3 4})
                                (merge {1 2} (m {3 4})) (select-keys (m {1 2 3 4}) [1]) (update (m {1 2}) 1 inc) (assoc-in (m {}) [1 2] 3) (update-vals (m {1 2}) inc)
                                (conj (m clojure.lang.PersistentQueue/EMPTY) 1) (pop (conj (m clojure.lang.PersistentQueue/EMPTY) 1)) (apply assoc (m {}) [1 2 3 4])
                                (reduce conj (m []) [1 2]) (assoc (m {1 2}) 1 2) (walk/postwalk identity (m [1])) (set/union (m #{1}) #{2}) (merge-with + (m {1 1}) {1 2})]))
    (println "dropped" (mapv meta [(conj (m (cons 1 [2])) 0) (cons 0 (m [1])) (rest (m [1 2])) (seq (m [1 2])) (map inc (m [1])) (mapv inc (m [1])) (vec (m [1]))
                                   (set (m #{1})) (subvec (m [1 2]) 0 1) (pop (m '(1 2))) (next (m '(1 2))) (filterv odd? (m [1]))]))
    (println "seq of a list" (meta (seq (m '(1 2)))) (meta (sort (m [2 1]))))
    (println "changed" (meta (with-meta (m [1]) nil)) (meta (with-meta (m [1]) {:n 2})) (meta (vary-meta (m [1]) assoc :k 3)) (meta (vary-meta [1] assoc :k 3)))
    (show (with-meta 1 {}) (with-meta "s" {}) (with-meta :k {}) (with-meta nil {}) (with-meta (Plain. 1) {}) (with-meta (atom 1) {}) (with-meta [1] 5) (meta 1) (meta nil) (meta (Plain. 1)))
    (println (meta (with-meta (Own. 1 nil) {:own true})) (.-x (with-meta (Own. 7 nil) {})) (:x (with-meta (->Point 1 2) {:a 1})))
    (let [fs (mapv #(rule (fn [x] (+ x %)) (str "adds " %)) (range 3))]
      (println (map (fn [f] [(:doc (meta f)) (f 10)]) fs) (map :doc (map meta (sort-by (comp :doc meta) > [])))))
    (println (walk/postwalk #(if (number? %) (inc %) %) [1 {:a 2 3 [4]} #{5} '(6 7) (map inc [8]) (sorted-map 2 1 1 2) (->Point 1 [2]) (sorted-set 3 1) (first {1 2})])
             (walk/prewalk #(if (and (vector? %) (map-entry? %)) (vec (reverse %)) %) {:a 1})
             (class (walk/postwalk identity (sorted-map 1 2))) (map-entry? (walk/postwalk identity (first {1 2}))))
    (println (apply array-map (range 24)) (assoc (apply array-map (range 24)) 4 :x) (array-map :b 1 :a 2 :b 3) (count (assoc (apply array-map (range 24)) :new 1))
             (get (apply array-map (range 24)) 22) (meta (with-meta (apply array-map (range 24)) {:m 1})))
    (println (reduce (fn [v i] (if (= {:m 1} (meta v)) (conj v i) (reduced :lost))) (m []) (range 20)))))
