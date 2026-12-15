;; hash values are Clojure's own (Murmur3), and so is the order of hash maps
;; and sets; .hashCode is Java's
(ns my-app.hash-test
  (:require [clojure.set :as set] [clojure.string :as str] [clojure.walk :as walk]))

(defrecord Point [x y])
(defrecord Other-Thing [x])
(deftype Plain [a]
  Object
  (equals [_ o] (and (instance? Plain o) (= a (.-a ^Plain o))))
  (hashCode [_] (unchecked-int (* 7 (hash a)))))
(deftype Both [a]
  clojure.lang.IHashEq
  (hasheq [_] (int 11))
  Object
  (hashCode [_] (int 22)))

(def values
  [nil true false 0 1 -1 42 -7 2147483647 2147483648 -2147483649 Long/MAX_VALUE Long/MIN_VALUE
   0.0 -0.0 1.0 1.5 -2.25 1e300 Double/MIN_VALUE ##Inf ##-Inf 3.14159
   1N -5N 123456789012345678901234567890N -123456789012345678901234567890N 18446744073709551616N
   1/2 -7/3 123456789012345678901/1000
   0M 0.00M 1M 1.0M 1.50M -2.25M 1E+10M 1234567890123456789012.5M -0.001M
   "" "a" "ab" "abc" "hello, world" "Grüße" "你好" "a😀b" "the quick brown fox jumps over the lazy dog"
   \a \space \ü \你
   :a :b :foo/bar :a-longer-keyword :my.ns/key? 'a 'foo/bar 'x.y.Z '+ (keyword "with space")
   [] [1] [1 2] [1 2 3] [nil] [[1] [2 [3]]] [:a "b" \c 1.5] (vec (range 100))
   '() '(1) '(1 2 3) (range 5) (map inc [1 2]) (lazy-seq [1]) (lazy-seq nil) (cons 1 [2]) (seq [1 2]) (rseq [1 2]) (repeat 3 :x)
   {} {:a 1} {:a 1 :b 2} {"k" [1 2]} {nil nil} {{:a 1} #{1}} (zipmap (range 50) (range 50)) (sorted-map 1 2 3 4) (array-map 3 4 1 2)
   #{} #{1} #{1 2 3} #{nil} #{#{:a} #{:b}} (set (range 50)) (sorted-set 3 1 2)
   (first {:a 1}) (into clojure.lang.PersistentQueue/EMPTY [1 2 3])
   (->Point 1 2) (assoc (->Point 1 2) :z 3) (->Other-Thing :q) [(->Point nil nil)]
   (->Plain 5) (->Both 5) [(->Plain 5)] {(->Both 1) 2}
   #uuid "f81d4fae-7dec-11d0-a765-00a0c91e6bf6" #inst "2026-12-15T10:20:30.456Z" (java.io.File. "/tmp/x")
   (tagged-literal 'foo [1 2])])

(doseq [v values] (println (if (instance? Plain v) "plain" (if (instance? Both v) "both" (pr-str (if (coll? v) (count v) (if (instance? java.io.File v) (str v) v))))) (hash v)))
(println "--- .hashCode")
(doseq [v values :when (and (some? v) (not (and (instance? clojure.lang.LazySeq v) (empty? v))))] (print (.hashCode ^Object v) ""))
(println)
(println "--- coll hashes" (hash-ordered-coll [1 2 3]) (hash-unordered-coll [1 2 3]) (hash-unordered-coll {:a 1}) (mix-collection-hash 12345 3)
         (hash-ordered-coll []) (hash-unordered-coll #{}) (hash-combine 1 2))
(println (mapv #(mod (hash %) 16) ["user-1" "user-2" :k [1 :a] 99]))

(println "--- order")
(prn #{:c :b :a} #{3 1 2} (hash-set "x" "y" "z") (set [:q :w :e :r :t :y]) (into #{} (range 20)) #{nil 1 :a "s" \c 2.5})
(prn (hash-map :c 1 :b 2 :a 3) (hash-map) (apply hash-map (range 12)) {:z 1 :y 2 :x 3})
(prn (zipmap (map #(keyword (str "k" %)) (range 40)) (range)))
(prn (into {} (map (fn [i] [(str i) i])) (range 9)) (into {} (map (fn [i] [i i])) (range 8)))
(prn (frequencies (str/split "the cat and the dog and the bird or a fish in the big blue sea" #" ")))
(prn (group-by #(mod % 10) (range 30)) (assoc (array-map 8 1 7 1 6 1 5 1 4 1 3 1 2 1 1 1) 0 1))
(let [big (zipmap (range 20) (range 20))]
  (prn (apply dissoc big (range 3 18)) (into (empty big) [[:b 1] [:a 2] [:c 3]]) (into (empty {:a 1}) [[:b 1] [:a 2] [:c 3]])
       (conj (empty #{1}) :b :a) (persistent! (assoc! (transient (hash-map :c 1 :a 2)) :b 3)) (update-vals (hash-map :c 1 :b 2 :a 3) inc)
       (walk/postwalk identity (hash-map :c 1 :b 2 :a 3)) (select-keys (hash-map :c 1 :b 2 :a 3) [:a :b :c]) (merge (hash-map :c 1 :b 2) {:a 1})))
(prn (set/union #{:a :b} #{:c :d}) (set/difference #{:a :b :c :d :e} #{:c}) (set/intersection #{1 2 3 4} #{2 3 4 5}) (disj #{:a :b :c :d} :b)
     (set (map str (range 30))) (distinct [3 1 3]) (keys (hash-map 1 2 3 4 5 6)) (vals (hash-map :c 1 :b 2 :a 3)))
(prn (nth (iterate #(assoc % (count %) 1) {}) 40))
;; keys of one hash: "Aa" and "BB"
(prn (= (hash "Aa") (hash "BB")) (hash-map "Aa" 1 "BB" 2 "C" 3) (hash-map "BB" 2 "Aa" 1) (get (hash-map "Aa" 1 "BB" 2) "BB") (dissoc (hash-map "Aa" 1 "BB" 2) "Aa"))
(prn (set (for [a "ab" b "cd" c (range 4)] [a b c])) (set (map #(->Point % 1) (range 3))) (hash-map [1 2] 1 '(3 4) 2 {:a 1} 3))
(shutdown-agents)
