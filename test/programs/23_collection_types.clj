(ns collection-types)

;; a map type over a vector of entries (as limestone's bst / trie are)
(deftype AssocMap [entries]
  clojure.lang.IPersistentMap
  (valAt [this k] (.valAt this k nil))
  (valAt [_ k nf] (if-let [e (some #(when (= k (first %)) %) entries)] (second e) nf))
  (count [_] (count entries))
  (seq [_] (seq entries))
  (cons [this x] (if (map? x) (reduce conj this x) (let [[k v] x] (assoc this k v))))
  (equiv [this o] (and (map? o) (= (count this) (count o))
                       (every? (fn [[k v]] (and (contains? o k) (= v (get o k)))) entries)))
  (empty [_] (AssocMap. []))
  (containsKey [_ k] (boolean (some #(= k (first %)) entries)))
  (entryAt [_ k] (some #(when (= k (first %)) %) entries))
  (assoc [this k v] (AssocMap. (conj (vec (remove #(= k (first %)) entries)) (clojure.lang.MapEntry. k v))))
  (assocEx [this k v] (assoc this k v))
  (without [_ k] (AssocMap. (vec (remove #(= k (first %)) entries))))
  clojure.lang.MapEquivalence
  clojure.lang.IFn
  (invoke [this k] (get this k))
  (invoke [this k nf] (get this k nf))
  java.util.Map
  (size [this] (count this))
  (get [this k] (get this k))
  (containsValue [_ v] (boolean (some #(= v (second %)) entries)))
  (iterator [_] (.iterator entries)))

(def am (-> (AssocMap. []) (assoc :b 2) (assoc :a 1)))
(println am (pr-str am) (count am) (:a am) (am :b) (get am :z :none) (contains? am :a) (find am :b))
(println (map? am) (coll? am) (counted? am) (associative? am) (ifn? am) (seq? am) (sorted? am))
(println (= am {:a 1 :b 2}) (= {:a 1 :b 2} am) (= (hash am) (hash {:a 1 :b 2})))
(println (keys am) (vals am) (dissoc am :b) (conj am [:c 3]) (merge am {:d 4}) (into {} am) (empty am))
(println (update am :a + 10) (reduce-kv (fn [acc k v] (+ acc v)) 0 am) (select-keys am [:a]))
(let [{:keys [a b]} am] (println "destructured" a b))

;; a stack and an indexed sequential type
(deftype Stack [items]
  clojure.lang.IPersistentStack
  (peek [_] (peek items))
  (pop [_] (Stack. (pop items)))
  (count [_] (count items))
  (cons [_ x] (Stack. (conj items x)))
  (empty [_] (Stack. []))
  (equiv [this o] (and (instance? Stack o) (= items (.-items o))))
  (seq [_] (seq (rseq items)))
  clojure.lang.Indexed
  (nth [_ i] (nth items (- (count items) 1 i)))
  (nth [_ i nf] (nth items (- (count items) 1 i) nf))
  clojure.lang.Sequential
  clojure.lang.Reversible
  (rseq [_] (seq items)))

(def st (into (Stack. []) [1 2 3]))
(println (peek st) (seq (pop st)) (count st) (nth st 0) (nth st 5 :none) (seq st) (rseq st) (first st) (rest st))
(println (= st (Stack. [1 2 3])) (= st (Stack. [1 2])) (sequential? st) (reversible? st) (map inc st))

;; a seq type: the integers from n to m
(deftype Range [n m]
  clojure.lang.ISeq
  (first [_] n)
  (next [_] (when (< (inc n) m) (Range. (inc n) m)))
  (more [this] (or (next this) ()))
  (cons [this x] (cons x this))
  (count [_] (- m n))
  (empty [_] ())
  (equiv [this o] (and (sequential? o) (= (vec this) (vec o))))
  (seq [this] this)
  clojure.lang.Sequential)

(def r (Range. 3 7))
(println r (pr-str r) (seq? r) (count r) (reduce + r) (map #(* % %) r) (= r [3 4 5 6]) (= [3 4 5 6] r) (vec r))

;; IAtom, IDeref and IPending from a reify
(defn cell [init]
  (let [a (atom init)]
    (reify
      clojure.lang.IAtom
      (swap [_ f] (swap! a f))
      (swap [_ f x] (swap! a f x))
      (swap [_ f x y] (swap! a f x y))
      (swap [_ f x y more] (apply swap! a f x y more))
      (reset [_ v] (reset! a v))
      (compareAndSet [_ o n] (compare-and-set! a o n))
      clojure.lang.IDeref
      (deref [_] @a)
      clojure.lang.IPending
      (isRealized [_] true))))

(def c (cell 1))
(println (swap! c inc) (swap! c + 10) (swap! c + 1 2) (swap! c + 1 2 3 4) (reset! c 0) (compare-and-set! c 0 5) @c (realized? c))

;; Comparable, equals/hashCode
(deftype Version [major minor]
  java.lang.Comparable
  (compareTo [_ o] (compare [major minor] [(.-major o) (.-minor o)]))
  Object
  (equals [_ o] (and (instance? Version o) (= [major minor] [(.-major o) (.-minor o)])))
  (hashCode [_] (hash [major minor]))
  (toString [_] (str major "." minor)))

(def vs [(Version. 1 10) (Version. 1 2) (Version. 0 9)])
(println (map str (sort vs)) (str (apply max-key #(.-minor %) vs)) (compare (Version. 1 0) (Version. 0 5)))
(println (= (Version. 1 2) (Version. 1 2)) (= (Version. 1 2) (Version. 1 3)) (count (set [(Version. 1 2) (Version. 1 2)])))
(println (str (get {(Version. 2 0) :two} (Version. 2 0))))

;; sorted collections, built in the same way
(def sm (sorted-map :c 3 :a 1 :b 2))
(println sm (rseq sm) (subseq sm > :a) (rsubseq sm <= :b) (subseq sm >= :a < :c) (type sm))
(println (= sm {:a 1 :b 2 :c 3}) (= (hash sm) (hash {:a 1 :b 2 :c 3})) (assoc sm :d 4) (dissoc sm :a))
(def ss (sorted-set-by > 3 1 2))
(println ss (conj ss 5) (disj ss 2) (ss 3) (contains? ss 9) (rseq ss) (subseq ss < 2) (= ss #{1 2 3}))
(println (sorted-map-by (fn [a b] (compare (count a) (count b))) "ccc" 3 "a" 1 "bb" 2))
(println (into (sorted-map) (map (fn [i] [(mod (* i 37) 101) i]) (range 101))))
(let [big (reduce (fn [m i] (assoc m (mod (* i 7919) 10007) i)) (sorted-map) (range 10007))
      half (reduce dissoc big (range 0 10007 2))]
  (println (count big) (first big) (last big) (count half) (first half) (take 3 (rsubseq half < 100))))
(println (sorted? sm) (sorted? {}) (instance? clojure.lang.PersistentTreeMap sm) (map? sm) (set? ss))

;; protocols reach these types through their interfaces
(defprotocol Describe (describe [x]))
(extend-protocol Describe
  clojure.lang.IPersistentMap (describe [m] (str "map of " (count m)))
  clojure.lang.Sequential (describe [s] (str "sequence of " (count s)))
  Object (describe [_] "something"))
(println (describe am) (describe sm) (describe st) (describe r) (describe (Version. 1 0)))
