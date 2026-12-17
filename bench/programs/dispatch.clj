(ns dispatch
  "Calls: protocols, multimethods, records, closures, apply, exceptions.")

(defprotocol Shape (area [s]) (scale [s k]))
(defrecord Circle [r] Shape (area [_] (* 3.14159 r r)) (scale [_ k] (->Circle (* r k))))
(defrecord Rect [w h] Shape (area [_] (* w h)) (scale [_ k] (->Rect (* w k) (* h k))))
(deftype Square [s] Shape (area [_] (* s s)) (scale [_ k] (Square. (* s k))))
(extend-protocol Shape
  clojure.lang.PersistentVector
  (area [v] (count v))
  (scale [v k] (into v (repeat k 0))))

(defmulti describe :kind)
(defmethod describe :circle [m] (:r m))
(defmethod describe :rect [m] (* (:w m) (:h m)))
(defmethod describe :default [_] 0)

(defn add3 [a b c] (+ a b c))
(defn str-count [& xs] (count xs))

(defn benchmarks []
  (let [shapes (vec (take 1000 (cycle [(->Circle 1.0) (->Rect 2.0 3.0) (Square. 2.0) [1 2 3]])))
        maps (vec (take 1000 (cycle [{:kind :circle :r 2} {:kind :rect :w 2 :h 3} {:kind :other}])))]
    [["protocol calls, 4 types, 200k" #(reduce (fn [s i] (+ s (area (nth shapes (mod i 1000))))) 0.0 (range 200000))]
     ["protocol call returning a record, 100k" #(reduce (fn [s i] (+ s (:r (scale (->Circle 1.0) i)))) 0 (range 100000))]
     ["multimethod dispatch, 200k" #(reduce (fn [s i] (+ s (describe (nth maps (mod i 1000))))) 0 (range 200000))]
     ["record field access and assoc, 200k" #(reduce (fn [s i] (let [c (assoc (->Rect i 2) :w (inc i))] (+ s (:w c) (.-h c)))) 0 (range 200000))]
     ["closures: comp and partial, 200k" #(let [f (comp inc (partial * 2) dec)] (reduce (fn [s i] (+ s (f i))) 0 (range 200000)))]
     ["apply with a seq, 100k" #(reduce (fn [s i] (+ s (apply add3 i [1 2]))) 0 (range 100000))]
     ["variadic calls, 100k" #(reduce (fn [s i] (+ s (max i 3 7 1) (str-count i))) 0 (range 100000))]
     ["throw and catch, 20k" #(reduce (fn [s i] (+ s (try (throw (ex-info "x" {:i i})) (catch Exception e (:i (ex-data e)))))) 0 (range 20000))]
     ["atom swap!, 200k" #(let [a (atom 0)] (dotimes [i 200000] (swap! a + i)) @a)]]))

