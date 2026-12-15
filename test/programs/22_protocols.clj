(ns protocols)

(defprotocol Shape
  "Geometric shapes."
  (area [this] "The area.")
  (scale [this k])
  (describe [this] [this prefix]))

(defrecord Circle [r]
  Shape
  (area [_] (* 3 r r))
  (scale [this k] (assoc this :r (* r k)))
  (describe [this] (describe this "circle"))
  (describe [_ prefix] (str prefix " r=" r)))

(defrecord Rect [w h]
  Shape
  (area [_] (* w h))
  (scale [_ k] (->Rect (* w k) (* h k)))
  (describe [this] (str "rect " w "x" h))
  (describe [this prefix] (str prefix " " (describe this))))

(def shapes [(->Circle 2) (Rect. 3 4) (map->Rect {:w 1 :h 5})])
(println (map area shapes))
(println (map describe shapes))
(println (describe (first shapes) "a"))
(println (area (scale (first shapes) 2)) (scale (second shapes) 2))

;; records are maps
(def c (->Circle 2))
(println c (pr-str c))
(println (:r c) (get c :r) (count c) (keys c) (vals c) (contains? c :r))
(println (assoc c :color :red) (type (assoc c :color :red)))
(println (dissoc c :r) (map? c) (record? c) (record? {:r 2}))
(println (= c (->Circle 2)) (= c {:r 2}) (= c (->Circle 3)))
(println (into {} c) (merge c {:r 10}) (update c :r inc))
(let [{:keys [r]} c] (println "destructured" r))
(println (instance? Circle c) (instance? Rect c) (= Circle (type c)))
(println (.-w (->Rect 7 8)) (:h (->Rect 7 8)))
(println (map->Circle {:r 1 :extra true}))
(println (conj (->Circle 1) [:x 1]))

;; extending existing types
(defprotocol Describe
  (desc [x]))

(extend-protocol Describe
  nil (desc [_] "nothing")
  String (desc [s] (str "string of " (count s)))
  Long (desc [n] (str "long " n))
  clojure.lang.Keyword (desc [k] (str "keyword " (name k)))
  clojure.lang.IPersistentVector (desc [v] (str "vector of " (count v)))
  clojure.lang.IPersistentMap (desc [m] (str "map with " (count m) " keys"))
  Object (desc [x] "something else"))

(extend-type Circle
  Describe
  (desc [c] (str "a circle, area " (area c))))

(println (map desc [nil "abc" 42 :kw [1 2] {:a 1} #{1} 1.5 (->Circle 1) (->Rect 1 2)]))
(println (satisfies? Shape c) (satisfies? Shape "x") (satisfies? Describe 1.5))
(println (extends? Describe String) (extends? Shape String))

(defprotocol Counter (incr [c]) (current [c]))
(extend clojure.lang.Atom
  Counter
  {:incr (fn [a] (swap! a inc))
   :current (fn [a] @a)})
(let [a (atom 0)] (incr a) (incr a) (println "atom counter" (current a)))

;; deftype
(deftype Pair [a b]
  Shape
  (area [_] (* a b))
  (scale [_ k] (Pair. (* a k) (* b k)))
  (describe [_] (str "pair " a " " b))
  (describe [this p] (str p (describe this)))
  Object
  (toString [_] (str "<" a "," b ">")))

(def p (->Pair 2 5))
(println (area p) (describe (scale p 3)) (str p) (.-a p) (.-b p))
(println (instance? Pair p) (map? p) (= p (->Pair 2 5)) (= p p))

;; reify closes over locals
(defn counter-shape [n]
  (let [hits (atom 0)]
    (reify
      Shape
      (area [_] (swap! hits inc) (* n @hits))
      (scale [this _] this)
      (describe [_] (str "reified " n))
      (describe [this p] (str p (describe this)))
      clojure.lang.IDeref
      (deref [_] @hits))))

(let [s (counter-shape 10)]
  (println (area s) (area s) (describe s "*") @s (satisfies? Shape s)))
(println (str (reify Object (toString [_] "custom string"))))
(def f (reify clojure.lang.IFn (invoke [_ x] (* x 2)) (invoke [_ x y] (+ x y))))
(println (f 21) (f 1 2) (map f [1 2 3]))

;; errors
(try (area "x")
     (catch IllegalArgumentException e (println (ex-message e))))
(try (area nil)
     (catch IllegalArgumentException e (println (ex-message e))))
