(ns direct-calls)

;; Calls whose function is known when compiling go to a version of it with C
;; parameters, and its result stays unboxed (cclojure.versions), unless the
;; var may be redefined. These must behave as calls through the var do.

(defmacro try-ex [& body]
  `(try ~@body (catch Throwable e# [(.getSimpleName (class e#)) (ex-message e#)])))

;; results: long, double, boolean, of several types, none
(defn fib [n] (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))
(defn ack [m n] (cond (zero? m) (inc n) (zero? n) (ack (dec m) 1) :else (ack (dec m) (ack m (dec n)))))
(defn hyp [a b] (Math/sqrt (+ (* a a) (* b b))))
(defn size [xs] (count xs))
(defn empty-ish? [xs] (zero? (count xs)))
(defn either [n] (if (pos? n) n 0.5))
(defn maybe [n] (when (pos? n) n))
(defn fail [msg] (throw (ex-info msg {})))
(defn checked [n] (if (neg? n) (fail "negative") (* n 2)))
(defn never [n] (if (pos? n) (never (dec n)) (fail "never")))
(defn power [b e] (if (zero? e) 1 (* b (power b (dec e)))))
(defn half-sum [n] (if (zero? n) 0.0 (+ (* n 0.5) (half-sum (dec n)))))
(defn hinted [^long n ^double x] (+ n x))

;; mutual recursion, one declared first
(declare is-odd?)
(defn is-even? [n] (if (zero? n) true (is-odd? (dec n))))
(defn is-odd? [n] (if (zero? n) false (is-even? (dec n))))
(declare hof-m)
(defn hof-f [n] (if (zero? n) 1 (- n (hof-m (hof-f (dec n))))))
(defn hof-m [n] (if (zero? n) 0 (- n (hof-f (hof-m (dec n))))))
;; mutual recursion whose results differ in type
(declare other)
(defn one [n] (if (zero? n) 1 (other (dec n))))
(defn other [n] (if (zero? n) :zero (one (dec n))))

;; arities, varargs, destructuring, recur to the fn
(defn multi ([a] (multi a 10)) ([a b] (+ a b)) ([a b & more] (count more)))
(defn point [{:keys [x y]}] (+ (size x) (size y)))
(defn down [n acc] (if (zero? n) acc (recur (dec n) (inc acc))))

;; redefined, each in its way: no result may be taken to be what it was
(defn r1 [n] (* n 2))
(defn r2 [n] (* n 2))
(defn r3 [n] (* n 2))
(defn r4 [n] (* n 2))
(defn ^:dynamic r5 [n] (* n 2))
(defn r6 [n] (* n 2))
(defn call-all [n] [(r1 n) (r2 n) (r3 n) (r4 n) (r5 n) (r6 n)])
(defn typed-calls [] [(r1 1) (r2 1) (r3 1) (r4 1) (r5 1) (r6 1)])
(defn r6 [n] (str "second " n))
(when (= 1 (count [1])) (defn r4 [n] [:nested n]))

;; local functions
(defn locals [n]
  (let [sq (fn [x] (* x x))
        k (* n 3)
        add-k (fn [x] (+ x k))]
    [(sq 3) (sq 1.5) (add-k 1) (+ (sq n) (add-k n)) (map sq [1 2])]))
(defn named [n] ((fn fact [k] (if (zero? k) 1 (* k (fact (dec k))))) n))
(defn mutual [n]
  (letfn [(ev [k] (if (zero? k) true (od (dec k))))
          (od [k] (if (zero? k) false (ev (dec k))))]
    [(ev n) (od n) (if (ev 4) :even :odd)]))
(defn shadow [f x] (let [f (fn [y] (f (inc y)))] (f x)))
(defn wrong-arity [] (let [f (fn [x] x)] (try (apply f [1 2]) (catch clojure.lang.ArityException _ :arity))))

;; before its definition has run
(declare later)
(defn use-later [n] (inc (later n)))
(def too-early (try (use-later 1) (catch Throwable _ :unbound)))
(defn later [n] (* n 10))

;; tail calls that change type and depth, over a fn with a value in its frame
(defn steps [n] (let [v [n 1]] (if (zero? n) 0 (steps (- (long n) (long (nth v 1)))))))
(defn first-of [xs] (if (seq xs) (first xs) 0))

;; (:k m) and (get m :k) of a keyword written there
(defrecord Rec [a b])
(deftype Look [] clojure.lang.ILookup (valAt [_ k] [:look k nil]) (valAt [_ k nf] [:look k nf]))
(defn kws [m] [(:a m) (:a m :none) (:z m) (:z m :none) (get m :a) (get m :z 1) (let [{:keys [a z] :or {z 9}} m] [a z])])

(defn -main []
  (println (map kws [{:a 1} {:a nil} {} nil (->Rec 1 2) (assoc (->Rec 1 2) :z 3) (dissoc (->Rec 1 2) :a)]))
  (println (map kws [#{:a} [1 2] "abc" 5 (into {:a 1} (map vector (range 50) (range 50))) (sorted-map :a 1 :z 2)]))
  (println ((juxt :a #(:a % 1) #(:b % 1) #(get % :a)) (Look.)) (:a (transient {:a 1})) (try ((fn [f] (f)) :a) (catch Exception _ :arity)))
  (println (fib 20) (fib 20.0) (ack 2 3) (hyp 3 4) (hyp 3.0 4) (size [1 2]) (size nil) (empty-ish? []) (empty-ish? "a"))
  (println (either 1) (either -1) (maybe 1) (maybe -1) (inc (either 1)) (nil? (maybe -1)))
  (println (checked 4) (try-ex (checked -1)) (try-ex (never 3)) (power 2 10) (power 2 62) (power 1.5 2) (half-sum 4))
  (println (try-ex (power 2 64)) (first (try-ex (fib "x"))) (= 1 (power 1 1)) (= 1.0 (half-sum 1)))
  (println (hinted 1 2.0) (hinted 1 2) (hinted (first [3]) 2.5))
  (println (is-even? 10) (is-odd? 10) (if (is-even? 7) :y :n) (mapv is-even? (range 4)) (mapv hof-f (range 12)) (hof-m 12))
  (println (one 4) (one 5) (other 3))
  (println (multi 1) (multi 1 2) (multi 1 2 3 4) (point {:x [1] :y [1 2]}) (down 5 0) (down 5 0.5))
  (println (call-all 4) (typed-calls))
  (println (with-redefs [r1 (fn [n] [:stub n]) r2 (constantly nil)] [(call-all 4) (typed-calls)]))
  (alter-var-root #'r3 (fn [old] (fn [n] (str "altered " (old n)))))
  (println (call-all 4) (typed-calls))
  (println (binding [r5 (fn [n] :bound)] [(call-all 4) (typed-calls)]))
  (println (locals 5) (named 10) (try-ex (named 25)) (mutual 5) (shadow inc 1) (shadow str 1) (wrong-arity))
  (println too-early (use-later 2) (first-of [7]) (first-of []) (first-of ["a"]))
  (println (steps 1000))
  (println (reduce + (map fib (range 10))) (apply hyp [6 8])))
