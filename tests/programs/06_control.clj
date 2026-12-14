(ns control)

(defn classify [n]
  (cond
    (neg? n) :negative
    (zero? n) :zero
    (< n 10) :small
    :else :large))
(println (map classify [-5 0 5 50]))

(defn kind [x]
  (case x
    1 :one
    (2 3) :two-or-three
    "s" :string
    :k :keyword
    [1 2] :vector
    :default))
(println (map kind [1 2 3 "s" :k [1 2] 99]))

(println (condp = 3 1 :a 3 :c :none) (condp < 5 10 :gt10 3 :gt3 :none))
(println (when true :w) (when-not false :wn) (if-not nil :in))
(println (if-let [x (seq [1])] x :empty) (if-let [x (seq [])] x :empty))
(println (when-let [x 5] (* x 2)) (when-some [x false] [x]) (if-some [x nil] x :nil))
(println (-> 5 inc (* 2) str) (->> (range 5) (map inc) (reduce +)))
(println (as-> 3 x (* x x) (+ x 1)) (some-> {:a {:b 1}} :a :b inc) (some-> nil :a))
(println (cond-> 1 true inc false (* 100) true (* 10)) (cond->> [1 2] true (map inc)))
(doto (atom 0) (swap! inc) (swap! inc) (-> deref println))

(dotimes [i 3] (print i " "))
(println)
(doseq [x [1 2] y [:a :b] :when (not= [x y] [2 :a])] (print [x y]))
(println)
(doseq [x (range 10) :while (< x 3)] (print x))
(println)

(def a (atom 0))
(while (< @a 5) (swap! a inc))
(println @a)

(println (try (throw (ex-info "boom" {:code 42}))
              (catch clojure.lang.ExceptionInfo e [(ex-message e) (ex-data e)])))
(println (try (/ 1 0) (catch Exception e :caught) (finally (println "finally ran"))))
(println (try :ok (finally (println "finally on success"))))
(defn risky [x] (if (> x 2) (throw (IllegalArgumentException. (str "too big: " x))) x))
(println (try (mapv risky [1 2 3]) (catch IllegalArgumentException e (str "IAE " (.getMessage e)))))
(println (try (try (throw (Exception. "inner")) (finally (println "cleanup")))
              (catch Exception e (str "outer caught " (ex-message e)))))
(println (try (nth [1 2] 5) (catch IndexOutOfBoundsException e :oob)))
(println (try (assert (= 1 2)) (catch AssertionError e (ex-message e))))
(println (try (throw (ex-info "x" {})) (catch ArithmeticException e :wrong) (catch Exception e :right)))
(defn nested-try [n]
  (loop [i 0 acc []]
    (if (< i n)
      (recur (inc i) (conj acc (try (if (odd? i) (throw (ex-info "odd" {:i i})) i)
                                    (catch Exception e (:i (ex-data e))))))
      acc)))
(println (nested-try 6))
(println (with-out-str (print "captured") (print " output")))
