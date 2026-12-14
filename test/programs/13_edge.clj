(ns edge)

;; closures over several levels
(defn outer [a]
  (fn [b]
    (fn [c]
      (fn [d] [a b c d]))))
(println ((((outer 1) 2) 3) 4))

;; locals shadowing core functions and macros
(let [map {:a 1} list [1 2] count 7 when 3]
  (println (get map :a) list count when))
(defn uses-shadow [str] (clojure.core/str "<" str ">"))
(println (uses-shadow "x"))

;; user definition shadowing a core function
(defn inc [x] (+ x 100))
(println (inc 1) (map inc [1 2]))
(println (clojure.core/inc 1))

;; recur in a variadic function
(defn sum-all [acc & xs]
  (if (seq xs) (recur (+ acc (first xs)) (next xs)) acc))
(println (sum-all 0 1 2 3 4))

;; recur through a named fn's arity
(println ((fn count-up [n acc] (if (= n 0) acc (recur (dec n) (conj acc n)))) 5 []))

;; nested loops with recur to the inner loop
(println (loop [i 0 acc []]
           (if (< i 3)
             (recur (inc' i) (conj acc (loop [j 0 s 0] (if (< j i) (recur (inc' j) (+ s j)) s))))
             acc)))

;; try inside loop body and rethrow from finally
(println (loop [i 0 acc []]
           (if (< i 4)
             (recur (clojure.core/inc i)
                    (conj acc (try (when (even? i) (throw (ex-info "e" {:i i}))) i
                                   (catch Exception e (- (:i (ex-data e)))))))
             acc)))
(def log (atom []))
(println (try
           (try (throw (ex-info "inner" {}))
                (finally (swap! log conj :finally1)))
           (catch Exception e (swap! log conj :caught) (ex-message e))
           (finally (swap! log conj :finally2))))
(println @log)
(println (try (try (throw (Exception. "a")) (catch Exception e (throw (ex-info "b" {:from (ex-message e)}))))
              (catch Exception e [(ex-message e) (ex-data e)])))

;; deep non-tail recursion
(defn depth [n] (if (zero? n) 0 (clojure.core/inc (depth (dec n)))))
(println (depth 10000))

;; closures capturing loop state, created in reduce
(def adders (reduce (fn [acc n] (conj acc (fn [x] (+ x n)))) [] (range 3)))
(println (map #(% 10) adders))

;; fns as map values and keys
(def ops {:add + :mul * :max max})
(println (map (fn [[k f]] [k (f 3 4)]) (sort-by first ops)))

;; nested #() and %&
(println (map #(apply str %&) ["a" "b"] ["c" "d"]))

;; metadata and docstrings are accepted
(defn ^:private documented "doc string" {:added "1.0"} [x] x)
(println (documented :ok))

;; namespaced keywords
(println ::local :other/kw (namespace ::local))

;; lazy seqs mixed with closures and recursion
(defn interleave-all [& colls]
  (lazy-seq
   (let [ss (keep seq colls)]
     (when (seq ss)
       (concat (map first ss) (apply interleave-all (map rest ss)))))))
(println (interleave-all [1 2 3] [:a] ["x" "y"]))

;; string/char edge cases
(println (str "unicode: " "héllo wörld ✓") (count "✓✓") (apply str (reverse "ab✓")))
(prn "esc\\aped" "new\nline" \tab)

;; numbers at boundaries
(println (* 3037000499 3037000499) (- Long/MIN_VALUE 0) (quot Long/MIN_VALUE 2))
(println (try (* 3037000500 3037000500) (catch ArithmeticException _ :overflow)))
(println 1e300 (* 1e300 1e10) (- (* 1e300 1e10)) (/ 0.0 0.0) 1.0E-10 123456789.0)
(println (float 1.5) (double 1/3) (+ 0.1 0.2) 100.0 1234567.0 12345678.0)
(println (compare 1.5 1) (max 1 2.5) (min 1/2 0.3) (= 0.5 1/2) (== 0.5 1/2))
