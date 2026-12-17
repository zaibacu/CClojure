(ns typed-numbers)

;; Longs, doubles and booleans the compiler knows the type of are kept in C
;; variables (cclojure.types); these must behave as the generic code does,
;; and as Clojure on the JVM.

(defmacro try-ex [& body]
  `(try ~@body (catch Throwable e# [(.getSimpleName (class e#)) (ex-message e#)])))

(defn arith [a b] (let [x (long a) y (long b)] [(+ x y) (- x y) (* x y) (quot x y) (rem x y) (mod x y) (inc x) (dec y) (- x)]))
(defn darith [a b] (let [x (double a) y (double b)] [(+ x y) (- x y) (* x y) (/ x y) (inc x) (dec y) (- x)]))
(defn mixed [] (let [i 3 d 0.5] [(+ i d) (* i d) (- i d) (/ i 2) (/ i d) (< i d) (== i 3.0) (= i 3.0) (= i 3) (= d 0.5)]))
(defn preds [x] (let [n (long x) d (double x)] [(zero? n) (pos? n) (neg? n) (even? n) (odd? n) (zero? d) (pos? d) (neg? d)]))

(defn sum-to [n] (loop [i 0 acc 0] (if (< i n) (recur (inc i) (+ acc i)) acc)))
(defn fsum [^long n] (loop [i 0 acc 0.0] (if (< i n) (recur (inc i) (+ acc (* i 0.5))) acc)))
(defn widen [n] (loop [i 0 acc 0] (if (< i n) (recur (inc i) (if (odd? i) (+ acc 0.5) acc)) acc)))
(defn widen-long [n] (loop [i 0 acc 0] (if (< i n) (recur (inc i) (if (= i 2) :done acc)) acc)))
(defn nested [n] (loop [i 0 t 0] (if (< i n) (recur (inc i) (+ t (loop [j 0 s 0] (if (< j i) (recur (inc j) (+ s j)) s)))) t)))
(defn dist [x1 y1 x2 y2] (let [dx (- x2 x1) dy (- y2 y1)] (Math/sqrt (+ (* dx dx) (* dy dy)))))
(defn fib [n] (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))
(defn hinted [^long n ^double x] [n x (* n x)])
(defn hinted-recur [^long n acc] (if (pos? n) (recur (dec n) (conj acc n)) acc))
(defn captures [n] (let [k (* n 2) d (* n 0.5)] (fn [x] [(+ x k) d])))
(defn booleans [a b] (let [x (< a b) y (not x)] [x y (and x y) (or x y) (if x :lt :ge) (nil? a) (some? b)]))
(defn maths [x] (let [d (double x)] [(Math/sqrt d) (Math/floor d) (Math/ceil d) (Math/abs d) (Math/pow d 2) (Math/signum (- d)) (long d)]))
(defn count-it [xs] (let [n (count xs)] (* n 2)))

(defn -main []
  (println (arith 7 -2) (arith -7 2) (darith 7 -2) (darith 1 0))
  (println (mixed) (preds 0) (preds -3) (preds 4))
  (println (sum-to 100) (fsum 10) (widen 5) (widen-long 5) (nested 5))
  (println (dist 0.0 0.0 3.0 4.0) (dist 0 0 3 4) (fib 20) (hinted 3 1.5) (hinted 2.7 2) (hinted-recur 3 []))
  (println ((captures 3) 1) (booleans 1 2) (booleans 2 1) (maths 2.5) (maths -2.5) (count-it [1 2 3]))
  (println "nan" (let [n ##NaN x 1.0] [(< x n) (<= x n) (>= x n) (== n n) (= n n) (zero? n) (pos? n)]))
  (println "overflow" (try-ex (let [x Long/MAX_VALUE] (inc x))) (try-ex (let [x Long/MIN_VALUE] (- x)))
           (try-ex (let [x 4611686018427387904] (* x 2))) (try-ex (let [x Long/MIN_VALUE] (dec x))))
  (println "big" (let [x 4611686018427387903] [(inc x) (* x 2) (- (- x) 2)]))
  ;; by a zero long, the JVM's message depends on whether it sees primitives
  ;; ("/ by zero") or objects ("Divide by zero"): only the class here
  (println "division" (map first [(try-ex (let [x 7 y 0] (quot x y))) (try-ex (let [x 7 y 0] (rem x y))) (try-ex (let [x 7 y 0] (mod x y)))])
           (let [x Long/MIN_VALUE y -1] [(try-ex (quot x y)) (rem x y) (mod x y)]) (let [x 7.0 y 0.0] (/ x y)))
  (println "cast" (try-ex (let [d 1e20] (long d))) (let [d -2.9] (long d)) (try (hinted nil 1.0) (catch NullPointerException _ :npe)))
  (println "redef" (with-redefs [dist (fn [& _] :stubbed)] (dist 1.0 2.0 3.0 4.0)) (dist 1.0 2.0 3.0 4.0))
  (println "fib" (with-redefs [fib (fn [n] 100)] (fib 10.0))))
