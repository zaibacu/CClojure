(ns arith-edges
  "The inline paths of +, - and *: fixnums at the edges of their range,
  longs past it, doubles with longs, signed zeros, NaN and infinities, and
  the kinds of numbers that take the generic path")

(defn show [x] (str (pr-str x) " " (if (nil? x) "nil" (.getSimpleName (class x)))))
(defn try-op [f a b] (try (show (f a b)) (catch ArithmeticException e (str "ArithmeticException " (.getMessage e)))))

(def big 4611686018427387903)          ; 2^62 - 1: past it, longs are boxed here

(defn -main []
  (let [nums [0 1 -1 2 3 big (inc big) (- big) (- (- big) 2) 3037000499 3037000500 Long/MAX_VALUE Long/MIN_VALUE
              0.0 -0.0 1.5 -2.25 ##NaN ##Inf ##-Inf 1/3 2N 1.5M]]
    (doseq [[nm f] [["+" +] ["-" -] ["*" *]]
            a nums b nums]
      ;; called as a value: the generic operations (- is x + (- y), so
      ;; (- -1 Long/MIN_VALUE) overflows and (- -0.0 0) is 0.0)
      (println nm (pr-str a) (pr-str b) "=" (try-op f a b))))
  (println (* 2 big) (* big 2) (* -2 big) (* (inc big) 1) (+ big 1) (- (- big) 2))
  (println (= 3.0 (* 2 1.5)) (* 1.5 2) (+ 1 0.5) (- 1 0.5) (* -1 0.0) (+ -0.0 0) (- 0.0 0))
  (println (reduce * 1.0 (range 1 20)) (reduce + 0.0 (repeat 10 0.1)) (reduce * (range 1 15))))
