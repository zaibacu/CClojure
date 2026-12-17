(ns partial-arities
  "partial with 0 to 4 bound args, called with 0 to 5 more: every fixed
  arity, and the variadic ones")

(defn -main []
  (doseq [bound (range 5) more (range 6)]
    (let [p (apply partial list (range bound))
          args (map #(* 10 (inc %)) (range more))]
      (println bound more (apply p args))))
  (println ((partial +) 1 2) ((partial + 1)) ((partial str "a" "b") "c" "d" "e" "f" "g"))
  (println (map (partial * 2) [1 2 3]) (reduce (partial max 5) [1 9 3]))
  ;; the args of a variadic call: a lazy seq is fine
  (println (apply (partial + 1 2 3 4 5) (range 10))))
