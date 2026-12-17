(ns comp-arities
  "comp of 0 to 6 fns, the result called with 0 to 5 args: every fixed
  arity and the variadic ones, and the order the fns run in")

(defn tag [k] (fn [& xs] (conj (vec xs) k)))

(defn -main []
  (doseq [nf (range 7) more (range 6)]
    ;; the innermost takes any args; each fn adds its tag to what it gets
    (let [fs (map #(tag (keyword (str "f" %))) (range nf))
          c (apply comp fs)
          args (map #(* 10 (inc %)) (range more))]
      (println nf more (if (zero? nf) (if (= 1 more) (c (first args)) :identity) (apply c args)))))
  (println ((comp) 5) ((comp inc) 5) ((comp inc inc) 5) ((comp inc inc inc) 5) ((comp inc inc inc inc inc) 5))
  (println ((comp str inc) 1) ((comp - * +) 1 2 3 4 5) ((comp vector list hash-set str) 1 2 3 4 5 6))
  (println (map (comp inc (partial * 2) dec) [1 2 3]) (filter (comp odd? inc) (range 6)))
  ;; the args of a variadic call: a lazy seq is fine
  (println (apply (comp inc inc inc inc +) (range 10))))
