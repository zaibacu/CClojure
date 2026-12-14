(ns hello)

(defn fib [n]
  (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))

(defn greet [name] (str "Hello, " name "!"))

(println (greet "world"))
(println "fib 20 =" (fib 20))
(println (map inc [1 2 3]))
(prn {:a 1 :b [1 2 "x"]} 1.5 \c "str")
