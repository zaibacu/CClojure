(ns basics)

;; arithmetic & numbers
(println (+ 1 2) (- 10 3) (* 4 5) (/ 10 2) (/ 1 3) (/ 1.0 4))
(println (+) (*) (- 5) (+ 1 2 3 4 5) (* 1 2 3 4))
(println (quot 17 5) (rem 17 5) (mod -7 3) (rem -7 3) (mod 7 -3))
(println (inc 41) (dec 43) (max 1 9 3) (min 4 2 8) (abs -5))
(println (< 1 2 3) (< 1 3 2) (>= 3 3 1) (== 1 1.0) (= 1 1.0) (= 1 1))
(println 0.1 1.0 100.0 1e7 1.5e-5 123456.789 (/ 2.0 3) -0.5 3.14159)
(println (* 1.0 1/3) (+ 1/2 1/3) (* 3 1/2) 22/7)
(println (zero? 0) (pos? 3) (neg? -1) (even? 4) (odd? 4))
(println (double 3) (long 3.9) (int 7.2) (Math/sqrt 16) (Math/pow 2 10))
(println (bit-and 12 10) (bit-or 12 10) (bit-xor 12 10) (bit-shift-left 1 10) (bit-shift-right 1024 3))
(println 9223372036854775807 -9223372036854775808 4611686018427387904)
(println (+ 4611686018427387903 1) (- -4611686018427387904 1))
(println (try (+ 9223372036854775807 1) (catch ArithmeticException e (ex-message e))))
(println (try (/ 1 0) (catch ArithmeticException e (ex-message e))))

;; strings & chars
(println (str "a" 1 :k nil 'sym 2.5 \c) (str) (str nil))
(prn "quote\"d" \a \space \newline "tab\there")
(println (count "hello") (subs "hello world" 6) (subs "hello" 1 3))
(println (pr-str [1 "two" :three]) (print-str [1 "two"]))
(println (name :foo) (name 'bar) (namespace :a/b) (keyword "x") (keyword "ns" "y") (symbol "z"))

;; booleans / nil
(println (nil? nil) (some? 1) (not false) (true? true) (false? nil))
(println (if nil :yes :no) (if 0 :yes :no) (if "" :yes :no) (if false 1 2))
(println (and 1 2 3) (and 1 nil 3) (or nil false 7) (or nil false))
