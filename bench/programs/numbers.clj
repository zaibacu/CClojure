(ns numbers
  "Arithmetic: generic and typed longs and doubles, specialized calls,
  BigInt, ratios.")

(defn fib [n] (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))

(defn dist [x1 y1 x2 y2]
  (let [dx (- x2 x1) dy (- y2 y1)] (Math/sqrt (+ (* dx dx) (* dy dy)))))

(defn walk [n]
  (loop [i 0 acc 0.0]
    (if (< i n) (recur (inc i) (+ acc (dist 0.5 1.5 (* i 0.001) 2.0))) acc)))

(defn mandel [^double cr ^double ci]
  (loop [zr 0.0 zi 0.0 k 0]
    (if (and (< k 100) (< (+ (* zr zr) (* zi zi)) 4.0))
      (recur (+ (- (* zr zr) (* zi zi)) cr) (+ (* 2.0 zr zi) ci) (inc k))
      k)))

(defn mandel-sum [n]
  (loop [y 0 s 0]
    (if (< y n)
      (recur (inc y)
             (loop [x 0 s s]
               (if (< x n)
                 (recur (inc x) (+ s (mandel (- (* 3.0 (/ x (double n))) 2.0) (- (* 2.0 (/ y (double n))) 1.0))))
                 s)))
      s)))

(defn collatz [n]
  (loop [i 1 best 0]
    (if (< i n)
      (recur (inc i) (max best (loop [x i c 0] (if (= x 1) c (recur (if (even? x) (quot x 2) (+ (* 3 x) 1)) (inc c))))))
      best)))

(defn generic-sum
  "Arithmetic on values the compiler cannot type: boxed, through a vector"
  [xs]
  (reduce (fn [acc x] (+ acc (* x x) (quot x 3))) 0 xs))

(defn benchmarks []
  (let [xs (vec (range 200000))]
    [["fib 25" #(fib 25)]
     ["double loop calling a defn, 500k" #(walk 500000)]
     ["mandelbrot 150x150" #(mandel-sum 150)]
     ["collatz below 100k" #(collatz 100000)]
     ["generic arithmetic over a vector, 200k" #(generic-sum xs)]
     ["BigInt factorial 800" #(count (str (reduce *' (range 1 800))))]
     ["ratio sum 1/1 .. 1/2000" #(let [r (reduce + (map / (repeat 1) (range 1 2000)))] (count (str r)))]]))
