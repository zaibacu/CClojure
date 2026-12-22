;; test: native only
;; test: not with --debug
;; test: not with --sanitize
(ns tail-calls
  "Calls in tail position are jumps: recursion through them, 10 million
  deep, runs in constant stack. On the JVM it overflows: the JVM's output
  matches at TAIL_DEPTH=1000000 with -Xss1g, and the expected output follows
  from it. A debug build keeps every frame, for its stack traces, and an
  AddressSanitizer build has frames that cannot be jumped over.")

(def deep (if-let [d (System/getenv "TAIL_DEPTH")] (Long/parseLong d) 10000000))

(defn count-down [n acc] (if (zero? n) acc (count-down (dec n) (+ acc n))))
(declare odd2?)
(defn even2? [n] (if (zero? n) true (odd2? (dec n))))
(defn odd2? [n] (if (zero? n) false (even2? (dec n))))
(defn typed [^long n ^long acc] (if (zero? n) acc (typed (dec n) (+ acc 2))))
;; a vector in the frame (escape analysis), dead at the call
(defn frame-vec [n acc] (let [v [n 1]] (if (zero? n) acc (frame-vec (dec n) (+ acc (nth v 1))))))
(defn multi ([n] (multi n 0)) ([n acc] (if (zero? n) acc (multi (dec n) (inc acc)))))
(defn variadic [n & more] (if (zero? n) (vec more) (variadic (dec n) n :x)))
(defn by-cond [n] (cond (neg? n) :neg (zero? n) :done :else (by-cond (dec n))))
(defn by-case [n] (case (long (mod n 3)) 0 (if (zero? n) :done (by-case (dec n))) (by-case (dec n))))
(defn by-or [n] (or (and (zero? n) :done) (by-or (dec n))))
(defn by-apply [n acc] (if (zero? n) acc (apply by-apply (dec n) [(+ acc 3)])))
(defn many-args [a b c d e f g h i j] (if (zero? a) [b c d e f g h i j] (many-args (dec a) c d e f g h i j b)))
(defn with-letfn [n]
  (letfn [(ev [n] (if (zero? n) :even (od (dec n))))
          (od [n] (if (zero? n) :odd (ev (dec n))))]
    (ev n)))
(defn closure [n] (let [f (fn self [k acc] (if (zero? k) acc (self (dec k) (+ acc 2))))] (f n 0)))
;; through a var, and between fns defined apart: whatever is called is jumped to
(declare pong)
(defn through-var [n] (if (zero? n) :done (#'through-var (dec n))))
(defn ping [n] (if (zero? n) :ping (pong (dec n))))
(defn pong [n] (if (zero? n) :pong (ping (dec n))))
;; versions called directly, their results unboxed: entered from generic code,
;; with longs, by local functions, and one with a value in its frame
(defn all-pos? [xs] (if (seq xs) (if (pos? (first xs)) (all-pos? (rest xs)) false) true))
(defn steps [n] (let [v [n 1]] (if (zero? n) 0 (steps (- (long n) (long (nth v 1)))))))
(declare tock)
(defn tick [n] (if (zero? n) 1 (tock (dec n))))
(defn tock [n] (if (zero? n) 2 (let [v [n]] (tick (- (long n) (count v))))))
;; a vector made on the heap from an array in the frame; a try before the call
(defn conjs [n acc] (if (zero? n) (count acc) (conjs (dec n) (assoc acc 0 [n 1]))))
(defn tries [n acc] (let [x (try (inc acc) (catch Exception _ 0))] (if (zero? n) x (tries (dec n) x))))
(defn local-bools [n]
  (letfn [(ev [n] (if (zero? n) true (od (dec n))))
          (od [n] (if (zero? n) false (ev (dec n))))]
    [(ev n) (ev (count (range 11))) (if (od (long n)) 1 2)]))
;; the result as without tail calls: a lazy seq's head is not held either
(defn sum-seq [s acc] (if (seq s) (sum-seq (rest s) (+ acc (first s))) acc))

(defn -main []
  (println "count-down" (count-down deep 0))
  (println "even2?" (even2? deep) (even2? (inc deep)))
  (println "typed" (typed deep 0))
  (println "frame-vec" (frame-vec deep 0))
  (println "multi" (multi deep))
  (println "variadic" (variadic deep))
  (println "cond" (by-cond deep) "case" (by-case deep) "or" (by-or deep))
  (println "apply" (by-apply deep 0))
  (println "many-args" (many-args deep 1 2 3 4 5 6 7 8 9))
  (println "letfn" (with-letfn deep) (with-letfn (inc deep)))
  (println "closure" (closure deep))
  (println "var" (through-var deep))
  (println "ping-pong" (ping deep) (ping (inc deep)))
  (println "lazy seq" (sum-seq (range deep) 0))
  (println "unboxed" (all-pos? (range 1 deep)) (steps deep) (tick deep) (tick (long deep)) (local-bools deep))
  (println "pinned" (conjs deep [0]) (tries deep 0) (if (= 1 (conjs (count [1 2]) [0])) :one :other)))
