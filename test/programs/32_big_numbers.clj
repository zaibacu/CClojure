;; BigInt, BigInteger, BigDecimal and exact ratios of any size
(ns big-numbers
  (:require [clojure.edn :as edn])
  (:import [java.math BigDecimal BigInteger MathContext RoundingMode]))

(defn show [f & args]
  (try (pr-str (apply f args))
       (catch Throwable e (str (last (re-seq #"\w+" (str (class e)))) ": " (.getMessage e)))))
(defn kind [x] (re-find #"\w+$" (str (class x))))
(defmacro t [& forms] `(do ~@(for [f forms] `(println '~f "=>" (show (fn [] ~f))))))

;; literals, printing, classes
(t 1N -5N 12345678901234567890 -12345678901234567890N 0x1N 0xffffffffffffffffff 1M -1.50M 1.5e3M 1e-10M 0.000001M 0.0000001M 1E+5M 0.00M 0e10M
   (str 1N) (str 1.5M) (str [1N 1.5M]) (class 1N) (class 1.5M) (class (biginteger 5)) (biginteger 5) (class 9223372036854775808)
   (with-out-str (println 1N 2.50M (biginteger 3))) (hash-map 1N 2M) '(1N 2M) #{1N} {:a 1.0M})

;; what makes what
(def samples [3 3N (biginteger 3) 7/2 3.5M 2.5])
(doseq [a samples b samples]
  (println a b (mapv (fn [f] (let [r (f a b)] (str (pr-str r) " " (kind r)))) [+ - *]))
  (println "  " (mapv (fn [f] (show (fn [] (let [r (f a b)] [r (kind r)])))) [/ quot rem mod max min]))
  (println "  " (mapv (fn [f] (f a b)) [= == < <= > >= compare])))
(t (+ 1/2 1/2) (* 2 1/2) (/ 4 2) (/ 4N 2) (/ 4N 6) (/ 1N -2) (- 1/2 1/2) (+ 1/3 1M) (+ 1/4 1M) (/ 1M 3) (/ 1M 8) (/ 10M 4) (/ 1 8M) (/ 0M 5.000M) (/ 1M 0) (/ 1 0N) (/ 0M 0M)
   (rem 10M 0) (quot 1N 0) (mod 5N 0) (+ 1.10M 2.205M) (* 1.10M 2.0M) (- 1.5M) (- 5N) (- 7/2) (inc 1.5M) (dec 1N) (inc 1/2) (abs -5N) (abs -1.50M) (abs -7/2)
   (quot -7.5M 2) (rem -7.5M 2) (mod -7.5M 2) (mod -7N 3) (rem -7N 3) (quot -7N 3) (mod 7N -3) (quot 100M 7.00M) (quot 1.23E+5M 1E+2M) (quot 1M 10M) (rem 1M 0.3M) (quot 0M 1.00M))

;; overflow: the quoted operators go on
(t (+ Long/MAX_VALUE 1) (+' Long/MAX_VALUE 1) (inc' Long/MAX_VALUE) (inc Long/MAX_VALUE) (dec' Long/MIN_VALUE) (dec Long/MIN_VALUE) (-' Long/MIN_VALUE) (- Long/MIN_VALUE) (-' Long/MIN_VALUE 1)
   (*' Long/MAX_VALUE Long/MAX_VALUE) (* Long/MAX_VALUE 2) (+' 1 2) (class (+' 1 2)) (*' 1 2 3) (+ Long/MAX_VALUE 1N) (- (+' Long/MAX_VALUE 1) 1) (reduce *' (range 1 30)) (apply +' (repeat 3 Long/MAX_VALUE))
   (unchecked-add Long/MAX_VALUE 1) (unchecked-multiply 1N 2))

;; predicates and casts
(doseq [x [5 5N (biginteger 5) 1/2 1.5M 2M 1.5 0N 0M 0.00M -3N -1.5M (*' 4 Long/MAX_VALUE)]]
  (println (pr-str x) (mapv #(% x) [number? integer? int? rational? ratio? decimal? float? double? zero? pos? neg?])
           (show even? x) (show long x) (show int x) (show double x) (show bigint x) (show biginteger x) (show bigdec x) (show rationalize x) (show unchecked-long x) (show byte x)))
(t (long 99999999999999999999N) (long 9007199254740993M) (unchecked-long 99999999999999999999N) (unchecked-int 99999999999999999999N) (double 99999999999999999999N) (double 0.1M) (double 1e400M) (float 1.5M)
   (bigint "123") (bigint "12a") (bigint "") (bigint 1.9) (bigint 1e30) (bigint 7/2) (bigint -1.9M) (biginteger "-77") (biginteger 1e20)
   (bigdec 0.1) (bigdec 1e30) (bigdec "1.50") (bigdec 1/8) (bigdec 1/3) (bigdec 10N) (bigdec 3) (bigdec "x") (bigdec ##NaN)
   (rationalize 1.5) (rationalize 2.0) (rationalize 1.25M) (rationalize 3M) (rationalize 1e25) (numerator 6/4) (class (numerator 1/2)) (denominator 6/4)
   (double 1/3) (double 100000000000000000000000/3) (/ 1 3N) (+ 1/3 100000000000000000000) (* 123456789012345678901234567890/7 7) (< 1/3 33333333333333333333/99999999999999999998)
   (bit-and 5N 1) (bit-and 1.5M 1) (nth [1 2 3] 1N) (get [1 2 3] 1N) ([1 2 3] 2N) (get {1 :a} 1N) (contains? #{1N} 1) (get {1.0M :a} 1.00M) (contains? [1 2] 1N) (assoc [1 2] 1N 5))

;; equality, hashing, order
(t (= 1 1N) (= 1N 1.0M) (== 1N 1.0M 1.0 1) (= 1.0M 1.00M) (= 1.5 1.5M) (= 1N (biginteger 1)) (= (hash 1) (hash 1N)) (= (hash 1.0M) (hash 1.00M)) (= (hash 100M) (hash 1E+2M)) (= 123456789012345678901N 123456789012345678901N)
   (distinct [1 1N 1.0M 1.00M 1.0]) (sort [3N 1 2.5M 1/2 2.25 (biginteger 2)]) (compare 1N 2) (compare 2.50M 2.5M) (sort-by - [1N 3M 2])
   (case 5N 5 :five :no) (case 1.5M 1.5M :yes :no) (min 1 1N) (max 1 1N) (min 1.0M 1.00M) (max 3N 2.5) (frequencies [1 1N 1M 1.0M]) (range 1N 4N) (range 0 2M 0.5M) (reduce + [0.1M 0.2M 0.3M]) (apply max [1N 5M 3/2])
   (instance? Number 1N) (instance? clojure.lang.BigInt 1N) (instance? java.math.BigInteger 1N) (instance? BigDecimal 1M) (instance? BigInteger (biginteger 1)) (instance? Long 1N) (instance? Long 1))

;; with-precision
(t (with-precision 5 (/ 1M 3)) (with-precision 5 (/ 2M 3)) (with-precision 5 :rounding DOWN (/ 2M 3)) (with-precision 2 (+ 1.25M 1)) (with-precision 2 :rounding HALF_EVEN (* 1.25M 1)) (with-precision 10 (/ 1M 8)) (with-precision 3 (/ 100M 1)) (with-precision 3 (/ 99999M 1))
   (with-precision 3 (+ 0M 1.23456M)) (with-precision 10 (+ 0.00000M 1.2M)) (with-precision 3 (- 1.23456M)) (with-precision 4 (inc 1.23456M)) (with-precision 3 (quot 100000M 3)) (with-precision 10 (quot 100000M 3)) (with-precision 10 (rem 100000M 3)) (with-precision 3 :rounding UNNECESSARY (/ 1M 3)) (/ 1M 3))

;; BigDecimal's own methods
(doseq [s ["1" "-1.50" "+3" "1e3" "1E-3" "1.e2" ".5" "5." "." "" "-" "e5" "1e" "1e+" "1.2.3" "1x" " 1" "1 " "0" "-0.00" "0e5" "00012.50" "1e99999999999" "123456789012345678901234567890.123456789" "NaN" "1_0" "--1" "1e2e3" "١.٥"]]
  (println (pr-str s) (show #(BigDecimal. s)) (show #(.toPlainString (BigDecimal. s))) (show #(let [d (BigDecimal. s)] [(.scale d) (.precision d) (.signum d) (.unscaledValue d) (.stripTrailingZeros d)]))))
(def modes [RoundingMode/UP RoundingMode/DOWN RoundingMode/CEILING RoundingMode/FLOOR RoundingMode/HALF_UP RoundingMode/HALF_DOWN RoundingMode/HALF_EVEN RoundingMode/UNNECESSARY])
(doseq [d [5.5M 2.5M 1.6M 1.1M 1.0M -1.0M -1.1M -1.6M -2.5M -5.5M 9.99M]]
  (println d (mapv (fn [m] (show #(.setScale d 0 m))) modes) (.setScale d 3 RoundingMode/UNNECESSARY) (show #(.setScale d 1)) (show #(.setScale d -1 RoundingMode/HALF_UP))))
(t (.movePointLeft 123456M 2) (.movePointLeft 1E+5M 2) (.movePointRight 1.5M 3) (.movePointLeft 5M 8) (.scaleByPowerOfTen 5M 8) (.add 1.5M 2.25M) (.subtract 1.5M 2.25M) (.multiply 1.5M 2.25M) (.divide 1M 8M) (.divide 1M 3M)
   (.divide 1M 3M 5 RoundingMode/HALF_UP) (.divide 2.00M 3M RoundingMode/HALF_UP) (.divide 1M 3M (MathContext. 4)) (.remainder 7.5M 2M) (.negate 1.5M) (.pow 1.5M 10) (.pow 2M -1) (.toBigInteger -12.9M) (.round 123.456M (MathContext. 4 RoundingMode/DOWN)) (.round 9.999M (MathContext. 2))
   (.compareTo 1.0M 1.00M) (.longValue 12.7M) (.intValue 12.7M) (.doubleValue 12.7M) (.abs -1.5M) (.toString 1.50M) (.stripTrailingZeros 1200M) (.stripTrailingZeros 0.000M) (BigDecimal. 0.1) (BigDecimal. 3.0) (BigDecimal. (biginteger 12345) 2) (BigDecimal/valueOf 12345 2) (BigDecimal/valueOf 1.10) (BigDecimal/valueOf 5)
   BigDecimal/ONE BigDecimal/ZERO BigDecimal/TEN (.divideToIntegralValue 7.5M 2M) (double 12345678901234567890.12345M) (double 4.9e-324M) (double 2.2250738585072011e-308M) (float 0.1M))

;; BigInteger's
(doseq [s ["0" "-0" "+5" "007" "" "-" "+-1" "1-2" "12a" "1234567890123x" " 1" "123456789012345678901234567890" "-123456789012345678901234567890"]]
  (println (pr-str s) (show #(BigInteger. s)) (show #(vec (.toByteArray (BigInteger. s))))))
(def a (biginteger 123456789012345678901234567890N))
(def b (biginteger 987654321098765432109N))
(t (.add a b) (.subtract b a) (.multiply a b) (.divide a b) (.remainder a b) (.mod (.negate a) b) (.gcd a b) (.pow b 5) (.negate a) (.signum (.negate a)) (.bitLength a) (.bitLength (.negate (BigInteger. "256"))) (.bitCount a)
   (.shiftLeft a 70) (.shiftRight a 70) (.shiftRight (.negate a) 70) (.shiftLeft a -3) (.testBit a 3) (.and a b) (.or a (.negate b)) (.xor (.negate a) b) (.not a) (.modPow a b (biginteger 1000007)) (.modInverse (biginteger 3) (biginteger 11)) (.modInverse (biginteger 2) (biginteger 4))
   (.toString a 16) (.toString (.negate a) 36) (.toString a 2) (BigInteger. "-ff" 16) (BigInteger. "zz" 36) (BigInteger. "12" 2) (BigInteger. (byte-array [1 0])) (BigInteger. (byte-array [-1])) (BigInteger. (byte-array [-128 0 0 0 0 0 0 0 0])) (BigInteger. (byte-array 0)) (BigInteger. 1 (byte-array [-1 -1]))
   (.longValue a) (.intValue a) (.compareTo a b) (.divide a (biginteger 0)) (.mod a (biginteger -5)) (.pow a -1) BigInteger/ONE BigInteger/TEN BigInteger/ZERO (BigInteger/valueOf 7) (.abs (.negate a)) (class (.add a b)) (class (+ a b)))

;; format
(t (format "%d|%30d|%,d|%+d|%(d|%030d" a a a a (.negate a) a) (format "%x %X %o" a a a) (format "%x" (.negate a)) (format "%d" 5N) (format "%s %s" 5N 1.50M) (format "%.2f|%f|%10.1f|%,.3f|%.0f" 1.005M 1.5M -2.25M 1234567.8915M 2.5M)
   (format "%e %.2e %g %.3g" 12345.678M 0.00012345M 0.00012345M 123456M) (format "%.20f" 1.1M) (format "%.2f" 1N) (format "%d" 1.5M) (format "%.1f" 99999999999999999999999.95M) (format "%f" 0M) (format "%(.1f" -1.5M) (format "%08.2f" -1.5M))

;; large
(defn fact [n] (reduce *' (range 1 (inc n))))
(println (fact 100) (count (str (fact 1000))) (= (fact 300) (reduce *' (reverse (range 1 301)))))
(let [x (fact 900) y (fact 450) q (quot x y) r (rem (inc x) y)] (println (= x (* q y)) r (= x (BigInteger. (str x))) (hash-set (mod (fact 50) 1000003) (mod (- (fact 50)) 1000003))))
(println (reduce + (map #(/ 1 %) (range 1 60))))
(println (with-precision 60 (/ (bigdec (fact 60)) (bigdec (fact 58)))) (with-precision 50 (reduce + (map #(/ 1M (bigdec (fact %))) (range 40)))))
(println (loop [a 0N b 1N i 0] (if (= i 500) a (recur b (+ a b) (inc i)))))
(let [p (.pow (biginteger 7) 5000) q (.pow (biginteger 11) 3000) m (.multiply p q)]
  (println (= p (.divide m q)) (zero? (.remainder m q)) (= (.pow (.add p q) 2) (.add (.add (.pow p 2) (.pow q 2)) (.shiftLeft m 1))) (.bitLength m) (count (str m)) (= m (BigInteger. (str m)))))
;; divisions, checked against what they must give back
(println (every? true? (for [i (range 200)] (let [x (- (*' (fact (+ 20 (mod (* i 7) 90))) (inc i)) i) y (*' (if (odd? i) -1 1) (inc (fact (+ 10 (mod (* i 13) 60))))) q (quot x y) r (rem x y)] (and (= x (+ (* q y) r)) (< (abs r) (abs y)))))))

;; the reader, and dispatch on the classes
(doseq [s ["1N" "-0N" "99999999999999999999" "-9223372036854775808" "-9223372036854775809" "0x1fN" "0xffffffffffffffffffff" "017N" "0777777777777777777777777" "36rZZZZZZZZZZZZZZZZZZZZ" "1.50M" "1M" "1e3M" "-1.5e-3M" "1.M" "1.5N" "1/3" "4/2" "100000000000000000000/3" "1/0" "08N" "1MM" "[1N 2M]"]]
  (println s (show edn/read-string s) (show (fn [] (class (edn/read-string s))))))
(defprotocol Kind (kind-of [x]))
(extend-protocol Kind Number (kind-of [_] :number) BigDecimal (kind-of [_] :decimal) clojure.lang.BigInt (kind-of [_] :bigint) java.math.BigInteger (kind-of [_] :biginteger))
(println (map kind-of [1 1N (biginteger 1) 1M 1/2 1.5]))
(defmulti by-class class)
(defmethod by-class BigDecimal [_] :decimal)
(defmethod by-class clojure.lang.BigInt [_] :bigint)
(defmethod by-class :default [_] :other)
(println (map by-class [1M 1N 1]))
