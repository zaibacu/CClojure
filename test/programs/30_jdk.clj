;; The JDK's statics in runtime/jdk.c, wrapping arithmetic, case beyond ASCII,
;; and instance? by the JVM's classes and interfaces.
(require '[clojure.string :as str])

(defmacro show [& forms]
  `(do ~@(for [f forms]
           `(println '~f (try (pr-str ~f) (catch Throwable e# (ex-message e#)))))))

(show (Math/toRadians 90.0) (Math/ulp 1.0) (Math/nextDown 1.0) (Math/nextUp 0.0) (Math/hypot 3.0 4.0)
      (Math/scalb 1.5 (int 3)) (Math/getExponent 1024.5) (Math/getExponent 0.0)
      (Math/round 0.49999999999999994) (Math/round -2.5) (Math/round ##NaN) (Math/round 1e300)
      (Math/signum -0.0) (Math/signum ##NaN) (StrictMath/log 0.3) (StrictMath/log 1e-310)
      (Double/doubleToLongBits 1.5) (Double/longBitsToDouble 4609434218613702656)
      (Float/floatToIntBits (float 1.5)) (Double/isInfinite ##Inf))
(show (Long/numberOfLeadingZeros 1) (Integer/numberOfLeadingZeros 1) (Long/numberOfTrailingZeros 8)
      (Long/bitCount -1) (Long/toHexString -1) (Integer/toHexString -1) (Long/toBinaryString 10)
      (Long/parseLong "ff" 16) (Long/parseLong "9223372036854775808") (Long/parseLong "zz" 16)
      (Character/digit \f 16) (Character/digit \g 16) (Character/getType \a))
(show (parse-double "NaN") (parse-double "-Infinity") (parse-double "NaNx") (parse-double "1e3"))

;; unchecked-*: around at 64 and at 32 bits
(show (unchecked-add Long/MAX_VALUE 1) (reduce unchecked-add [Long/MAX_VALUE 1]) (unchecked-subtract Long/MIN_VALUE 1)
      (unchecked-multiply 25214903917 25214903917) (unchecked-inc Long/MAX_VALUE) (unchecked-dec Long/MIN_VALUE)
      (unchecked-negate Long/MIN_VALUE) (unchecked-inc 4611686018427387903) (unchecked-add 1.5 1)
      (unchecked-add-int 2147483647 1) (unchecked-multiply-int 65536 65537) (unchecked-negate-int -2147483648))

(doseq [s ["ÀBC straße ŉ ﬁ" "ΑΣ ΣΑΣ ΑΣ. Σ" "İstanbul" "éCOLE" "ßeta" "" "ЖУК жук"]]
  (prn (str/upper-case s) (str/lower-case s) (str/capitalize s)))

;; x in the order of the classes
(deftype Bag [] java.util.Set)
(defrecord R [a])
(doseq [x [{} (sorted-map) (R. 1) #{} (sorted-set) (Bag.) [1] '(1) (map inc [1]) "s" :k 's 1 1.5 inc nil (atom 1)
           clojure.lang.PersistentQueue/EMPTY (Exception. "x")]]
  (println (map #(if % 1 0)
                [(instance? java.util.Map x) (instance? java.util.Set x) (instance? java.util.Collection x)
                 (instance? java.util.List x) (instance? Iterable x) (instance? clojure.lang.IObj x)
                 (instance? clojure.lang.Counted x) (instance? Object x) (instance? Comparable x)
                 (instance? java.util.Comparator x) (instance? clojure.lang.IDeref x) (instance? clojure.lang.Indexed x)
                 (instance? Throwable x) (instance? Runnable x) (instance? clojure.lang.Reversible x)
                 (instance? clojure.lang.PersistentArrayMap x) (instance? clojure.lang.MapEquivalence x)])))

;; an iterator of one's own; a reify with metadata
(defn countdown [n]
  (let [left (atom n)]
    (reify java.util.Iterator
      (hasNext [_] (pos? @left))
      (next [_] (let [x @left] (swap! left dec) x)))))
(println (iterator-seq (countdown 3)) (iterator-seq (countdown 0)))
(println (:k (meta ^{:k 1} (reify clojure.lang.Counted (count [_] 2)))))
