;; java.util.concurrent's helpers, java.util.Random, and Java classes a
;; program writes itself
(ns java-classes
  (:import [java.util Random]
           [java.util.concurrent CountDownLatch TimeUnit]
           [java.util.concurrent.atomic AtomicBoolean AtomicInteger AtomicLong AtomicReference]))

(defmacro show [& forms]
  `(do ~@(for [f forms] `(println '~f "=>" (try (pr-str ~f) (catch Exception e# (str (.getName (class e#)) ": " (ex-message e#))))))))

(defrecord Duration [n])

(defprotocol Kind (kind [x]))
(extend-protocol Kind CountDownLatch (kind [_] :latch) java.util.Random (kind [_] :random) Object (kind [_] :other))

(defn -main [& _]
  ;; latches
  (let [go (CountDownLatch. 1) done (java.util.concurrent.CountDownLatch. 8) sum (AtomicLong.)]
    (dotimes [i 8] (future (.await go) (dotimes [_ 1000] (.addAndGet sum i)) (.countDown done)))
    (show (.getCount done) (.await done 5 TimeUnit/MILLISECONDS) (.get sum) (.countDown go)
          (.await done 10 TimeUnit/SECONDS) (.await done) (.getCount done) (.countDown done) (.getCount done) (.get sum))
    (show (instance? CountDownLatch go) (instance? CountDownLatch sum) (instance? AtomicLong sum) (instance? AtomicInteger sum)
          (= (class go) CountDownLatch) (class sum) (CountDownLatch. -1)))
  (let [l (CountDownLatch. 1) t0 (System/nanoTime)]
    (println (.await l 30 TimeUnit/MILLISECONDS) (<= 29 (/ (- (System/nanoTime) t0) 1e6) 2000)))
  ;; units
  (show (str TimeUnit/SECONDS) (.toMillis TimeUnit/SECONDS 90) (.toSeconds TimeUnit/MILLISECONDS 1999) (.toSeconds TimeUnit/MILLISECONDS -1999)
        (.toNanos TimeUnit/DAYS 365000000) (.toNanos TimeUnit/DAYS -365000000) (.toDays TimeUnit/HOURS 49) (.toMinutes TimeUnit/HOURS 2)
        (.convert TimeUnit/MILLISECONDS 5 TimeUnit/MINUTES) (.toMicros TimeUnit/MICROSECONDS 7) (.toHours TimeUnit/DAYS 1)
        (= TimeUnit/SECONDS TimeUnit/SECONDS) (map str (sort [TimeUnit/DAYS TimeUnit/NANOSECONDS])) (.sleep TimeUnit/MILLISECONDS 1))
  ;; atomics
  (let [a (AtomicLong. 5) i (AtomicInteger. 2147483647) b (AtomicBoolean.) r (AtomicReference. :x)]
    (show (.incrementAndGet a) (.getAndIncrement a) (.decrementAndGet a) (.getAndDecrement a) (.getAndAdd a 10) (.addAndGet a -3) (.get a)
          (.compareAndSet a 12 100) (.compareAndSet a 12 200) (.getAndSet a 7) (str a) (.set a 9) (.longValue a) (.intValue a)
          (do (.set a Long/MAX_VALUE) (.incrementAndGet a)))
    (show (.incrementAndGet i) (.get i) (.getAndAdd i -1) (str i) (.compareAndSet i 2147483647 0) (.get i))
    (show (.get b) (.compareAndSet b false true) (.compareAndSet b false true) (.getAndSet b false) (str b))
    (show (.get r) (.compareAndSet r :x :y) (.compareAndSet r :x :z) (.getAndSet r [1]) (str r) (.set r nil) (.get r) (.get (AtomicReference.)))
    (show (.get {:a 1} :a) (.get [5 6] 1) (= a a) (count (set [a a i]))))
  ;; Random
  (doseq [seed [0 7 -1 42 Long/MIN_VALUE]]
    (let [r (Random. seed) bs (byte-array 11)]
      (println seed (.nextInt r) (.nextInt r 10) (.nextInt r 64) (.nextInt r 2147483647) (.nextInt r 1500000000) (.nextLong r) (.nextDouble r)
               (.nextBoolean r) (.nextGaussian r) (.nextGaussian r) (.nextGaussian r))
      (.nextBytes r bs)
      (println (vec bs) (double (.nextFloat r)))
      (.setSeed r 3)
      (println (.nextInt r) (repeatedly 5 #(.nextInt r 6)))))
  (show (.nextInt (Random. 1) 0) (instance? Random (Random.)) (class (Random. 1)))
  ;; a type of the program's goes before a Java class of its name
  (println (map kind [(CountDownLatch. 1) (Random.) (AtomicLong.)]))
  (println (:n (Duration. 5)) (instance? Duration (->Duration 1)))
  (let [side (atom [])]
    (println (.get (do (swap! side conj :target) {:a 1}) (do (swap! side conj :arg) :a)) @side)))
