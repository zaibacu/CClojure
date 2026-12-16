(ns java-util
  (:import (java.util ArrayList PriorityQueue)
           (java.util.concurrent LinkedBlockingQueue TimeUnit)
           (java.security MessageDigest SecureRandom)
           (javax.crypto Mac SecretKeyFactory)
           (javax.crypto.spec PBEKeySpec SecretKeySpec)))
(let [l (doto (ArrayList.) (.add 1) (.add 2))]
  (.add l 0 :z) (println (str l) (.size l) (.get l 1) (vec l) (.isEmpty l) (try (.get l 5) (catch Exception e (ex-message e)))))
(let [q (LinkedBlockingQueue.)]
  (.put q 1) (.offer q 2) (.put q 3)
  (println (.take q) (.size q) (.poll q) (.poll q 10 TimeUnit/MILLISECONDS) (.poll q 10 TimeUnit/MILLISECONDS))
  (dotimes [i 5] (.put q i))
  (let [b (doto (ArrayList.) (.add :first))] (println (.drainTo q b 3) (vec b) (vec (.toArray q))))
  (future (Thread/sleep 50) (.put q :late)) (println (.take q) (.take q) (.take q)))
(let [p (PriorityQueue. 16 (fn [a b] (compare (first a) (first b))))]
  (doseq [x [[3 :a] [1 :b] [3 :c] [2 :d] [1 :e] [5 :f] [3 :g] [0 :h] [2 :i] [1 :j]]] (.add p x))
  (println (str p))
  (println (loop [acc []] (if-let [x (.poll p)] (recur (conj acc x)) acc))))
(let [r (java.util.Random. 7) p (PriorityQueue.)]
  (dotimes [_ 200] (.add p (.nextInt r 50)))
  (dotimes [_ 50] (.poll p))
  (dotimes [_ 30] (.add p (.nextInt r 50)))
  (println (str p)))
(let [lk (java.util.concurrent.locks.ReentrantLock.) n (atom 0)]
  (.lock lk) (.lock lk) (.unlock lk) (.unlock lk)
  (let [fs (doall (for [_ (range 4)] (future (dotimes [_ 1000] (.lock lk) (try (swap! n inc) (finally (.unlock lk)))))))]
    (run! deref fs)) (println @n))
(let [w (java.util.WeakHashMap.) _ (.put w :a 1)] (println (.get w :a) (.get w :b)))
(let [p (doto (java.util.Properties.) (.setProperty "user" "u"))] (println (.getProperty p "user") (.getProperty p "x" "d")))
(defn hex [b] (apply str (map #(format "%02x" (bit-and % 0xff)) b)))
(let [m (MessageDigest/getInstance "SHA-256")]
  (.update m (.getBytes "ab" "UTF-8")) (.update m (byte 99))
  (println (hex (.digest m)) (hex (.digest m (.getBytes "abc" "UTF-8"))) (.getAlgorithm m)))
(println (hex (.digest (MessageDigest/getInstance "SHA-1") (.getBytes "" "UTF-8"))))
(println (MessageDigest/isEqual (.getBytes "a" "UTF-8") (.getBytes "a" "UTF-8")) (MessageDigest/isEqual (.getBytes "a" "UTF-8") (.getBytes "b" "UTF-8")))
(println (try (MessageDigest/getInstance "NOPE") (catch Exception e (ex-message e))))
(let [m (Mac/getInstance "HmacSHA256")]
  (.init m (SecretKeySpec. (.getBytes "key" "UTF-8") "HmacSHA256"))
  (println (hex (.doFinal m (.getBytes "msg" "UTF-8"))))
  (.update m (.getBytes "ms" "UTF-8")) (println (hex (.doFinal m (.getBytes "g" "UTF-8")))))
(let [k (.generateSecret (SecretKeyFactory/getInstance "PBKDF2WithHmacSHA256")
                         (PBEKeySpec. (.toCharArray "pencil") (.getBytes "saltsalt" "UTF-8") (int 4096) 256))]
  (println (hex (.getEncoded k))))
(let [[q r] (.divideAndRemainder (biginteger 1234567890123) (biginteger 1000000000))] (println q r (class q)))
(let [[q r] (.divideAndRemainder (biginteger -7) (biginteger 2))] (println q r))
(let [r (SecureRandom.) b (byte-array 16)]
  (.nextBytes r b)
  (println (= 16 (alength b)) (every? (fn [_] (< -1 (.nextLong r 10) 10)) (range 1000)) (<= 0 (.nextInt r 5) 4)
           (<= 0.0 (.nextDouble r) 1.0) (pos? (inc (.nextLong r Long/MAX_VALUE)))))
(let [t (Thread/startVirtualThread (fn [] (println "in thread")))] (.join t) (println (.isDaemon t)))
(let [tl (ThreadLocal/withInitial (reify java.util.function.Supplier (get [_] (atom 0))))
      mine (.get tl)]
  (swap! mine inc)
  (println @(.get tl) (identical? mine (.get tl)) @(deref (future (.get tl))))
  (let [plain (ThreadLocal.)] (println (.get plain)) (.set plain :x) (println (.get plain)) (.remove plain) (println (.get plain))))
(println (.toBigIntegerExact 12.000M) (try (.toBigIntegerExact 1.5M) (catch ArithmeticException e (ex-message e)))
         (.longValueExact 7M) (try (.longValueExact (biginteger 99999999999999999999)) (catch ArithmeticException e (ex-message e))))
(println (.getSimpleName (class "x")) (.getSimpleName (class (java.util.ArrayList.))))
(let [d (str (java.nio.file.Files/createTempDirectory "jutil" (make-array java.nio.file.attribute.FileAttribute 0)))
      a (java.io.File. d "a") b (java.io.File. d "b")]
  (spit a "one") (spit b "two")
  (println (try (java.nio.file.Files/move (.toPath a) (.toPath b) (into-array java.nio.file.CopyOption []))
                (catch Exception e (last (.split (str (type e)) "\\.")))))
  (java.nio.file.Files/move (.toPath a) (.toPath b) (into-array java.nio.file.CopyOption [java.nio.file.StandardCopyOption/ATOMIC_MOVE]))
  (println (slurp b) (.exists a)))
