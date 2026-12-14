;; StringBuilder, Object.wait/notify, the exception hierarchy, str of
;; collections, object-array of a seq, Java's double printing.

(let [sb (StringBuilder.)]
  (.append sb "héllo")
  (.append sb \space)
  (.append sb 42)
  (.append sb [1 "x" \c])
  (.append sb 2.5)
  (println (str sb) (.length sb) (count sb) (instance? StringBuilder sb) (instance? StringBuilder "s"))
  (.setLength sb 5)
  (println (.toString sb) (.length sb))
  (println (str (StringBuilder. "init") (StringBuilder. 64))))

(def lock (Object.))
(def box (atom []))
(def consumer
  (future
    (loop [got []]
      (if (= 50 (count got))
        (reduce + got)
        (let [x (locking lock
                  (while (empty? @box) (.wait lock))
                  (let [x (first @box)] (swap! box subvec 1) x))]
          (recur (conj got x)))))))
(dotimes [i 50]
  (locking lock
    (locking lock
      (swap! box conj i)
      (.notifyAll lock))))
(println "sum" @consumer)
(println "timed wait" (let [t0 (System/currentTimeMillis)]
                        (locking lock (.wait lock 30))
                        (>= (- (System/currentTimeMillis) t0) 25)))
(println (try (.notify lock) (catch IllegalMonitorStateException _ "not the owner")))

(defn kind [f]
  (try (f) :none
       (catch NumberFormatException _ :number-format)
       (catch IllegalArgumentException _ :illegal-argument)
       (catch java.io.FileNotFoundException _ :file-not-found)
       (catch java.io.IOException _ :io)
       (catch StackOverflowError _ :stack-overflow)
       (catch Error _ :error)
       (catch RuntimeException _ :runtime)
       (catch Exception _ :exception)))
(println (map kind [#(Long/parseLong "x")
                    #(throw (IllegalArgumentException. "a"))
                    #(throw (java.io.FileNotFoundException. "f"))
                    #(throw (java.io.EOFException. "e"))
                    #(throw (java.net.ConnectException. "c"))
                    #(throw (AssertionError. "x"))
                    #(throw (ex-info "i" {}))
                    #(throw (java.util.concurrent.TimeoutException. "t"))
                    #(nth "abc" 9)
                    (constantly 1)]))
(let [e (Exception. "outer" (RuntimeException. "inner"))]
  (println (ex-message e) (ex-message (ex-cause e))))
(println (try (nth "abc" 5) (catch StringIndexOutOfBoundsException e (ex-message e))))

(println (str [1 "x" \c]) (str {:a "b"}) (str '("a")) (str #{"s"}) (str [##Inf 1.0]) (str ##Inf)
         (str \c "s" 1.5 nil :k) (str #"a+b"))
(println (vec (object-array [1 2 3])) (alength (object-array (range 4))) (alength (object-array 2)))
(println 4.9E-324 Double/MIN_VALUE 1.0E-323 0.1 1.0E22 1.0E23 123456.789)

(def q (into clojure.lang.PersistentQueue/EMPTY [1 2 3]))
(println (peek q) (seq (pop q)) (count q) (= q [1 2 3]) (seq (pop (pop (pop q))))
         (peek (pop (conj (pop q) 9))) (vec (conj (pop (pop (pop (pop q)))) :a)) (empty? (empty q))
         (counted? q) (sequential? q) (reduce + q) (map inc q) (= (hash q) (hash [1 2 3])))
(println (loop [q (conj clojure.lang.PersistentQueue/EMPTY 0) out []]
           (if (empty? q) out
               (let [x (peek q)] (recur (cond-> (pop q) (< x 20) (conj (+ x 3) (+ x 7))) (conj out x))))))
(shutdown-agents)
