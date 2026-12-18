;; instance? on classes and .get on JDK classes, over values of many classes
;; in turn: an answer kept for one class must not be given for another
(import '[java.util.concurrent.atomic AtomicLong AtomicInteger AtomicBoolean AtomicReference]
        '[java.util ArrayList HashMap])
(defrecord Point [x y])
(deftype Plain [a])
(def values [1 1.5 "s" :k 'sym [1 2] '(1 2) {:a 1} #{1} (->Point 1 2) (Plain. 1) nil
             (AtomicBoolean. true) (AtomicReference. :r)
             (ex-info "x" {}) (IllegalStateException. "y") (lazy-seq [1]) (range 3) (byte-array 2) (object-array 1)
             (atom 1) (fn [] 1) \c 10N 1/2])
(def classes '[java.lang.Number java.lang.Long java.lang.String clojure.lang.IPersistentMap java.util.Map
               java.util.List java.util.Collection clojure.lang.IFn clojure.lang.IRecord java.lang.Object
               java.util.concurrent.atomic.AtomicLong java.util.concurrent.atomic.AtomicReference
               java.lang.Exception java.lang.RuntimeException clojure.lang.ExceptionInfo java.lang.Iterable
               clojure.lang.Sequential clojure.lang.ISeq java.util.Map$Entry clojure.lang.IDeref])
(def checks
  {'java.lang.Number #(instance? java.lang.Number %) 'java.lang.Long #(instance? java.lang.Long %)
   'java.lang.String #(instance? java.lang.String %) 'clojure.lang.IPersistentMap #(instance? clojure.lang.IPersistentMap %)
   'java.util.Map #(instance? java.util.Map %) 'java.util.List #(instance? java.util.List %)
   'java.util.Collection #(instance? java.util.Collection %) 'clojure.lang.IFn #(instance? clojure.lang.IFn %)
   'clojure.lang.IRecord #(instance? clojure.lang.IRecord %) 'java.lang.Object #(instance? java.lang.Object %)
   'java.util.concurrent.atomic.AtomicLong #(instance? AtomicLong %) 'java.util.concurrent.atomic.AtomicReference #(instance? AtomicReference %)
   'java.lang.Exception #(instance? Exception %) 'java.lang.RuntimeException #(instance? RuntimeException %)
   'clojure.lang.ExceptionInfo #(instance? clojure.lang.ExceptionInfo %) 'java.lang.Iterable #(instance? Iterable %)
   'clojure.lang.Sequential #(instance? clojure.lang.Sequential %) 'clojure.lang.ISeq #(instance? clojure.lang.ISeq %)
   'java.util.Map$Entry #(instance? java.util.Map$Entry %) 'clojure.lang.IDeref #(instance? clojure.lang.IDeref %)})
;; twice over, each class against every value in turn
(dotimes [round 2]
  (doseq [c classes]
    (println c (apply str (map #(if ((checks c) %) "1" "0") values)))))
(defn get-of [x] (.get x))
(defn get-at [x k] (.get x k))
(println (map get-of [(AtomicLong. 7) (AtomicInteger. 8) (AtomicBoolean. true) (AtomicReference. :r) (AtomicLong. 9)]))
(println (map get-at [{:a 1} [10 20] (ArrayList. [5 6]) (HashMap. {"a" 1}) {:a 2} [30 40]] [:a 1 0 "a" :a 0]))
