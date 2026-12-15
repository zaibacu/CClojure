;; names that are special forms or macros, as locals; indexOf; classes as values
(ns shadowed)

(defrecord P [x])
(defn of [c x] (instance? c x))

(defn -main [& _]
  ;; a special form wins over a local in a call, the local is a value elsewhere
  (let [new "n" if 1 do [2] quote :q throw 3 var 4 def 5 fn* 6]
    (println new (String. (.getBytes "made")) (if false if (do do)) quote 'x throw var def fn*)
    (println (class (IllegalStateException. new)) (try (throw (ex-info new {})) (catch Exception e (ex-message e)))))
  ;; but a function or macro doesn't
  (let [require (fn [x] [:required x]) when (fn [& xs] (count xs)) and str]
    (println (require 1) (when false 2 3) (and "a" "b")))
  (println (. "abc" toUpperCase) (. "abc" (substring 1)) (. "abc" substring 1 2) (.. "abc" toUpperCase (substring 1) length)
           (map (memfn toUpperCase) ["x" "y"]) (. Math abs -3) (. Math (abs -4)) (. Math PI) (. Long MAX_VALUE) (. (->P 7) -x)
           (map (memfn indexOf s) ["ab" "ba"] ["b" "b"]))
  (println (.indexOf "hello" "l") (.indexOf "hello" "z") (.indexOf "hello" "l" 3) (.indexOf "hello" "l" 4) (.indexOf "hello" "l" 99)
           (.indexOf "hello" "") (.indexOf "hello" (int \o)) (.indexOf "hello" (int \z)) (.indexOf "hello" "h" -3))
  (println (.lastIndexOf "hello" "l") (.lastIndexOf "hello" "z") (.lastIndexOf "hello" "l" 2) (.lastIndexOf "hello" "l" 1)
           (.lastIndexOf "hello" "hello" 0) (.lastIndexOf "hello" "l" -1) (.lastIndexOf "hello" (int \l)))
  (println (.indexOf [1 nil :a "b" :a] :a) (.indexOf [1 nil] nil) (.indexOf '(1 2) 3) (.lastIndexOf [1 nil :a "b" :a] :a) (.indexOf [] 1))
  (doseq [c [String Long Number Double clojure.lang.Keyword clojure.lang.IFn clojure.lang.IPersistentMap Object P
             Exception ArithmeticException RuntimeException clojure.lang.BigInt]]
    (println c (mapv #(of c %) ["s" 1 1.5 :k {} [] (->P 1) (ArithmeticException. "x") (ex-info "" {}) 1N nil])))
  (println (map (partial instance? String) [1 "a"]) (delay? (delay 1)) (delay? 1)
           (random-sample 1.1 [1 2 3]) (into [] (random-sample -1) [1 2 3]) (< 300 (count (random-sample 0.5 (range 1000))) 700)))
