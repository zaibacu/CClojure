(ns app.main
  "Callbacks: C calling Clojure functions, and Clojure calling C function pointers."
  (:require [cclojure.c :as c]))

(c/include "<stdlib.h>" "events.h")
(c/source "events.c")

(c/defcallback ^int compar [^pointer a ^pointer b])
(c/defcallback ^void word-fn [^int index ^String word])
(c/defcallback ^boolean pred-fn [^double x])
(c/defcallback ^{:slots 2} ^long long-fn [^long x])

(c/defn ^void qsort [^pointer base ^size_t n ^size_t size ^pointer cmp])
(c/defn ^void each-word "each_word" [^String s ^pointer f])
(c/defn ^int count-if "count_if" [^pointer xs ^int n ^pointer pred])
(c/defn ^void set-handler! "set_handler" [^pointer f])
(c/defn ^long fire-handler "fire_handler" [^long x])
(c/defn ^pointer get-doubler "get_doubler" [])

(defn with-callback*
  "Calls (f cb) with a callback of type-bound fn, releasing it afterwards."
  [cb f]
  (try (f cb) (finally (c/release cb))))

(defn c-longs [xs]
  (let [p (c/malloc (* 8 (max 1 (count xs))))]
    (doseq [[i x] (map-indexed vector xs)] (c/poke! :long p (* 8 i) x))
    p))

(defn read-longs [p n] (mapv #(c/peek :long p (* 8 %)) (range n)))

(defn c-sort
  "Sorts numbers with C's qsort and a Clojure comparator."
  [cmp xs]
  (let [p (c-longs xs)]
    (try
      (with-callback* (c/callback compar (fn [a b] (cmp (c/peek :long a) (c/peek :long b))))
        #(qsort p (count xs) 8 %))
      (read-longs p (count xs))
      (finally (c/free p)))))

(defn err [f]
  (try (f) (catch Exception e (str (.getName (class e)) ": " (ex-message e)))))

(defn -main [& _]
  (println "sorted" (c-sort compare [5 3 9 1 7]) (c-sort #(compare %2 %1) [5 3 9 1 7]))

  ;; the comparator allocates, so collections happen while C is on the stack
  (let [xs (map #(mod (* % 7919) 1000) (range 2000))
        sorted (c-sort (fn [a b] (compare (count (str (range (mod a 7)) a)) -1) (compare a b)) xs)]
    (println "big sort" (= sorted (sort xs)) (take 5 sorted)))

  ;; a callback calling into C that calls back again
  (println "nested" (c-sort (fn [a b]
                              (let [inner (c-sort compare [b a])]
                                (compare (first inner) (second inner))
                                (compare a b)))
                            [3 1 2]))

  (let [words (atom [])]
    (with-callback* (c/callback word-fn (fn [i w] (swap! words conj [i w])))
      #(each-word "the quick  brown fox" %))
    (prn "words" @words))

  (let [p (c/malloc (* 8 5))]
    (doseq [[i x] (map-indexed vector [1.5 -2.0 3.25 0.0 8.0])] (c/poke! :double p (* 8 i) x))
    (println "count-if" (with-callback* (c/callback pred-fn pos?) #(count-if p 5 %))
             (with-callback* (c/callback pred-fn #(> % 100)) #(count-if p 5 %)))
    (c/free p))

  (println "exception" (err #(c-sort (fn [a b] (throw (ex-info "cannot compare" {:a a}))) [2 1])))
  (println "after exception" (c-sort compare [2 1]))

  ;; a callback kept by C and fired later
  (let [k 10
        h (c/callback long-fn #(* k %))]
    (set-handler! h)
    (println "handler" (fire-handler 4) (fire-handler 5))
    (println "c/call own callback" (c/call long-fn h 6))
    (c/release h)
    (println "fired after release" (err #(fire-handler 1)))
    (set-handler! nil)
    (println "no handler" (fire-handler 1)))

  (println "c/call C function" (c/call long-fn (get-doubler) 21))
  (println "c/call NULL" (err #(c/call long-fn nil 1)))

  ;; long-fn has 2 slots
  (let [a (c/callback long-fn inc) b (c/callback long-fn dec)]
    (println "slots full" (err #(c/callback long-fn identity)))
    (c/release a)
    (let [c3 (c/callback long-fn identity)]
      (println "slot reused" (c/call long-fn c3 7) (c/call long-fn b 7))
      (c/release c3))
    (c/release b)
    (println "release twice" (err #(c/release b)))
    (println "release non-callback" (err #(let [p (c/malloc 1)] (try (c/release p) (finally (c/free p))))))))
