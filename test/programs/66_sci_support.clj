;; What SCI (and the code around it) needs of the runtime: metadata on reify,
;; watches, interface methods of other names, Clojure interface methods on
;; the runtime's own values, Writer.append, and core functions of all sorts.
(ns sci-support
  (:require [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.string :as str]
            [clojure.walk :as walk])
  (:import [java.util.concurrent ThreadFactory]))

(defprotocol Greet (greet [x]))

;; reify: an IObj, its metadata kept by with-meta, its methods with it
(let [r (reify Greet (greet [_] "hi"))
      m (with-meta r {:tag :x})]
  ;; (the JVM's has the form's :line and :column too)
  (println (meta m) (greet m) (instance? clojure.lang.IObj r) (not-empty (dissoc (meta r) :line :column))))

;; watches, on an atom and a ref
(let [a (atom 0) seen (atom [])]
  (add-watch a :w (fn [k r old new] (swap! seen conj [k (= r a) old new])))
  (swap! a inc)
  (reset! a 10)
  (swap-vals! a + 5)
  (compare-and-set! a 15 16)
  (compare-and-set! a 0 99)
  (remove-watch a :w)
  (swap! a inc)
  (println @seen @a))
(let [r (ref 1) seen (atom [])]
  (add-watch r :w (fn [_ _ old new] (swap! seen conj [old new])))
  (dosync (alter r * 7))
  (println @seen))

;; a JVM interface's method of a name the core functions never call
(let [f (reify ThreadFactory (newThread [_ r] (Thread. ^Runnable r "named-by-factory")))
      t (.newThread f (fn []))]
  (println (.getName t)))

;; Clojure interface methods on maps, vectors, sets and fns
(let [m {:a 1}]
  (println (.valAt ^clojure.lang.ILookup m :a) (.valAt ^clojure.lang.ILookup m :b 2)
           (.containsKey ^clojure.lang.Associative m :a) (.entryAt ^clojure.lang.Associative m :a)
           (.without ^clojure.lang.IPersistentMap m :a) (.count ^clojure.lang.Counted [1 2 3])
           (.cons ^clojure.lang.IPersistentCollection [1] 2) (.disjoin ^clojure.lang.IPersistentSet #{1 2} 1)
           (.invoke ^clojure.lang.IFn + 1 2)))

;; Writer.append, and prn-str through it
(let [w (java.io.StringWriter.)]
  (.append ^java.io.Writer w "ab")
  (.append ^java.io.Writer w \c)
  (println (str w) (pr-str (str w))))

;; clojure.string's includes? and the others take what has a toString
(println (str/includes? [1 2] "1") (str/starts-with? :kw ":k") (str/ends-with? 'a.b "b"))

;; io/copy into a File, of a String's text and of bytes
(let [f (java.io.File/createTempFile "cclj-copy" ".txt")]
  (io/copy "héllo" f)
  (print (slurp f) "")
  (io/copy (.getBytes "bytes") f)
  (println (slurp f))
  (.delete f))

;; java.nio.file.Path: relativize, startsWith by whole names
(let [base (.toPath (io/file "/a/b"))]
  (println (str (.relativize base (.toPath (io/file "/a/b/c/d"))))
           (str (.relativize base (.toPath (io/file "/a/x"))))
           (.startsWith (.toPath (io/file "/a/b/c")) base)
           (.startsWith (.toPath (io/file "/a/bc")) base)))

;; core functions
(println ((comparator <) 1 2) ((comparator <) 2 1) (sort (comparator >) [3 1 2])
         (bounded-count 5 (range)) (bounded-count 5 [1 2]) (any? nil)
         (seq-to-map-for-destructuring [:a 1 :b 2]) (seq-to-map-for-destructuring [{:c 3}])
         (replicate 3 :x) (namespace-munge 'a-b.c-d) (char-escape-string \newline)
         (unchecked-divide-int 7 2) (unchecked-remainder-int 7 2) (mapv vec (to-array-2d [[1] [2 3]])))
(println (walk/postwalk-replace {:a :b} [:a {:a 1}]) (walk/prewalk-replace {[1] :one} [[1] 2]))
(let [rel #{{:id 1 :n "a"} {:id 2 :n "b"}}
      rel2 #{{:id 1 :c "x"} {:id 2 :c "y"}}]
  (println (sort-by :id (set/project rel [:id]))
           (sort-by :key (set/rename rel {:n :key}))
           (get (set/index rel [:id]) {:id 1})
           (sort-by :id (set/join rel rel2))
           (sort-by :id (set/join rel #{{:k 1 :z 0}} {:id :k}))))
(println (str/re-quote-replacement "$1\\") (str/replace "a.b" #"\." (str/re-quote-replacement "$")))
