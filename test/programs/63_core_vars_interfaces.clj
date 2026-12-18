;; munge/demunge, special-symbol?, *clojure-version*, reader conditionals,
;; with-local-vars and anonymous vars, alter-var-root of a var value,
;; thread-bound?, definterface, and IReference behind alter-meta!
(println (munge "foo-bar?") (munge 'a->b!) (clojure.lang.Compiler/demunge "foo_bar_QMARK_") (clojure.lang.Compiler/demunge "a_GT_b"))
(println (map special-symbol? '[if fn* let* foo quote]))
(println (:major *clojure-version*) (number? (:minor *clojure-version*)))
(let [rc (reader-conditional '(:clj 1 :cljs 2) false)]
  (println (reader-conditional? rc) (:form rc) (:splicing? rc) (pr-str rc) (= rc (reader-conditional '(:clj 1 :cljs 2) false)))
  (println (pr-str (reader-conditional '(:clj [1]) true)) (pr-str (tagged-literal 'foo [1 2]))))
(println (with-local-vars [x 1 y 2] (var-set x (+ @x @y)) [(var-get x) @y (var? x)]))
(def v (with-local-vars [x nil] x))
(alter-var-root v (constantly {:offset 0}))
(alter-var-root v update :offset + 5)
(println @v)
(def ^:dynamic *d* 1)
(println (thread-bound? #'*d*) (binding [*d* 2] (thread-bound? #'*d*)))
(def counter 0)
(let [the-var #'counter] (alter-var-root the-var + 10))
(println counter)

(definterface IBox (getVal []) (setVal [v]))
(deftype Box [^:volatile-mutable val]
  IBox
  (getVal [_] val)
  (setVal [_ v] (set! val v)))
(def b (Box. 1))
(.setVal b 41)
(println (.getVal b) (instance? user.IBox b) (instance? user.IBox 1))

(deftype Meta [^:volatile-mutable m]
  clojure.lang.IReference
  (clojure.core/meta [_] m)
  (alterMeta [_ f args] (locking b (set! m (apply f m args))))
  (resetMeta [_ new-m] (set! m new-m)))
(def mo (Meta. {:a 1}))
(println (alter-meta! mo assoc :b 2) (meta mo) (reset-meta! mo {:c 3}) (meta mo))
