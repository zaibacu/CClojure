(ns macros)

(defmacro unless [test & body]
  `(if ~test nil (do ~@body)))

(defmacro my-and
  ([] true)
  ([x] x)
  ([x & more] `(let [v# ~x] (if v# (my-and ~@more) v#))))

(defmacro swap-args [[f a b]] (list f b a))

(defmacro with-timing-label [label & body]
  `(let [result# (do ~@body)]
     (println "done:" ~label)
     result#))

(println (unless false :ran) (unless true :not-ran))
(println (my-and 1 2 3) (my-and 1 nil 3) (my-and))
(println (swap-args (- 1 10)))
(println (with-timing-label "work" (reduce + (range 10))))

(defmacro defconst [name value] `(def ~name ~value))
(defconst answer 42)
(println answer)

(defmacro make-adder [n] `(fn [x#] (+ x# ~n)))
(println ((make-adder 5) 10))

(defmacro when-positive [x & body]
  (let [g (gensym)]
    `(let [~g ~x] (when (pos? ~g) ~@body))))
(println (when-positive 5 :yes) (when-positive -5 :yes))
