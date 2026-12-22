(ns cclojure.types
  "Type inference within a function: which values are known to be a long, a
  double or a boolean, so the emitter can keep them in C variables of those
  types (int64_t, double, bool) instead of generic values. A double then
  costs no allocation, and C compiles the arithmetic itself.

  Types come from literals, ^long and ^double parameter hints, the
  arithmetic and comparison primitives (whose result type follows from
  their arguments' as Clojure's does: long op long is a long, a double in
  it makes a double, / of two longs is not known), and loop locals whose
  every recur keeps the type. Anything else is a generic value (nil type).

  Types: :long :double :bool, nil (generic), :bottom (no value: recur,
  throw).

  Each node gets :t; a let or loop gets :ltypes {cname type} for its
  typed locals, a recur :ttypes (its targets' types), an arity :ptypes. A
  call of a function known when compiling gets :spec-types, its arguments'
  types: the emitter may call a version of it compiled for those. Its :t is
  that of the version's result (see cclojure.versions).")

(def ^:private num-t #{:long :double})
(def ^:private value-t #{:long :double :bool})

(defn join [a b]
  (cond (= a :bottom) b (= b :bottom) a (= a b) a :else nil))

(defn const-type [v]
  (cond (or (instance? Long v) (instance? Integer v)) :long
        (instance? Double v) :double
        (boolean? v) :bool))

(defn- arith [a b] (cond (and (= a :long) (= b :long)) :long (and (num-t a) (num-t b)) :double))
(defn- arith-fn [[a b]] (arith a b))
(defn- unary-num [[a]] (num-t a))
(defn- cmp [[a b]] (when (and (num-t a) (num-t b)) :bool))
(defn- num->bool [[a]] (when (num-t a) :bool))
(defn- long->bool [[a]] (when (= a :long) :bool))
(defn- ll->long [[a b]] (when (= a b :long) :long))
(defn- num->double [[a]] (when (num-t a) :double))
(defn- nn->double [[a b]] (when (and (num-t a) (num-t b)) :double))

(def math1
  "rt_math1 operations by index: the C function each is."
  {0 "sqrt" 1 "floor" 2 "ceil" 3 "sin" 4 "cos" 5 "tan" 6 "exp" 7 "log" 8 "log10" 9 "fabs"
   10 "atan" 11 "asin" 12 "acos" 13 "cbrt" 14 "rint" 15 "rt_d_signum"})

(def prim-types
  "C name of a primitive -> fn of its arguments' types to its result type."
  (merge
   {"rt_add" arith-fn "rt_sub" arith-fn "rt_mul" arith-fn
    "rt_div" (fn [[a b]] (when (and (num-t a) (num-t b) (or (= a :double) (= b :double))) :double))
    "rt_neg" unary-num "rt_inc" unary-num "rt_dec" unary-num "rt_abs" unary-num
    "rt_lt" cmp "rt_gt" cmp "rt_lte" cmp "rt_gte" cmp "rt_numeq" cmp
    "rt_zero_p" num->bool "rt_pos_p" num->bool "rt_neg_p" num->bool
    "rt_even_p" long->bool "rt_odd_p" long->bool
    "rt_quot" ll->long "rt_rem" ll->long "rt_mod" ll->long
    "rt_to_dbl" num->double
    "rt_cast_long" (fn [[a]] (when (num-t a) :long))
    "rt_math_pow" nn->double "rt_math_atan2" nn->double "rt_math_hypot" nn->double
    "rt_count" (constantly :long)
    "rt_not" (constantly :bool) "rt_nil_p" (constantly :bool) "rt_some_p" (constantly :bool)
    "rt_eq" (fn [[a b]] (when (or (and (num-t a) (num-t b)) (= a b :bool)) :bool))}
   (into {} (for [k (keys math1)] [(str "rt_math1(FIX(" k "), %1)") num->double]))))

(def ^:dynamic *recurs* nil)     ; atom: loop label -> [arg types of each recur]
(def ^:dynamic *callee* (constantly nil))      ; call's function node -> the fn node it is, or nil
(def ^:dynamic *call-type* (constantly nil))   ; fn node, argument types -> type of the result
(def ^:dynamic *optimistic*
  "Whether a :bottom value may be one not known yet: then so is what is
  computed from it. Only while cclojure.versions solves the types of results."
  false)

(defn- value-t* [t] (if (= t :bottom) :bottom (value-t t)))
(defn- unknown? [ts] (and *optimistic* (some #{:bottom} ts)))

(declare infer)

(defn- infer-prim [node env]
  (let [args (mapv #(infer % env) (:args node))
        ts (mapv :t args)
        t (cond
            (unknown? ts) :bottom
            (:fold node) (when-let [f (prim-types (:fold node))]
                           (reduce (fn [acc t] (when acc (f [acc t]))) (first ts) (rest ts)))
            (:c node) (when-let [f (prim-types (:c node))] (f ts)))]
    (assoc node :args args :t (if (unknown? ts) :bottom (value-t t)))))

(defn- seen-types
  "The types each target gets: `types`, joined with those of every recur to
  `label` (a list of arg type vectors); the typed ones."
  [targets types seen]
  (into {} (for [[i c] (map-indexed vector targets)
                 :let [t (reduce (fn [acc ts] (join acc (nth ts i))) (get types c) seen)]
                 :when (value-t t)]
             [c t])))

(defn- infer-loop
  "A loop: its locals typed as their inits, as long as every recur keeps the
  type; widened to generic ones otherwise, until that holds."
  [node env]
  (let [targets (mapv first (:bindings node))]
    (loop [want nil n 0]
      (let [recurs (atom {})
            [bs env' used]
            (binding [*recurs* recurs]
              (reduce (fn [[bs e used] [c init]]
                        (let [i (infer init e)
                              it (value-t (:t i))
                              t (if want (when (= it (get want c)) it) it)]
                          [(conj bs [c i]) (assoc e c t) (cond-> used t (assoc c t))]))
                      [[] env {}] (:bindings node)))
            b (binding [*recurs* recurs] (infer (:body node) env'))
            got (seen-types targets used (get @recurs (:label node)))]
        (if (or (= got used) (> n 20))
          (assoc node :bindings bs :body b :ltypes used :t (:t b))
          (recur got (inc n)))))))

(defn infer
  [node env]
  (case (:op node)
    :const (assoc node :t (const-type (:val node)))
    :local (assoc node :t (get env (:cname node)))
    (:global :var :late-global :prim-val :c-expr :fn) node

    :if
    (let [t (infer (:test node) env) a (infer (:then node) env) b (infer (:else node) env)]
      (assoc node :test t :then a :else b :t (value-t* (join (:t a) (:t b)))))

    :do
    (let [ss (mapv #(infer % env) (:statements node)) r (infer (:ret node) env)]
      (assoc node :statements ss :ret r :t (:t r)))

    :let
    (let [[bs env lt] (reduce (fn [[bs e lt] [c init]]
                                (let [i (infer init e) t (value-t (:t i))]
                                  [(conj bs [c i]) (assoc e c (if (unknown? [(:t i)]) :bottom t))
                                   (cond-> lt t (assoc c t))]))
                              [[] env {}] (:bindings node))
          b (infer (:body node) env)]
      (assoc node :bindings bs :body b :ltypes lt :t (:t b)))

    :loop (infer-loop node env)

    :recur
    (let [args (mapv #(infer % env) (:args node))]
      (when *recurs* (swap! *recurs* update (:label node) (fnil conj []) (mapv :t args)))
      (assoc node :args args :ttypes (mapv #(get env %) (:targets node)) :t :bottom))

    :throw (assoc node :expr (infer (:expr node) env) :t :bottom)

    :letfn (let [b (infer (:body node) env)] (assoc node :body b :t (:t b)))

    :invoke
    (let [f (infer (:fn node) env)
          args (mapv #(infer % env) (:args node))
          ts (mapv (comp value-t :t) args)
          fnode (*callee* f)]
      (cond-> (assoc node :fn f :args args :t nil)
        fnode (assoc :spec-types ts :t (if (unknown? (map :t args)) :bottom (*call-type* fnode ts)))))

    :prim-call (infer-prim node env)

    :def (cond-> node (:init node) (assoc :init (infer (:init node) env)))
    :set-global (assoc node :val (infer (:val node) env))

    :try
    (assoc node
           :body (infer (:body node) env)
           :catches (mapv (fn [c] (assoc c :body (infer (:body c) (assoc env (:cname c) nil)))) (:catches node))
           :finally (when (:finally node) (infer (:finally node) env))
           :t nil)

    ;; an op not known here: a generic value
    node))

(def hint-types {'long :long 'double :double})

(defn infer-arity
  "The arity with its body typed and :ptypes, the parameters that are typed:
  as `ptypes` says ({index type}) or, when nil, as their ^long / ^double
  hints. A parameter a recur gives another type becomes generic, or with
  strict? (a version compiled for given types) the result is nil."
  [arity ptypes strict?]
  (let [params (:params arity)
        targets (cond-> params (:rest arity) (conj (:rest arity)))
        start (into {} (for [[i c] (map-indexed vector params)
                             :let [t (if ptypes (get ptypes i) (hint-types (get (:ptags arity) i)))]
                             :when t]
                         [c t]))]
    (loop [types start n 0]
      (let [recurs (atom {})
            body (binding [*recurs* recurs] (infer (:body arity) types))
            got (seen-types targets types (get @recurs (:label arity)))]
        (cond
          (= got types) (assoc arity :body body :ptypes types)
          strict? nil
          (> n 20) (assoc arity :body body :ptypes types)
          :else (recur got (inc n)))))))
