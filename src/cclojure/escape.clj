(ns cclojure.escape
  "Escape analysis: which values a function makes never leave its frame.

  A candidate is a closure (an unnamed fn), a vector literal, or a map
  literal with distinct constant keys. One that provably stays in the
  function that makes it is built in that function's C frame, not on the
  heap: it is the function's alone, as a C++ unique_ptr's object is, and goes
  away with the frame, with nothing for the collector to do.

  The proof is conservative. A candidate stays only if every place its value
  can reach is one of these:
  - a let binding (the local is followed in turn) or an if test;
  - the function position of a call: (f x), (v 0), (m :k);
  - the map of a keyword call, (:k m);
  - the collection argument of a primitive that only reads it and returns
    none of it but its items: nth, get, count, contains?, first, empty?
    and the type predicates (see `reads-only`).
  Anything else lets it escape: an argument to any other function (the
  callee could keep it), an item of a collection, a value a closure
  captures, the function's result, recur, throw, def, C calls. The items of
  a candidate escape always, so a value read out of one is never another
  candidate.

  (seq? x) of a literal is false, so (if (seq? m) a b) is b: map
  destructuring stays in the frame."
  (:require [clojure.set :as set]))

(def ^:private reads-only
  "Primitives (by C name) that read argument 0 and return no part of it but
  its items, keep it nowhere, and call no code of the program with it."
  #{"rt_nth2" "rt_nth_fast" "rt_nth3" "rt_get2" "rt_get3" "rt_kw_get2" "rt_kw_get3" "rt_count" "rt_contains_p" "rt_first"
    "rt_empty_p" "rt_nil_p" "rt_some_p" "rt_map_p" "rt_vector_p" "rt_seq_p"})

(def ^:private max-items 32)            ; a vector of more has a trie

(defn- const-keys? [items]
  (let [ks (take-nth 2 items)]
    (and (every? #(= :const (:op %)) ks)
         (apply distinct? (map :val ks))
         ;; keys whose equality is identity or plain value equality
         (every? #(let [v (:val %)] (or (keyword? v) (string? v) (symbol? v) (integer? v) (nil? v) (boolean? v))) ks))))

(defn candidate-kind
  "What a node would build in the frame, or nil."
  [node]
  (case (:op node)
    :fn (when-not (:self node) :fn)
    :prim-call (case (:varargs node)
                 "rt_vector_n" (when (<= 1 (count (:args node)) max-items) :vector)
                 "rt_map_lit_n" (let [items (:args node)]
                                   (when (and (<= 2 (count items) 16) (const-keys? items)) :map))
                 nil)
    nil))

(def ^:private ^:dynamic *escaped* nil)   ; atom: site ids that escape
(def ^:private ^:dynamic *kinds* nil)     ; atom: site id -> {:kind :n items}
(def ^:private ^:dynamic *next* nil)      ; atom: counter

(defn- escape! [sources] (when (seq sources) (swap! *escaped* into sources)))

(declare walk)

(defn- walk-all
  "Walks nodes whose values escape; returns them rewritten."
  [nodes env]
  (mapv (fn [n] (let [[n' s] (walk n env)] (escape! s) n')) nodes))

(defn- literal-local?
  "Whether node is a local only ever holding vector or map literals."
  [node env]
  (and (= :local (:op node))
       (let [s (get env (:cname node))]
         (and (seq s) (every? #(#{:vector :map} (:kind (@*kinds* %))) s)))))

(defn- walk
  "[node' sources]: node rewritten, and the candidate sites its value may be."
  [node env]
  (case (:op node)
    (:const :global :var :late-global :prim-val :c-expr) [node #{}]

    :local [node (get env (:cname node) #{})]

    :if
    (let [t (:test node)]
      (if (and (= :prim-call (:op t)) (= "rt_seq_p" (:c t)) (literal-local? (first (:args t)) env))
        (walk (:else node) env)                     ; (seq? literal): false
        (let [[t' _] (walk t env)
              [a sa] (walk (:then node) env)
              [b sb] (walk (:else node) env)]
          [(assoc node :test t' :then a :else b) (set/union sa sb)])))

    :do
    (let [stmts (mapv #(first (walk % env)) (:statements node))
          [r s] (walk (:ret node) env)]
      [(assoc node :statements stmts :ret r) s])

    :let
    (let [[bs env] (reduce (fn [[bs env] [cname init]]
                             (let [[i s] (walk init env)]
                               [(conj bs [cname i]) (assoc env cname s)]))
                           [[] env] (:bindings node))
          [b s] (walk (:body node) env)]
      [(assoc node :bindings bs :body b) s])

    :loop
    (let [[bs env] (reduce (fn [[bs env] [cname init]]
                             (let [[i s] (walk init env)]
                               (escape! s)                  ; recur replaces it
                               [(conj bs [cname i]) (assoc env cname #{})]))
                           [[] env] (:bindings node))
          [b s] (walk (:body node) env)]
      [(assoc node :bindings bs :body b) s])

    :recur [(assoc node :args (walk-all (:args node) env)) #{}]

    :letfn
    ;; letfn's fns capture each other: none is a candidate
    (let [fns (mapv (fn [[c f]]
                      (let [[f' s] (walk f env)]
                        (escape! s)
                        [c (dissoc f' :site)]))
                    (:bindings node))
          [b s] (walk (:body node) env)]
      [(assoc node :bindings fns :body b) s])

    :fn
    (do (doseq [c (:order @(:free node))] (escape! (get env c)))
        (if (candidate-kind node)
          (let [id (swap! *next* inc)]
            (swap! *kinds* assoc id {:kind :fn :n (count (:order @(:free node)))})
            [(assoc node :site id) #{id}])
          [node #{}]))

    :invoke
    (let [[f fs] (walk (:fn node) env)
          kw-call? (and (= :const (:op f)) (keyword? (:val f)) (<= 1 (count (:args node)) 2))
          walked (mapv #(walk % env) (:args node))
          args (mapv first walked)]
      (doseq [[i [_ s]] (map-indexed vector walked)]
        (when-not (and kw-call? (zero? i)) (escape! s)))
      [(assoc node :fn f :args args :reads (apply set/union fs (map second walked))) #{}])

    :prim-call
    (let [walked (mapv #(walk % env) (:args node))
          args (mapv first walked)
          kind (candidate-kind node)
          safe? (and (:c node) (reads-only (:c node)))]
      (doseq [[i [_ s]] (map-indexed vector walked)]
        (when-not (and safe? (zero? i)) (escape! s)))
      (if kind
        (let [id (swap! *next* inc)]
          (swap! *kinds* assoc id {:kind kind :n (count args)})
          [(assoc node :args args :site id) #{id}])
        [(assoc node :args args :reads (apply set/union (map second walked))) #{}]))

    :throw [(assoc node :expr (first (walk-all [(:expr node)] env))) #{}]
    :def [(cond-> node (:init node) (assoc :init (first (walk-all [(:init node)] env)))) #{}]
    :set-global [(assoc node :val (first (walk-all [(:val node)] env))) #{}]

    :try
    (let [[b sb] (walk (:body node) env)
          cs (mapv (fn [c] (let [[cb s] (walk (:body c) (assoc env (:cname c) #{}))] [(assoc c :body cb) s]))
                   (:catches node))
          fin (when (:finally node) (first (walk (:finally node) env)))]
      [(assoc node :body b :catches (mapv first cs) :finally fin)
       (apply set/union sb (map second cs))])

    ;; an op this pass does not know: give up on the whole function
    (throw (ex-info "escape: unknown op" {::unknown (:op node)}))))

(defn analyze-fn
  "{:node fn-node' :sites {id {:kind :fn|:vector|:map :n items}}}: the fn with its arity bodies rewritten,
  and the candidate sites in them that stay in the frame. Nested fns are
  analyzed when they are emitted; here they are values that may capture."
  [node]
  (binding [*escaped* (atom #{}) *kinds* (atom {}) *next* (atom 0)]
    (try
      (let [arities (mapv (fn [a]
                            (let [[b s] (walk (:body a) {})]
                              (escape! s)                    ; the result leaves
                              (assoc a :body b)))
                          (:arities node))
            stay (apply dissoc @*kinds* @*escaped*)]
        {:node (assoc node :arities arities) :sites stay})
      (catch clojure.lang.ExceptionInfo e
        (if (contains? (ex-data e) ::unknown) {:node node :sites {}} (throw e))))))
