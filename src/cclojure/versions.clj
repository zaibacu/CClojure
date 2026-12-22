(ns cclojure.versions
  "Which functions a call can reach directly, and what they return.

  A call whose function is known when compiling (a `defn` of the same
  namespace, a local bound to a fn, a letfn's, a fn's own name) can call a
  version of it: a C function taking the arguments as C parameters, longs
  and doubles unboxed. Here is decided which versions there are, and the
  type of each one's result.

  A result can be left unboxed only if the call cannot reach another
  function: a var may be redefined (with-redefs, alter-var-root), and what
  it then holds returns anything. So only the results of stable functions
  are typed: local ones, and globals that the program, all of which is
  analyzed before any C is written, never redefines (see `stable-fns`).

  Types of results depend on each other through recursion. They are found
  as a fixpoint: first every result is taken to be :bottom (no value yet),
  and each function's type is that of its other branches; then what holds
  is verified, with nothing assumed that is not so. See `solve`."
  (:require [cclojure.escape :as escape]
            [cclojure.types :as types]))

(defn- nodes
  "Every AST node in x, those of nested functions included."
  [x]
  (filter #(and (map? %) (:op %))
          (tree-seq #(and (coll? %) (not (and (map? %) (= :const (:op %)))))
                    #(if (map? %) (vals (dissoc % :spec)) (seq %))
                    x)))

(defn global-uses
  "{:touched #{cnames} :defs {cname n}} of all the program's top-level nodes:
  the globals whose root something may change (their var is taken as a value,
  or they are set), and how many times each is defined, wherever that is."
  [items]
  (reduce (fn [acc n]
            (case (:op n)
              (:var :set-global) (update acc :touched conj (:cname n))
              :def (cond-> acc (:init n) (update-in [:defs (:cname n)] (fnil inc 0)))
              acc))
          {:touched #{} :defs {}}
          (nodes items)))

(defn unit-fns
  "The globals of a unit defined once at its top level, as a fn: {cname fn-node}."
  [items]
  (let [defs (filter #(and (= :def (:op %)) (:init %)) items)
        n (frequencies (map :cname defs))]
    (into {} (for [d defs :when (and (= :fn (:op (:init d))) (= 1 (n (:cname d))))]
               [(:cname d) (:init d)]))))

(defn stable-fns
  "The cnames, among a unit's `fns`, that hold their fn or, before their
  definition runs, nothing. `infos` are the analyzer's of the unit's globals;
  `dynamic-resolve?` says that the program finds public vars at run time."
  [fns infos {:keys [touched defs]} dynamic-resolve?]
  (let [info (into {} (map (juxt :cname identity) infos))]
    (set (for [c (keys fns)
               :let [i (info c)]
               :when (and i (= 1 (get defs c)) (not (touched c)) (not (:dynamic i))
                          (or (:private i) (not dynamic-resolve?)))]
           c))))

(defn- local-fns
  "The locals that are always one fn: {cname fn-node}."
  [items]
  (into {} (mapcat (fn [n]
                     (case (:op n)
                       (:let :letfn) (filter #(= :fn (:op (second %))) (:bindings n))
                       :fn (when (:self n) [[(:self n) n]])
                       nil)))
        (nodes items)))

(def ^:dynamic *unit*
  "The unit being emitted: {:globals {cname fn} :locals {cname fn} :stable
  #{fn ids} :prepared atom :results atom}, or nil: no versions."
  nil)

(defn unit
  "What *unit* is for the top-level nodes `items`, of whose globals `stable`
  (cnames) are never redefined. stack-alloc?: see cclojure.escape."
  [items stable stack-alloc?]
  (let [globals (unit-fns items)
        locals (local-fns items)]
    {:globals globals :locals locals :stack-alloc? stack-alloc?
     :stable (into (set (map (comp :id globals) stable))
                   ;; a global's fn is also what its own name means in it
                   (remove (set (map :id (vals globals))) (map :id (vals locals))))
     :prepared (atom {}) :results (atom {})}))

(defn callee
  "The fn-node that the function `f` of a call is, or is unless redefined; or nil."
  [f]
  (when *unit*
    (case (:op f)
      :global (when-not (:dynamic f) (get (:globals *unit*) (:cname f)))
      :local (get (:locals *unit*) (:cname f))
      nil)))

(defn stable? [fnode] (contains? (:stable *unit*) (:id fnode)))

;; ------------------------------------------------------------- versions

(defn- tail-call?
  "Whether control may leave node by a call in tail position."
  [node]
  (case (:op node)
    :invoke true
    :prim-call (= "rt_apply_n" (:varargs node))
    :if (or (tail-call? (:then node)) (tail-call? (:else node)))
    :do (tail-call? (:ret node))
    (:let :loop :letfn) (tail-call? (:body node))
    false))

(defn- own-nodes
  "The nodes of x, without those of the functions it makes."
  [x]
  (filter #(and (map? %) (:op %))
          (tree-seq #(and (coll? %) (not (and (map? %) (#{:const :fn} (:op %)))))
                    #(if (map? %) (vals (dissoc % :spec)) (seq %))
                    x)))

(defn- pins-frame?
  "Whether the code of node hands the address of something in its C frame to
  another function (an array of arguments, an exception handler). C then
  cannot make a call in tail position a jump."
  [node]
  (case (:op node)
    :prim-call (boolean (or (:varargs node) (some-> (:c node) (.contains "V[]"))))
    :invoke (> (count (:args node)) 64)
    :try true
    false))

(def ^:private max-generic-size
  "Nodes of the largest function compiled again just to be called directly."
  150)

(def ^:private max-generic-params
  "With the function itself, what every ABI passes in registers: then C can
  make a tail call from such a version a jump."
  5)

(defn- prepare
  "What is known of the version of `fnode` for arguments of `types` (nil:
  generic) before inferring its types, or nil if there is none: no fixed
  arity of that many, or a hint the types do not match."
  [fnode types]
  (let [arity (first (filter #(and (not (:rest %)) (= (count types) (count (:params %)))) (:arities fnode)))]
    (when (and arity
               (every? true? (map (fn [tag t] (let [h (types/hint-types tag)] (or (nil? h) (= h t))))
                                  (:ptags arity) types)))
      (let [one (assoc fnode :arities [arity])
            {:keys [node sites]} (if (:stack-alloc? *unit*) (escape/analyze-fn one) {:node one :sites {}})
            arity (first (:arities node))]
        {:arity arity :sites sites
         :ptypes (into {} (keep-indexed (fn [i t] (when t [i t])) types))
         ;; its frame stays during a call in tail position, which C then cannot
         ;; make a jump: recursion through it would use up the stack
         :holds-frame? (boolean (and (tail-call? (:body arity))
                                     (or (seq sites) (some pins-frame? (own-nodes (:body arity))))))
         :small? (nil? (seq (drop max-generic-size (nodes (:body arity)))))}))))

(defn- prepared [fnode types]
  (let [k [(:id fnode) types]
        cache (:prepared *unit*)]
    (if (contains? @cache k)
      (get @cache k)
      (let [p (prepare fnode types)] (swap! cache assoc k p) p))))

(defn- infer-version
  "{:arity typed :sites :type}, :type that of its result (:bottom: none yet,
  or it never returns), or nil if there is no such version."
  [fnode types]
  (when-let [{:keys [arity sites ptypes holds-frame? small?]} (prepared fnode types)]
    (when-let [typed (types/infer-arity arity ptypes true)]
      (let [t (get-in typed [:body :t])
            t (when (and (stable? fnode) (not holds-frame?)) t)
            numeric? (some #{:long :double} types)]
        ;; one for arguments of no known type saves the call's overhead only,
        ;; unless its result is typed
        (when (or numeric?
                  (and (<= (count types) max-generic-params) (not holds-frame?)
                       (or small? (contains? #{:long :double :bool} t)
                           (and types/*optimistic* (= t :bottom)))))
          {:arity typed :sites sites :type t})))))

;; ------------------------------------------------------ types of results

(def ^:private ^:dynamic *solving*
  "While results are being solved, an atom: {:types {key type} :seen #{keys}
  :strict? bool :depth n}."
  nil)

(def ^:private max-depth 25)             ; of calls followed, for the compiler's own stack

(defn- request
  "The type of the version `k`'s result as known in this pass, which
  computes it when it is the first to ask."
  [[_ types :as k] fnode]
  (let [{:keys [seen strict? depth] ts :types} @*solving*
        old (get ts k (if strict? nil :bottom))]
    (cond
      (contains? seen k) old
      (>= depth max-depth) (do (swap! *solving* #(-> % (assoc-in [:types k] nil) (update :seen conj k))) nil)
      :else
      (do (swap! *solving* #(-> % (update :seen conj k) (update :depth inc)))
          (let [t (:type (infer-version fnode types))
                ;; joined with what was: types only widen, so this ends
                new (types/join (get-in @*solving* [:types k] old) t)]
            (swap! *solving* #(-> % (assoc-in [:types k] new) (update :depth dec)))
            new)))))

(defn- solve
  "Finds the type of version `k`'s result, and those it depends on.
  Passes infer every version reached from it, with the results as the last
  pass had them, until none changes: at first from :bottom (optimistic),
  then with what is still :bottom generic (strict), as the emitter, too,
  will infer them. What the last pass saw is then true by induction on the
  depth of calls: each result has its type if those it calls have theirs."
  [k fnode]
  (let [run (fn [start strict?]
              (loop [ts start]
                (let [s (atom {:types ts :seen #{} :strict? strict? :depth 0})]
                  (binding [*solving* s types/*optimistic* (not strict?)] (request k fnode))
                  (let [after (:types @s)
                        same? (every? (fn [[k t]] (= t (get ts k (if strict? nil :bottom)))) after)]
                    (if same? (select-keys after (:seen @s)) (recur after))))))
        guess (run {} false)
        found (run (into {} (map (fn [[k t]] [k (when-not (= t :bottom) t)])) guess) true)]
    (swap! (:results *unit*) #(merge found %))
    (get @(:results *unit*) k)))

(defn call-type
  "The type of the result of a call of `fnode` with arguments of `types`:
  :long, :double, :bool or nil (generic); while solving, also :bottom."
  [fnode types]
  (when (stable? fnode)
    (let [k [(:id fnode) types]
          results @(:results *unit*)]
      (cond (contains? results k) (get results k)
            *solving* (request k fnode)
            :else (solve k fnode)))))

(defn version
  "The version of `fnode` for arguments of `types`, or nil if there is none:
  {:arity typed :sites sites :ret type of its result or nil}."
  [fnode types]
  (let [ret (call-type fnode types)]
    (when-let [{:keys [type] :as v} (infer-version fnode types)]
      (when-not (or (nil? ret) (= ret type) (= type :bottom))
        (throw (ex-info (str "versions: " (:name fnode) " returns " type ", not " ret) {})))
      (-> v (dissoc :type) (assoc :ret ret)))))
