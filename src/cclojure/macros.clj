(ns cclojure.macros
  "Macro expansion. Core binding forms (fn, let, loop, destructuring) and
  iteration macros are implemented here; a whitelist of simple clojure.core
  macros is expanded with the host Clojure's own definitions."
  (:refer-clojure :exclude [destructure])
  (:require [cclojure.prims :as p]
            [clojure.walk]))

(defn- core-sym [s] (symbol "clojure.core" (name s)))
(defn- cc [s] (core-sym s))

;; ------------------------------------------------------------ destructuring

(declare destructure)

(defn- destructure-vector [pattern init]
  (let [g (gensym "vec__")
        [items as] (let [i (.indexOf ^java.util.List (vec pattern) :as)]
                     (if (neg? i)
                       [pattern nil]
                       [(concat (take i pattern) (drop (+ i 2) pattern)) (nth pattern (inc i))]))]
    (loop [out (cond-> [g init] as (conj as g))
           items (seq items)
           n 0]
      (cond
        (nil? items) out
        (= '& (first items))
        (let [rest-pat (second items)]
          (recur (into out (destructure rest-pat (list (cc 'nthnext) g n)))
                 (nnext items)
                 n))
        :else
        (recur (into out (destructure (first items) (list (cc 'nth) g n nil)))
               (next items)
               (inc n))))))

(defn- destructure-map [pattern init]
  (let [g (gensym "map__")
        defaults (:or pattern)
        as (:as pattern)
        out (cond-> [g init
                     g (list 'if (list (cc 'seq?) g)
                             (list (cc 'apply) (cc 'hash-map) g)
                             g)]
              as (conj as g))
        lookup (fn [sym key]
                 (if (contains? defaults (symbol (name sym)))
                   (list (cc 'get) g key (get defaults (symbol (name sym))))
                   (list (cc 'get) g key)))
        out (reduce
             (fn [out [k v]]
               (cond
                 (#{:as :or} k) out
                 (and (keyword? k) (#{"keys" "strs" "syms"} (name k)))
                 (let [kns (namespace k)]
                   (reduce (fn [out b]
                             (let [bsym (symbol (name b))
                                   bns (or (namespace b) kns)
                                   key (case (name k)
                                         "keys" (keyword bns (name b))
                                         "strs" (name b)
                                         "syms" (list 'quote (symbol bns (name b))))]
                               (conj out bsym (lookup bsym key))))
                           out v))
                 :else
                 (let [d (when (symbol? k) (get defaults k))]
                   (into out (destructure k (if (and (symbol? k) (contains? defaults k))
                                              (list (cc 'get) g v d)
                                              (list (cc 'get) g v)))))))
             out
             pattern)]
    out))

(defn destructure
  "Returns a flat vector of simple bindings for binding `pattern` to `init`."
  [pattern init]
  (cond
    (symbol? pattern) [pattern init]
    (vector? pattern) (destructure-vector pattern init)
    (map? pattern) (destructure-map pattern init)
    :else (throw (ex-info (str "Unsupported binding form: " (pr-str pattern)) {}))))

(defn destructure-bindings [bindings]
  (when-not (and (vector? bindings) (even? (count bindings)))
    (throw (ex-info "let requires a vector with an even number of forms" {:form bindings})))
  (vec (mapcat (fn [[p i]] (destructure p i)) (partition 2 bindings))))

;; ---------------------------------------------------------------- fn / let

(defn- simple-params? [params]
  (every? #(or (and (symbol? %) (nil? (namespace %)))) params))

(defn- expand-arity [[params & body]]
  (when-not (vector? params)
    (throw (ex-info (str "Parameter declaration " (pr-str params) " should be a vector") {})))
  (let [body (if (and (map? (first body)) (next body)
                      (or (:pre (first body)) (:post (first body))))
               (let [{:keys [pre]} (first body)]
                 (concat (map (fn [c] (list 'clojure.core/assert c)) pre) (rest body)))
               body)]
    (if (simple-params? params)
      (cons params body)
      (let [pairs (map (fn [p]
                         (cond (= p '&) [p nil]
                               (and (symbol? p) (nil? (namespace p))) [p nil]
                               :else (let [g (gensym "p__")] [g p])))
                       params)
            new-params (mapv first pairs)
            binds (vec (mapcat (fn [[g p]] (when p [p g])) pairs))]
        (list new-params (list* (cc 'let) binds body))))))

(defn expand-fn [[_ & more :as form]]
  (let [[name more] (if (symbol? (first more)) [(first more) (rest more)] [nil more])
        arities (if (vector? (first more)) [more] more)]
    (with-meta
      (list* 'fn* (concat (when name [name]) (map expand-arity arities)))
      (meta form))))

(defn expand-let [[_ bindings & body]]
  (list* 'let* (destructure-bindings bindings) body))

(defn expand-loop [[_ bindings & body]]
  (let [pairs (partition 2 bindings)]
    (if (every? (comp symbol? first) pairs)
      (list* 'loop* bindings body)
      (let [gs (map (fn [_] (gensym "loop__")) pairs)]
        (list (cc 'let) (vec (mapcat (fn [g [_ init]] [g init]) gs pairs))
              (list 'loop* (vec (mapcat (fn [g] [g g]) gs))
                    (list* (cc 'let) (vec (mapcat (fn [g [p _]] [p g]) gs pairs)) body)))))))

;; -------------------------------------------------------------- iteration

(defn- parse-seq-bindings [bindings]
  (loop [groups [] items (seq (partition 2 bindings))]
    (if-not items
      groups
      (let [[k v] (first items)]
        (if (keyword? k)
          (recur (update-in groups [(dec (count groups)) :mods] conj [k v]) (next items))
          (recur (conj groups {:bind k :coll v :mods []}) (next items)))))))

(defn expand-doseq [[_ bindings & body]]
  (letfn [(emit [groups]
            (if (empty? groups)
              (list* 'do body)
              ;; as Clojure's: a chunked seq is walked by index within its
              ;; chunks, in the same loop
              (let [{:keys [bind coll mods]} (first groups)
                    s (gensym "seq__") c (gensym "chunk__") n (gensym "count__") i (gensym "i__")
                    s2 (gensym "s__") cf (gensym "cf__")
                    wrap (fn [step]
                           (reduce (fn [acc [k v]]
                                     (case k
                                       :let (list (cc 'let) v acc)
                                       :when (list 'if v acc step)
                                       :while (list 'if v acc nil)))
                                   (list 'do (emit (rest groups)) step)
                                   (reverse mods)))
                    chunk-step (list 'recur s c n (list (cc 'inc) i))
                    seq-step (list 'recur (list (cc 'next) s2) nil 0 0)]
                (list (cc 'loop) [s (list (cc 'seq) coll) c nil n 0 i 0]
                      (list 'if (list (cc '<) i n)
                            (list (cc 'let) [bind (list (cc 'chunk-nth*) c i)] (wrap chunk-step))
                            (list (cc 'let) [s2 (list (cc 'seq) s)]
                                  (list 'if s2
                                        (list 'if (list (cc 'chunked-seq?) s2)
                                              (list (cc 'let) [cf (list (cc 'chunk-first) s2)]
                                                    (list 'recur (list (cc 'chunk-rest) s2) cf (list (cc 'count) cf) 0))
                                              (list (cc 'let) [bind (list (cc 'first) s2)] (wrap seq-step)))
                                        nil)))))))]
    (list 'do (emit (parse-seq-bindings bindings)) nil)))

(defn expand-for [[_ bindings body]] 
  ;; as Clojure's: the innermost binding fills a chunk of results from each
  ;; chunk of its seq; an outer one concatenates the seqs of the inner.
  ;; Items :when rejects, and empty chunks or seqs, are skipped in a loop.
  (letfn [(wrap [mods acc skip stop]
            (reduce (fn [acc [k v]]
                      (case k
                        :let (list (cc 'let) v acc)
                        :when (list 'if v acc skip)
                        :while (list 'if v acc stop)))
                    acc (reverse mods)))
          (emit [groups]
            (let [{:keys [bind coll mods]} (first groups)
                  more (rest groups)
                  iter (gensym "iter__") s0 (gensym "s__") s (gensym "s__")
                  seq-branch
                  (if (seq more)
                    (let [fs (gensym "fs__")]
                      (list (cc 'let) [bind (list (cc 'first) s)]
                            (wrap mods
                                  (list (cc 'let) [fs (list (cc 'seq) (emit more))]
                                        (list 'if fs
                                              (list (cc 'concat) fs (list iter (list (cc 'rest) s)))
                                              (list 'recur (list (cc 'next) s))))
                                  (list 'recur (list (cc 'next) s))
                                  nil)))
                    (list (cc 'let) [bind (list (cc 'first) s)]
                          (wrap mods
                                (list (cc 'cons) body (list iter (list (cc 'rest) s)))
                                (list 'recur (list (cc 'next) s))
                                nil)))
                  body-loop
                  (if (seq more)
                    seq-branch
                    (let [c (gensym "c__") n (gensym "n__") b (gensym "b__") i (gensym "i__")]
                      (list 'if (list (cc 'chunked-seq?) s)
                            (list (cc 'let) [c (list (cc 'chunk-first) s)
                                             n (list (cc 'count) c)
                                             b (list (cc 'chunk-buffer) n)]
                                  (list 'if (list (cc 'loop) [i 0]
                                                  (list 'if (list (cc '<) i n)
                                                        (list (cc 'let) [bind (list (cc 'chunk-nth*) c i)]
                                                              (wrap mods
                                                                    (list 'do (list (cc 'chunk-append) b body)
                                                                          (list 'recur (list (cc 'inc) i)))
                                                                    (list 'recur (list (cc 'inc) i))
                                                                    false))
                                                        true))
                                        (list 'if (list (cc 'zero?) (list (cc 'count) b))
                                              (list 'recur (list (cc 'chunk-next) s))
                                              (list (cc 'chunk-cons) (list (cc 'chunk) b)
                                                    (list iter (list (cc 'chunk-rest) s))))
                                        (list (cc 'chunk-cons) (list (cc 'chunk) b) nil)))
                            seq-branch)))]
              (list (cc 'let) [iter (list (cc 'fn) iter [s0]
                                          (list (cc 'lazy-seq)
                                                (list (cc 'loop) [s (list (cc 'seq) s0)]
                                                      (list 'if s body-loop nil))))]
                    (list iter coll))))]
    (emit (parse-seq-bindings bindings))))

(defn expand-dotimes [[_ [i n] & body]]
  (let [g (gensym "n__")]
    (list (cc 'let) [g (list (cc 'long) n)]
          (list (cc 'loop) [i 0]
                (list 'if (list (cc '<) i g)
                      (list 'do (list* 'do body) (list 'recur (list (cc 'unchecked-inc) i)))
                      nil)))))

;; ------------------------------------------------------------------ misc

(defn expand-case [[_ e & clauses]]
  (let [g (gensym "case__")
        pairs (partition 2 clauses)
        default (when (odd? (count clauses)) (last clauses))
        test-for (fn [t]
                   (if (seq? t)
                     (cons (cc 'or) (map (fn [x] (list (cc '=) g (list 'quote x))) t))
                     (list (cc '=) g (list 'quote t))))]
    (list (cc 'let) [g e]
          (reduce (fn [else [t r]] (list 'if (test-for t) r else))
                  (if (odd? (count clauses))
                    default
                    (list 'throw (list 'IllegalArgumentException.
                                       (list (cc 'str) "No matching clause: " g))))
                  (reverse pairs)))))

(defn expand-assert [[_ x msg]]
  (list 'if x nil
        (list 'throw (list 'AssertionError.
                           (if msg
                             (list (cc 'str) "Assert failed: " msg "\n" (pr-str x))
                             (str "Assert failed: " (pr-str x)))))))

(def ^:private instance-preds
  {"String" 'string? "CharSequence" 'string? "Long" 'int? "Integer" 'int?
   "Number" 'number? "Double" 'double? "Float" 'double? "Character" 'char?
   "Boolean" 'boolean? "Keyword" 'keyword? "Symbol" 'symbol?
   "IPersistentMap" 'map?
   "IPersistentVector" 'vector?
   "IPersistentSet" 'set?
   "ISeq" 'seq? "IPersistentList" 'list? "Sequential" 'sequential?
   "BigInt" 'bigint?* "BigInteger" 'biginteger?* "BigDecimal" 'decimal?
   "IFn" 'ifn? "Fn" 'fn? "Atom" 'atom? "Ratio" 'ratio?
   "IPersistentCollection" 'coll?
   "ITransientCollection" 'transient?*
   "StringBuilder" 'string-builder?* "UUID" 'uuid? "Date" 'date?*})

(defn expand-instance? [[_ cls x]]
  (if-not (symbol? cls)
    (list 'clojure.core/instance-of-value* cls x)   ; a class some expression gives
    (let [simple (last (clojure.string/split (name cls) #"\."))]
      (if-let [p (instance-preds simple)]
        (list (cc p) x)
        ;; a defrecord / deftype, else an exception class
        (list 'clojure.core/instance-check* cls x)))))

(defn expand-defmulti [[_ name & more]]
  (let [more (if (string? (first more)) (rest more) more)
        more (if (map? (first more)) (rest more) more)
        [dispatch & opts] more
        {:keys [default hierarchy] :or {default :default}} (apply hash-map opts)]
    (list 'def name (list* (cc 'make-multi) (list 'quote name) dispatch default (when hierarchy [hierarchy])))))

(defn expand-defmethod [[_ name dv & fn-tail]]
  (list (cc 'add-method) name dv (with-meta (list* (cc 'fn) fn-tail)
                                   {:cclojure.analyzer/frame (str name " " (pr-str dv))})))


;; ------------------------------------------------- protocols and types

(defn- frame-named
  "A (fn ...) form that the stack traces of a --debug build call `n`."
  [n form]
  (with-meta form {:cclojure.analyzer/frame n}))

(defn- eager
  "Expansion `f`, realized now: a macro's errors must surface while it
  expands, where they are reported at its form."
  [f]
  (fn [form] (clojure.walk/postwalk identity (f form))))

(defn expand-definterface
  "(definterface I (m [a b]) ...): a protocol whose methods take the object
  first, so a deftype or reify may implement it and (.m x a b) calls it."
  [[_ iname & specs]]
  (list* (cc 'defprotocol) iname
         (for [[m params & more] (filter seq? specs)]
           (list* m (into ['this__] params) (filter string? more)))))

(defn expand-defprotocol
  "(defprotocol P doc? opts* (m [this] [this a] doc?) ...): P holds the
  protocol, and each method is a function dispatching on its first argument."
  [[_ pname & specs]]
  (let [specs (drop-while #(or (string? %) (keyword? %)) specs)
        ;; options such as :extend-via-metadata true come in pairs
        specs (filter seq? specs)
        methods (map first specs)]
    (list* 'do
           (list 'def pname (list (cc 'make-protocol*) (list 'clojure.core/qualified-sym* pname)
                                  (list 'quote (vec methods))))
           (concat
            (map-indexed
             (fn [i [m & sigs]]
               (let [arglists (filter vector? sigs)]
                 (when (empty? arglists)
                   (throw (ex-info (str "Protocol method " m " needs at least one parameter vector") {})))
                 (list* (cc 'defn) m
                        (for [params arglists]
                          (let [_ (when (or (empty? params) (some #{'&} params))
                                    (throw (ex-info (str "Protocol method " m
                                                         " needs a first parameter and no & rest parameter")
                                                    {})))
                                gs (vec (map-indexed (fn [j _] (gensym (str "p" j "__"))) params))]
                            (list gs (list* (list (cc 'protocol-fn*) pname i (first gs)) gs)))))))
             specs)
            [(list 'clojure.core/protocol-methods* pname (vec methods))
             (list 'quote pname)]))))

(def ^:private class-keys
  "Short and full names of the JVM classes and interfaces protocols can be
  extended to, with the class each stands for."
  (let [lang ["Object" "String" "CharSequence" "Number" "Long" "Integer" "Short" "Byte" "Double" "Float"
              "Boolean" "Character" "Comparable" "Iterable" "Runnable" "Throwable" "Exception"
              "RuntimeException" "Error" "Class" "StringBuilder" "Math" "System" "Thread" "Void"]
        clj ["Keyword" "Symbol" "Named" "IFn" "Fn" "AFn" "Ratio" "IPersistentMap" "APersistentMap"
             "PersistentArrayMap" "PersistentHashMap" "IPersistentVector" "APersistentVector"
             "PersistentVector" "IPersistentSet" "APersistentSet" "PersistentHashSet" "IPersistentList"
             "PersistentList" "ISeq" "Sequential" "IPersistentCollection" "Seqable" "Associative"
             "ILookup" "IDeref" "IRef" "IPending" "Atom" "IRecord" "LazySeq" "Cons" "ExceptionInfo"
             "BigInt" "Counted" "Indexed" "Reversible" "Sorted" "MapEquivalence" "IObj" "IMeta" "IAtom"
             "IAtom2" "IHashEq" "Agent" "Ref" "Volatile" "Delay" "PersistentQueue"
             "PersistentTreeMap" "PersistentTreeSet" "IPersistentStack" "LineNumberingPushbackReader"]
        math ["BigInteger" "BigDecimal"]
        io ["File" "InputStream" "OutputStream" "Reader" "Writer" "Closeable" "Flushable" "BufferedReader"
            "BufferedWriter" "PushbackReader" "StringReader" "StringWriter" "ByteArrayInputStream"
            "ByteArrayOutputStream" "FileInputStream" "FileOutputStream" "BufferedInputStream" "BufferedOutputStream"]
        util ["Map" "List" "Collection" "Set" "UUID" "Date" "Comparator" "Iterator"]]
    (merge (into {} (for [c lang] [c (str "java.lang." c)]))
           (into {} (for [c clj] [c (str "clojure.lang." c)]))
           (into {} (for [c math] [c (str "java.math." c)]))
           (into {} (for [c io] [c (str "java.io." c)]))
           (into {} (for [c util] [c (str "java.util." c)])))))

(defn known-classes
  "The full names of the JVM classes that exist in every program, but for the
  exceptions, which the runtime knows."
  []
  (vals class-keys))

(defn class-full-name
  "The full name, a string, of the JVM class symbol `t` names (String,
  java.util.UUID), or nil."
  [t]
  (let [s (str t)]
    (cond
      (namespace t) nil
      (class-keys s) (class-keys s)
      (re-find #"^(java|javax|clojure\.lang)\.([a-z]+\.)*[A-Z][\w$]*$" s) s
      (re-find #"^[A-Z]\w*(Exception|Error)$" s) (get p/exception-classes s (str "java.lang." s)))))

(defn- class-key
  "What identifies type `t` in a protocol's table: 'nil, the full name of a
  JVM class as a quoted symbol, or (unquoted) a defrecord/deftype name or
  any other expression, which evaluates to the type."
  [t]
  (cond
    (nil? t) (list (cc 'symbol) "nil")       ; 'nil would read as nil
    (not (symbol? t)) t
    (class-keys (name t)) (list 'quote (symbol (class-keys (name t))))
    (re-find #"^[A-Z]\w*(Exception|Error)$" (name t)) (list 'quote (symbol (str "java.lang." (name t))))
    ;; a type of the program (Point, geo/Point, geo.Point) or a JVM class
    :else (list 'clojure.core/class-key* t)))

(def ^:private interfaces
  "The Java interfaces a deftype, defrecord or reify may implement: their
  methods (the runtime calls those it knows, see RT_IMETHODS in cclj.h,
  and keeps the others unused) and the interfaces they extend."
  '{java.lang.Object {:methods [toString equals hashCode]}
    clojure.lang.IDeref {:methods [deref]}
    clojure.lang.IBlockingDeref {:methods [deref]}
    clojure.lang.IPending {:methods [isRealized]}
    clojure.lang.IFn {:methods [invoke applyTo] :extends [java.lang.Runnable java.util.concurrent.Callable]}
    clojure.lang.LispReader$Resolver {:methods [currentNS resolveClass resolveAlias resolveVar]}
    clojure.lang.Fn {}
    clojure.lang.ILookup {:methods [valAt]}
    clojure.lang.Seqable {:methods [seq]}
    clojure.lang.Counted {:methods [count]}
    clojure.lang.IPersistentCollection {:methods [count cons empty equiv] :extends [clojure.lang.Seqable]}
    clojure.lang.Associative {:methods [containsKey entryAt assoc]
                              :extends [clojure.lang.IPersistentCollection clojure.lang.ILookup]}
    clojure.lang.IPersistentMap {:methods [assocEx without]
                                 :extends [clojure.lang.Associative java.lang.Iterable clojure.lang.Counted]}
    clojure.lang.IPersistentSet {:methods [disjoin contains get]
                                 :extends [clojure.lang.IPersistentCollection clojure.lang.Counted]}
    clojure.lang.IPersistentStack {:methods [peek pop] :extends [clojure.lang.IPersistentCollection]}
    clojure.lang.IPersistentList {:extends [clojure.lang.Sequential clojure.lang.IPersistentStack]}
    clojure.lang.IPersistentVector {:methods [length assocN]
                                    :extends [clojure.lang.Associative clojure.lang.Sequential
                                              clojure.lang.IPersistentStack clojure.lang.Reversible
                                              clojure.lang.Indexed]}
    clojure.lang.ISeq {:methods [first next more] :extends [clojure.lang.IPersistentCollection]}
    clojure.lang.Sequential {}
    clojure.lang.MapEquivalence {}
    clojure.lang.Indexed {:methods [nth] :extends [clojure.lang.Counted]}
    clojure.lang.Reversible {:methods [rseq]}
    clojure.lang.Sorted {:methods [comparator entryKey seq seqFrom]}
    clojure.lang.IMeta {:methods [meta]}
    clojure.lang.IObj {:methods [withMeta] :extends [clojure.lang.IMeta]}
    clojure.lang.IHashEq {:methods [hasheq]}
    clojure.lang.IReference {:methods [alterMeta resetMeta] :extends [clojure.lang.IMeta]}
    clojure.lang.IRecord {}
    clojure.lang.IType {}
    clojure.lang.IAtom {:methods [swap reset compareAndSet]}
    clojure.lang.IAtom2 {:methods [swapVals resetVals] :extends [clojure.lang.IAtom]}
    clojure.lang.IRef {:methods [setValidator getValidator getWatches addWatch removeWatch]
                       :extends [clojure.lang.IDeref]}
    clojure.lang.IReduceInit {:methods [reduce]}
    clojure.lang.IReduce {:methods [reduce] :extends [clojure.lang.IReduceInit]}
    clojure.lang.IKVReduce {:methods [kvreduce]}
    clojure.lang.IEditableCollection {:methods [asTransient]}
    clojure.lang.IMapIterable {:methods [keyIterator valIterator]}
    clojure.lang.Named {:methods [getName getNamespace]}
    java.lang.Comparable {:methods [compareTo]}
    java.lang.Runnable {:methods [run]}
    java.util.concurrent.ThreadFactory {:methods [newThread]}
    java.util.concurrent.Callable {:methods [call]}
    java.lang.AutoCloseable {:methods [close]}
    java.io.Closeable {:extends [java.lang.AutoCloseable]}
    java.lang.Iterable {:methods [iterator forEach spliterator]}
    java.util.Iterator {:methods [hasNext next remove forEachRemaining]}
    java.util.Collection {:methods [size isEmpty contains iterator toArray add remove containsAll addAll
                                    removeAll retainAll clear stream parallelStream removeIf]
                          :extends [java.lang.Iterable]}
    java.util.Set {:extends [java.util.Collection]}
    java.util.List {:methods [get set add remove indexOf lastIndexOf listIterator subList]
                    :extends [java.util.Collection]}
    java.util.Map {:methods [size isEmpty containsKey containsValue get put remove putAll clear keySet
                             values entrySet getOrDefault forEach]}
    java.util.function.Supplier {:methods [get]}
    java.util.function.Function {:methods [apply andThen compose]}
    java.util.function.BiFunction {:methods [apply andThen]}
    java.util.function.Consumer {:methods [accept andThen]}
    java.util.function.BiConsumer {:methods [accept andThen]}
    java.util.function.Predicate {:methods [test and or negate]}
    java.util.Comparator {:methods [compare reversed thenComparing]}
    java.util.RandomAccess {}
    java.io.Serializable {}})

(def interface-methods
  "The names of the interfaces' methods: (.valAt x k) calls x's own."
  (into '#{toString equals hashCode} (mapcat :methods (vals interfaces))))

(defn- interface-name
  "The full name of the interface `sym` names (ILookup, clojure.lang.ILookup,
  Comparable), or nil for a protocol."
  [sym]
  (let [s (name sym)]
    (cond
      (namespace sym) nil
      (contains? interfaces sym) sym
      :else (some #(let [full (symbol (str % "." s))] (when (contains? interfaces full) full))
                  ["java.lang" "clojure.lang" "java.util" "java.io" "java.util.concurrent"]))))

(defn- interface-closure
  "The interfaces `names` and those they extend."
  [names]
  (loop [todo (vec names) seen #{}]
    (if-let [[n & more] (seq todo)]
      (if (seen n) (recur (vec more) seen) (recur (into (vec more) (:extends (interfaces n))) (conj seen n)))
      seen)))

(defn- impl-groups
  "Splits a body of protocol and interface names, each followed by method
  definitions, into [[name [(method [params] body...) ...]] ...]."
  [body]
  (loop [body body out []]
    (if-let [[p & more] (seq body)]
      (do (when-not (symbol? p)
            (throw (ex-info (str "Expected a protocol or interface name, found " (pr-str p)) {})))
          (let [[methods rest-body] (split-with seq? more)
                methods (map (fn [[m & tail]] (list* (if (symbol? m) (symbol (name m)) m) tail)) methods)
                ;; ns.P, as the JVM names the interface of a protocol: ns/P
                p (if (and (nil? (namespace p)) (not (interface-name p))
                           (re-find #"^[a-z][\w-]*(\.[a-z_][\w-]*)*\.[A-Z]\w*$" (name p))
                           (not (re-find #"^(java|javax|clojure\.lang)\." (name p))))
                    (let [s (name p) dot (.lastIndexOf s ".")]
                      (symbol (clojure.string/replace (subs s 0 dot) "_" "-") (subs s (inc dot))))
                    p)]
            (recur rest-body (conj out [p (vec methods)]))))
      out)))

(defn- method-fns
  "{:method (fn ...)} of method definitions; several definitions (or one with
  several arities) of a method become one multi-arity fn. `wrap` turns a
  [params body] arity into the arity used, and `of` names the type they are of."
  [of methods wrap]
  (into {}
        (for [[m defs] (group-by first methods)]
          [(keyword (name m))
           (frame-named (str (if (nil? of) "nil" of) "." (name m))
                        (list* (cc 'fn)
                               (for [[_ & tail] defs
                                     arity (if (vector? (first tail)) [tail] tail)]
                                 (wrap (first arity) (rest arity)))))])))

(defn- split-impls
  "[[protocol methods] ...] and [interfaces methods] of a type's body: the
  methods of all its interfaces together, as on the JVM, where a method
  belongs to the type."
  [body]
  (let [groups (impl-groups body)
        ifaces (for [[p ms] groups :let [full (interface-name p)] :when full] [p full ms])
        _ (doseq [[p] groups
                  :when (and (not (interface-name p)) (re-find #"\." (name p)) (not (namespace p)))]
            (throw (ex-info (str "Interface " p " is not supported (see the interfaces in cclojure.macros)") {})))
        all (interface-closure (map second ifaces))
        allowed (into '#{toString equals hashCode} (mapcat #(:methods (interfaces %)) all))]
    (doseq [[p _ ms] ifaces [m] ms :when (not (allowed m))]
      (throw (ex-info (str "Method " m " is not in interface " p " (nor in what it extends)") {})))
    [(for [[p ms] groups :when (not (interface-name p))] [p ms])
     (sort all)
     (vec (mapcat #(nth % 2) ifaces))]))

(defn- mentions? [form sym]
  (some #(= sym %) (tree-seq coll? seq form)))

(defn- mutable? [f] (some #(get (meta f) %) [:volatile-mutable :unsynchronized-mutable :mutable]))

(defn- field-arity
  "A method arity whose body sees the fields of `this` (its first parameter)
  as locals: those it mentions, and its parameters don't shadow. A mutable
  field is the instance's slot, read where it is used and changed by set!."
  [fields record?]
  (fn [params body]
    (when (empty? params)
      (throw (ex-info "A method needs a first parameter (the object itself)" {})))
    (let [t (gensym "this__")
          used (keep-indexed (fn [i f] (when (and (mentions? body f) (not (mentions? params f))) [i f])) fields)
          [slots plain] ((juxt filter remove) (comp mutable? second) used)
          body (list* (cc 'let)
                      (vec (concat (mapcat (fn [[i f]]
                                             [f (if record?
                                                  (list (cc 'field*) t (keyword (name f)))
                                                  (list (cc 'field-at*) t i))])
                                           plain)
                                   [(first params) t]))
                      body)]
      (list (into [t] (rest params))
            (if (seq slots)
              (list 'clojure.core/mutable-fields* (vec (mapcat (fn [[i f]] [f t i]) slots)) body)
              body)))))

(defn- check-fields [fields record?]
  (when-not (and (vector? fields) (every? symbol? fields))
    (throw (ex-info "Fields must be a vector of symbols" {})))
  (when record?
    (doseq [f fields :when (mutable? f)]
      (throw (ex-info (str "A record's field " f " cannot be mutable") {})))))

(defn- expand-type [kind [_ tname fields & body]]
  (check-fields fields (= kind :record))
  (let [body (drop-while #(or (keyword? %) (map? %)) body)  ; options
        record? (= kind :record)
        [protocols ifaces imethods] (split-impls body)
        wrap (field-arity fields record?)]
    (list* 'do
           (list 'clojure.core/type-fields* (vec fields))
           (list 'def tname (list (cc 'make-type*) (list 'clojure.core/qualified-sym* tname)
                                  (mapv #(keyword (name %)) fields) (if record? 0 1)))
           (list (cc 'defn) (symbol (str "->" tname)) fields (list* (cc 'new*) tname fields))
           (concat
            (when record?
              (let [m (gensym "m__")]
                [(list (cc 'defn) (symbol (str "map->" tname)) [m] (list (cc 'map->record*) tname m))]))
            (when (or (seq ifaces) (seq protocols))
              ;; a protocol implemented inline is an interface of the type, as on the JVM
              [(list (cc 'implement*) tname
                     (vec (concat (map #(list 'quote %) ifaces)
                                  (for [[p] protocols] (list 'clojure.core/protocol-iface* p))))
                     (method-fns tname imethods wrap))])
            (for [[p methods] protocols]
              (list (cc 'extend*) tname p (method-fns tname methods wrap)))
            [tname]))))

(defn expand-defrecord [form] (expand-type :record form))
(defn expand-deftype [form] (expand-type :deftype form))

(defn expand-reify
  "A type for each reify form, made the first time it runs; the methods are
  closures, so they are kept in the instance. Metadata on the form, but for
  the reader's own, is the value's, as in Clojure."
  [[_ & body :as form]]
  (let [body (drop-while map? body)
        [protocols ifaces imethods] (split-impls body)
        form-meta (not-empty (dissoc (meta form) :line :column :end-line :end-column :file))
        [ifaces imethods] (if (and form-meta (not-any? (comp '#{meta} first) imethods))
                            [(into (vec ifaces) '[clojure.lang.IObj clojure.lang.IMeta])
                             (conj (vec imethods) (list 'meta [(gensym "this__")] form-meta))]
                            [ifaces imethods])
        plain (fn [params body] (list* params body))]
    (list (cc 'reify*)
          (list (cc 'reify-type*) (list 'clojure.core/qualified-sym* (gensym "reify__"))
                (vec (concat (map #(list 'quote %) ifaces)
                             (for [[p] protocols] (list 'clojure.core/protocol-iface* p)))))
          (into {} (for [[p methods] protocols] [p (method-fns "reify" methods plain)]))
          (method-fns "reify" imethods plain))))

(defn expand-extend-type [[_ t & body]]
  (list* 'do
         (concat
          (for [[p methods] (impl-groups body)]
            (list (cc 'extend*) (class-key t) p (method-fns t methods (fn [params body] (list* params body)))))
          [nil])))

(defn expand-extend-protocol [[_ p & body]]
  (let [groups (loop [body body out []]
                 (if-let [[t & more] (seq body)]
                   (let [[methods rest-body] (split-with seq? more)]
                     (recur rest-body (conj out [t methods])))
                   out))]
    (list* 'do
           (concat (for [[t methods] groups]
                     (list* (cc 'extend-type) t p methods))
                   [nil]))))

(defn expand-extend
  "(extend Type Proto {:m f} Proto2 {...})"
  [[_ t & pairs]]
  (list* 'do (concat (for [[p m] (partition 2 pairs)]
                       (list (cc 'extend*) (class-key t) p m))
                     [nil])))

(defn expand-binding
  "Bindings of dynamic vars are thread-local: pushed onto this thread's
  bindings (a map from var name to value) and popped in a finally block."
  [[_ bindings & body]]
  (let [pairs (partition 2 bindings)
        news (map (fn [_] (gensym "new__")) pairs)]
    (list (cc 'let) (vec (mapcat (fn [n [_ v]] [n v]) news pairs))
          (list (cc 'push-thread-bindings)
                (list* (cc 'hash-map) (mapcat (fn [n [s _]] [(list 'clojure.core/var-key* s) n]) news pairs)))
          (list 'try (list* 'do body)
                (list 'finally (list (cc 'pop-thread-bindings)))))))

(defn expand-with-precision
  "(with-precision 10 :rounding FLOOR body...)"
  [[_ precision & exprs]]
  (let [rounding? (= :rounding (first exprs))
        mode (if rounding? (second exprs) 'HALF_UP)]
    (list* (cc 'binding) [(cc '*math-context*) [precision (list 'quote mode)]]
           (if rounding? (nnext exprs) exprs))))

(defn expand-with-redefs
  "Sets the roots of the vars, for all threads, and restores them."
  [[_ bindings & body]]
  (let [pairs (partition 2 bindings)
        news (map (fn [_] (gensym "new__")) pairs)
        olds (map (fn [_] (gensym "old__")) pairs)]
    (list (cc 'let) (vec (concat (mapcat (fn [n [_ v]] [n v]) news pairs)
                                 (mapcat (fn [o [s _]] [o (list 'clojure.core/var-root* s)]) olds pairs)))
          (list* 'do (map (fn [n [s _]] (list 'clojure.core/set-root!* s n)) news pairs))
          (list 'try (list* 'do body)
                (list* 'finally (map (fn [o [s _]] (list 'clojure.core/set-root!* s o)) olds pairs))))))

(defn expand-make-array
  "(make-array Type n ...): arrays of primitive types, else of any objects."
  [[_ type n & more]]
  (if (seq more)
    (let [i (gensym "i__")]
      (list (cc 'object-array)
            (list (cc 'mapv) (list 'fn* [i] (list* (cc 'make-array) type more)) (list (cc 'range) n))))
    (list (cc (get '{Byte/TYPE byte-array Short/TYPE short-array Integer/TYPE int-array Long/TYPE long-array
                     Float/TYPE float-array Double/TYPE double-array Boolean/TYPE boolean-array
                     Character/TYPE char-array} type 'object-array))
          n)))

(defn expand-into-array
  "(into-array Type coll): an array of a primitive type, else of any objects."
  [[_ type coll :as form]]
  (if (= 2 (count form))
    (list (cc 'object-array) (list (cc 'vec) type))
    (let [p (second (re-find #"^(Byte|Short|Integer|Long|Float|Double|Boolean|Character)/TYPE$" (str type)))]
      (list (cc (get {"Integer" 'int-array "Character" 'char-array} p
                     (if p (symbol (str (clojure.string/lower-case p) "-array")) 'object-array)))
            (list (cc 'vec) coll)))))

(defn- var-sym [v] (if (and (seq? v) (= 'var (first v))) (second v) v))

(def own-macros
  {'fn expand-fn
   'let expand-let
   'loop expand-loop
   'doseq expand-doseq
   'for expand-for
   'dotimes expand-dotimes
   'case expand-case
   'assert expand-assert
   'instance? expand-instance?
   'defmulti expand-defmulti
   'defmethod expand-defmethod
   'defrecord (eager expand-defrecord)
   'deftype (eager expand-deftype)
   'reify (eager expand-reify)
   'defprotocol (eager expand-defprotocol)
   'definterface expand-definterface
   'extend-type (eager expand-extend-type)
   'extend-protocol (eager expand-extend-protocol)
   'extend (eager expand-extend)
   'extends? (fn [[_ p t]] (list (cc 'extends?*) p (class-key t)))
   'lazy-seq (fn [[_ & body]] (list (cc 'lazy-seq*) (list* 'fn* [] body)))
   'delay (fn [[_ & body]] (list (cc 'delay*) (list* 'fn* [] body)))
   'lazy-cat (fn [[_ & colls]] (list* (cc 'concat) (map (fn [c] (list (cc 'lazy-seq) c)) colls)))
   'with-out-str (fn [[_ & body]]
                   (let [w (gensym "w__")]
                     (list (cc 'let) [w (list (cc 'string-writer*))]
                           (list* (cc 'binding) ['*out* w] body)
                           (list (cc 'str) w))))
   'time (fn [[_ expr]]
           (let [s (gensym "start__") r (gensym "ret__")]
             (list (cc 'let) [s (list (cc 'nano-time*)) r expr]
                   (list (cc 'prn) (list (cc 'str) "Elapsed time: "
                                         (list (cc '/) (list (cc 'double) (list (cc '-) (list (cc 'nano-time*)) s)) 1000000.0)
                                         " msecs"))
                   r)))
   'defonce (fn [[_ name expr]] (list 'def name expr))
   'vswap! (fn [[_ v f & args]] (list (cc 'vreset!) v (list* f (list (cc 'deref) v) args)))
   'locking (fn [[_ x & body]]
              (let [l (gensym "lock__")]
                (list (cc 'let) [l x]
                      (list 'monitor-enter l)
                      (list 'try (list* 'do body) (list 'finally (list 'monitor-exit l))))))
   'binding expand-binding
   'with-redefs expand-with-redefs
   'make-array expand-make-array
   'into-array expand-into-array
   'with-precision expand-with-precision
   'alter-var-root (fn [[_ v f & args]]
                     (if (and (seq? v) (= 'var (first v)))
                       (let [sym (var-sym v)]
                         ;; the root, even while this thread has a binding
                         (list 'clojure.core/set-root!* sym (list* f (list 'clojure.core/var-root* sym) args)))
                       ;; a var that is a value
                       (list* (cc 'alter-var-root*) v f args)))
   'with-local-vars (fn [[_ bindings & body]]
                      (list* (cc 'let)
                             (vec (mapcat (fn [[s init]] [s (list (cc 'local-var*) init)]) (partition 2 bindings)))
                             body))
   'future (fn [[_ & body]] (list (cc 'future-call) (list* 'fn* [] body)))
   'dosync (fn [[_ & body]] (list (cc 'sync*) (list* 'fn* [] body)))
   'sync (fn [[_ _ & body]] (list (cc 'sync*) (list* 'fn* [] body)))
   'io! (fn [[_ & body]] (list* 'do body))
   'bound-fn (fn [[_ & fntail]] (list (cc 'bound-fn*) (list* (cc 'fn) fntail)))
   'with-bindings (fn [[_ m & body]] (list (cc 'with-bindings*) m (list* 'fn* [] body)))
   'pvalues (fn [[_ & exprs]] (list* (cc 'pcalls) (map (fn [e] (list 'fn* [] e)) exprs)))
   'with-open (fn with-open [[_ bindings & body]]
                (if (empty? bindings)
                  (list* 'do body)
                  (let [[n init & more] bindings]
                    (list (cc 'let) [n init]
                          (list 'try (with-open (list* 'with-open (vec more) body))
                                (list 'finally (list '.close n)))))))
   'eprintln (fn [[_ & args]] (list* (cc 'eprintln*) args))
   '*command-line-args* nil})

(def host-macros
  "clojure.core macros whose expansions only use supported forms."
  '#{when when-not if-not cond -> ->> and or as-> some-> some->> cond-> cond->>
     comment doto when-let if-let when-some if-some when-first condp while
     declare defn defn- letfn .. memfn areduce amap})

(defn own-macro [sym]
  (when (or (nil? (namespace sym)) (= "clojure.core" (namespace sym)))
    (get own-macros (symbol (name sym)))))

(defn host-macro [sym]
  (when (or (nil? (namespace sym)) (= "clojure.core" (namespace sym)))
    (let [s (symbol (name sym))]
      (when (host-macros s)
        @(ns-resolve 'clojure.core s)))))
