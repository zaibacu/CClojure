(ns cclojure.fuzz
  "Differential fuzzing: random Clojure programs, run on the JVM (here, by
  eval) and compiled by cclojure, must print the same. Each program is a
  list of independent expressions, each printing one line: its value
  (pr-str), or the class of what it threw. A failing program is shrunk by
  test.check to a small one, which is written to fuzz-failures/.

    clojure -M:fuzz                      100 programs of 40 expressions
    clojure -M:fuzz -n 500 --forms 60    more and longer
    clojure -M:fuzz --seed 42            the programs of an earlier run
    clojure -M:fuzz --sanitize           built with ASan and UBSan
    clojure -M:fuzz --release            built with ThinLTO

  The expressions are typed (integers, numbers, booleans, strings,
  collections, anything) so that most do something rather than throw, and
  use only what cclojure supports: arithmetic with its overflow and
  division edges, bit operations, BigInt, ratios and doubles, strings,
  vectors, lists, maps, sets, sorted collections, transients, lazy seqs,
  let and fn, and hashing."
  (:require [cclojure.compiler :as c]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

;; ------------------------------------------------------------ generators
;; A generator of kind k, with n integer locals (x0..x{n-1}) in scope and
;; depth d left. Memoized, as the kinds refer to each other: each is built
;; once, lazily.

(declare g)

(defn- call [f & args] (apply list f args))
(defn- calls
  "A generator of (f a b ...) whose arguments come from the generators, or
  are the values given."
  [f & args]
  (gen/fmap #(apply call f %)
            (apply gen/tuple (map #(if (gen/generator? %) % (gen/return %)) args))))

(defn- local [n] (gen/fmap #(symbol (str "x" %)) (gen/choose 0 (dec n))))

(def ^:private edge-longs
  [0 1 -1 2 3 7 -8 31 32 63 64 100 255 256 65536 2147483647 -2147483648
   4294967296 9007199254740993 'Long/MAX_VALUE 'Long/MIN_VALUE])

(def ^:private int-leaf
  (gen/frequency [[4 gen/small-integer]
                  [3 (gen/elements edge-longs)]
                  [1 gen/large-integer]]))

(def ^:private small-nat (gen/choose 0 6))

(def ^:private double-leaf
  (gen/elements [0.0 -0.0 0.1 1.5 -2.25 3.0 1e300 -1e-300 1e16 123456.789
                 ##NaN ##Inf ##-Inf]))

(def ^:private str-leaf
  (gen/elements ["" "a" "abc" "Hello, World" "ąčę" "日本語" "😀x" "a,b,,c"
                 "  pad  " "line\nbreak" "\"q\"" "42" "-7" "aAbB"]))

(def ^:private kw-leaf (gen/elements [:a :b :c :k/ns :long-keyword]))

(defn- gen* [k n d]
  (let [sub (fn [k'] (if (pos? d) (g k' n (dec d)) (gen/return nil)))   ; unused at d 0
        i (sub :int) b (sub :bool) s (sub :str) ic (sub :ints) cl (sub :coll)
        a (sub :any) nm (sub :num) m (sub :map)
        sc (gen/one-of [i nm b s kw-leaf])
        leaf (case k
               :int (if (pos? n) (gen/one-of [int-leaf (local n)]) int-leaf)
               :num (gen/one-of [int-leaf double-leaf
                                 (gen/elements ['1/3 '-7/2 '12345678901234567890N '2N])])
               :bool (gen/elements [true false])
               :str str-leaf
               :ints (gen/fmap vec (gen/vector gen/small-integer 0 6))
               :coll (gen/fmap vec (gen/vector gen/small-integer 0 6))
               :map (gen/fmap (fn [kvs] (into {} kvs))
                              (gen/vector (gen/tuple kw-leaf gen/small-integer) 0 4))
               :any (gen/one-of [int-leaf str-leaf kw-leaf (gen/return nil)
                                 (gen/elements [true false])]))]
    (if (<= d 0)
      leaf
      (gen/frequency
       [[2 leaf]
        [8
         (gen/one-of
          (case k
            :int
            (concat
             (for [f '[+ - * quot rem mod max min unchecked-add unchecked-subtract
                       unchecked-multiply bit-and bit-or bit-xor bit-and-not
                       bit-shift-left bit-shift-right unsigned-bit-shift-right
                       bit-test compare]]
               (calls f i i))
             (for [f '[inc dec - unchecked-negate unchecked-inc bit-not abs long
                       Long/bitCount Long/numberOfTrailingZeros]]
               (calls f i))
             [(calls 'count cl) (calls 'count s) (calls 'int i)
              (calls 'long nm) (calls 'int nm)
              (calls 'reduce '+ 0 ic) (calls 'apply 'max 0 ic)
              (calls 'hash a) (calls 'hash cl) (calls 'hash m)
              (calls 'if b i i)
              (gen/fmap (fn [[v body]] (list 'let [(symbol (str "x" n)) v] body))
                        (gen/tuple i (g :int (inc n) (dec d))))
              (gen/fmap (fn [[c' dflt]] (list 'or (list 'first c') dflt)) (gen/tuple ic i))
              (gen/fmap (fn [[c' idx]] (list 'nth c' idx)) (gen/tuple ic (gen/choose -1 7)))
              (gen/fmap (fn [[c' x]] (list 'get c' x 0)) (gen/tuple m kw-leaf))
              (gen/fmap (fn [[n' c']] (list 'loop ['i n' 'acc 0]
                                            (list 'if (list '<= 'i 0) 'acc
                                                  (list 'recur (list 'dec 'i) (list '+ 'acc c')))))
                        (gen/tuple small-nat i))])
            :num
            (concat
             (for [f '[+ - * / quot rem mod max min +' *' -']] (calls f nm nm))
             (for [f '[double inc dec abs numerator-safe double-math rationalize-safe float]]
               (case f
                 double-math (gen/fmap (fn [[m x]] (list m (list 'double x)))
                                       (gen/tuple (gen/elements '[Math/abs Math/floor Math/sqrt Math/ceil Math/round]) nm))
                 numerator-safe (gen/fmap #(list 'if (list 'ratio? %) (list 'numerator %) %) nm)
                 rationalize-safe (gen/fmap #(list 'if (list 'integer? %) % (list 'double %)) nm)
                 (calls f nm)))
             [(calls 'Math/pow nm (gen/elements [0 1 2 0.5 -1]))
              (calls 'bigint i) (calls 'Double/parseDouble (gen/elements ["1.5" "-0" "1e10" "NaN"]))
              (calls 'Long/parseLong s)
              (calls 'reduce '+ 0 ic)])
            :bool
            (concat
             (for [f '[= not= < <= > >= ==]] (calls f nm nm))
             (for [f '[zero? pos? neg? even? odd?]] (calls f i))
             (for [f '[nil? string? coll? vector? map? seq? keyword? number? integer? ratio?
                       double? some?]]
               (calls f a))
             [(calls '= cl cl) (calls '= m m) (calls '= a a) (calls 'identical? kw-leaf kw-leaf)
              (calls 'empty? cl) (calls 'contains? m kw-leaf) (calls 'contains? ic i)
              (calls 'not b) (calls 'and b b) (calls 'or b b)
              (calls 'boolean (gen/fmap #(list 'some 'even? %) ic))
              (calls 'every? (gen/elements '[odd? pos? even?]) ic)
              (calls 'str/includes? s s) (calls 'str/starts-with? s s) (calls 'str/blank? s)
              (calls 'NaN?-safe nm)])
            :str
            (concat
             ;; str of a lazy seq is its class and hash on the JVM: str only scalars
            [(calls 'str sc sc) (calls 'str m) (calls 'pr-str a) (calls 'pr-str cl)
              (calls 'str nm) (calls 'str i)
              (calls 'subs s (gen/choose -1 4)) (calls 'subs s (gen/choose 0 3) (gen/choose 0 5))
              (calls 'str/upper-case s) (calls 'str/lower-case s) (calls 'str/trim s)
              (calls 'str/reverse s) (calls 'str/capitalize s)
              (calls 'str/join (gen/elements ["" "," " - "]) ic)
              (calls 'str/replace s (gen/elements ["a" "," "日"]) (gen/elements ["" "XY" "ą"]))
              (calls 'str/split s (gen/elements [#"," #"\s+" #"b"]))
              (calls 'name kw-leaf) (calls 'namespace-safe kw-leaf)
              (calls 'format (gen/elements ["%d" "<%5d>" "%x" "%-4d|" "%08d"]) i)
              (calls 'format (gen/elements ["%s" "%.3f" "%10.2f" "%e"]) (gen/one-of [double-leaf i]))
              (calls 'apply 'str (gen/fmap #(list 'reverse %) s))
              (calls 'str/join (gen/fmap #(list 'map 'char %) (gen/fmap #(list 'map (list 'fn ['c] (list '+ 97 (list 'mod 'c 26))) %) ic)))
              (calls 'Long/toString i (gen/elements [2 16 36]))
              (calls 'Long/toHexString i)
              (calls 'if b s s)])
            (:ints)
            (concat
             (for [f '[reverse sort distinct dedupe rest vec seq butlast]] (calls f ic))
             (for [f '[take drop take-last drop-last]] (calls f small-nat ic))
             [(calls 'range small-nat) (calls 'range (gen/choose -3 3) (gen/choose -3 9))
              (calls 'range (gen/choose -3 3) (gen/choose -3 9) (gen/elements [1 2 -1 3]))
              (calls 'map (gen/elements '[inc dec - unchecked-negate]) ic)
              (calls 'filter (gen/elements '[even? odd? pos? neg? zero?]) ic)
              (calls 'remove (gen/elements '[even? odd? pos?]) ic)
              (calls 'take-while (gen/elements '[even? odd? pos?]) ic)
              (calls 'drop-while (gen/elements '[even? odd? pos?]) ic)
              (calls 'concat ic ic) (calls 'interleave ic ic) (calls 'map '+ ic ic)
              (calls 'map-indexed '+ ic) (calls 'reductions '+ ic)
              (calls 'mapcat (gen/return '(fn [x] [x x])) ic)
              (calls 'keep (gen/return '(fn [x] (when (odd? x) (* x 10)))) ic)
              (calls 'cons i ic) (calls 'conj ic i) (calls 'into [] ic) (calls 'into '() ic)
              (calls 'sort-by '- ic) (calls 'sort '> ic) (calls 'vals m) (calls 'keys (gen/fmap #(list 'zipmap % %) ic))
              (calls 'subvec (gen/fmap #(list 'vec %) ic) (gen/choose 0 3))
              (calls 'persistent! (gen/fmap #(list 'reduce 'conj! (list 'transient []) %) ic))
              (calls 'persistent! (gen/fmap (fn [[v x]] (list 'assoc! (list 'transient v) 0 x)) (gen/tuple (gen/fmap vec (gen/vector gen/small-integer 1 4)) i)))
              (calls 'assoc (gen/fmap vec (gen/vector gen/small-integer 0 4)) (gen/choose 0 4) i)
              (calls 'pop (gen/fmap vec (gen/vector gen/small-integer 0 3)))
              (gen/fmap (fn [[v body]] (list 'map (list 'fn [(symbol (str "x" n))] body) v))
                        (gen/tuple ic (g :int (inc n) (dec d))))
              (calls 'shuffle-free-sort (gen/fmap #(list 'set %) ic))
              (calls 'into (gen/return '(sorted-set)) ic)
              (calls 'flatten (gen/fmap #(list 'partition-all 2 %) ic))
              (calls 'if b ic ic)])
            :coll
            [ic m (sub :ints) str-leaf
             (calls 'set ic) (calls 'hash-set i i i) (calls 'disj (gen/fmap #(list 'set %) ic) i)
             (calls 'frequencies ic) (calls 'group-by (gen/elements '[even? odd? pos?]) ic)
             (calls 'partition (gen/choose 1 3) ic) (calls 'partition-all (gen/choose 1 3) ic)
             (calls 'partition-by (gen/elements '[even? pos?]) ic)
             (calls 'split-at small-nat ic) (calls 'zipmap ic ic) (gen/fmap #(list 'zipmap % '(repeat 0)) ic)
             (calls 'into (gen/return '(sorted-map)) (gen/fmap #(list 'zipmap % (list 'map 'str %)) ic))
             (calls 'seq m) (calls 'list a a) (calls 'vector a a a) (calls 'vector nm nm)
             (calls 'select-keys m (gen/vector kw-leaf 0 3))
             (calls 'merge m m) (calls 'merge-with '+ m m)
             (calls 'update m kw-leaf '(fnil inc 0))
             (calls 'assoc-in m (gen/vector kw-leaf 1 2) i)
             (calls 'get-in (gen/fmap #(list 'assoc-in {} [:a :b] %) i) (gen/vector kw-leaf 0 3))
             (calls 'map-entry-safe m)
             (calls 'conj (gen/elements ['(list) [] #{} {}]) (gen/fmap vec (gen/vector (gen/one-of [int-leaf kw-leaf]) 2 2)))
             (calls 'sort-by 'str (gen/vector (gen/one-of [int-leaf str-leaf kw-leaf]) 0 5))
             (calls 'if b cl cl)]
            :map
            [(calls 'assoc m kw-leaf i) (calls 'dissoc m kw-leaf) (calls 'merge m m)
             (calls 'zipmap (gen/vector kw-leaf 0 4) ic) (calls 'update-vals-safe m)
             (calls 'into (gen/return '(sorted-map)) m)
             (calls 'reduce-kv-safe m)]
            :any
            [i nm b s cl m (sub :ints)
             (calls 'first cl) (calls 'last cl) (calls 'second cl) (calls 'peek (gen/fmap #(list 'vec %) ic))
             (calls 'get m kw-leaf) (calls 'get cl small-nat) (calls 'find m kw-leaf)
             (calls 'some (gen/return '(fn [x] (when (> x 2) x))) ic)
             (gen/fmap (fn [[k' m']] (list k' m')) (gen/tuple kw-leaf m)) (calls 'max-key '- i i)
             (calls 'if b a a) (calls 'when b a)
             (calls 'try-throw a)]))]]))))

;; helpers named above that are not core functions, expanded here
(def ^:private rewrites
  {'NaN?-safe (fn [x] (list 'let ['v x] '(and (double? v) (Double/isNaN v))))
   'namespace-safe (fn [x] (list 'str (list 'namespace x)))
   'shuffle-free-sort (fn [x] (list 'sort x))
   'map-entry-safe (fn [x] (list 'mapv '(fn [[k v]] [k v]) (list 'sort-by 'key x)))
   'update-vals-safe (fn [x] (list 'update-vals x 'inc))
   'reduce-kv-safe (fn [x] (list 'reduce-kv '(fn [acc k v] (assoc acc v k)) {} x))
   'try-throw (fn [x] (list 'try (list 'throw (list 'ex-info "boom" {:v x}))
                            '(catch clojure.lang.ExceptionInfo e (ex-data e))))})

(defn- expand [form]
  (cond
    (and (seq? form) (rewrites (first form))) (expand (apply (rewrites (first form)) (rest form)))
    (seq? form) (apply list (map expand form))
    (vector? form) (mapv expand form)
    (map? form) (into {} (map (fn [[k v]] [(expand k) (expand v)]) form))
    :else form))

(def g (memoize (fn [k n d] (gen/fmap expand (gen* k n d)))))

(def form-gen
  (gen/frequency [[3 (g :int 0 3)] [2 (g :num 0 3)] [2 (g :bool 0 3)] [2 (g :str 0 3)]
                  [3 (g :ints 0 3)] [3 (g :coll 0 3)] [1 (g :map 0 3)] [2 (g :any 0 3)]]))

;; --------------------------------------------------------------- running

(defn- line [form]
  (list 'println (list 'try (list 'pr-str form)
                       '(catch Throwable e (str "EX " (.getName (class e)))))))

(defn program-text [forms]
  (str "(ns fuzz.prog (:require [clojure.string :as str]))\n\n(defn -main []\n"
       (str/join (for [f forms] (str "  " (pr-str (line f)) "\n")))
       "  (flush))\n"))

(defn jvm-output
  "What the expressions print on the JVM, each line its own eval, so that a
  form the compiler would reject does not stop the others."
  [forms]
  (let [ns (create-ns (gensym "fuzz.jvm"))]
    ;; as cclojure prints maps: clojure.main would print #:k{:a 1}
    (binding [*ns* ns *print-namespace-maps* false]
      (refer-clojure)
      (alias 'str 'clojure.string)
      (with-out-str
        (doseq [f forms]
          (try (eval (line f))
               (catch Throwable e (println "EVAL-FAILED" (.getName (class e))))))))))

(defn- run-with-timeout [exe ms]
  (let [p (.start (doto (ProcessBuilder. ^java.util.List [exe]) (.redirectErrorStream false)))
        out (future (slurp (.getInputStream p)))
        err (future (slurp (.getErrorStream p)))]
    (if (.waitFor p ms java.util.concurrent.TimeUnit/MILLISECONDS)
      {:exit (.exitValue p) :out @out :err @err}
      (do (.destroyForcibly p) {:exit :timeout :out "" :err ""}))))

(def ^:dynamic *opts* {})

(defn native-output [forms dir]
  (let [src (io/file dir "prog.clj")
        exe (str (io/file dir "prog"))]
    (spit src (program-text forms))
    (try
      (let [program (c/compile-program (str src) {:no-deps true})]
        (c/build-c (c/write-program program (str dir "/prog_c/prog.c")) exe
                   (merge (select-keys program [:native :libs]) *opts*))
        (run-with-timeout exe 30000))
      (catch Exception e {:exit :compile :out "" :err (.getMessage e)}))))

(defn check [forms dir]
  (let [expected (jvm-output forms)]
    (if (str/includes? expected "EVAL-FAILED")
      {:ok true :skip true}            ; not valid Clojure: the generator's mistake
      (let [{:keys [exit out err]} (native-output forms dir)]
        {:ok (and (= exit 0) (= out expected))
         :expected expected :actual out :exit exit :err err}))))

(defn- first-diff [a b]
  (let [as (str/split-lines a) bs (str/split-lines b)]
    (first (keep-indexed (fn [i [x y]] (when (not= x y) [i x y]))
                         (map vector (concat as (repeat "<none>")) (take (max (count as) (count bs)) (concat bs (repeat "<none>"))))))))

(defn -main [& args]
  (let [opt (fn [k dflt] (if-let [v (second (drop-while #(not= k %) args))] (parse-long v) dflt))
        n (opt "-n" 100)
        nforms (opt "--forms" 40)
        seed (opt "--seed" (System/currentTimeMillis))
        opts (cond-> {}
               (some #{"--sanitize"} args) (assoc :sanitize true)
               (some #{"--release"} args) (assoc :release true))
        dir (str (java.nio.file.Files/createTempDirectory "cclj-fuzz" (make-array java.nio.file.attribute.FileAttribute 0)))
        last-check (atom nil)
        prop (prop/for-all [forms (gen/vector form-gen 1 nforms)]
               (let [r (binding [*opts* opts] (check forms dir))]
                 (reset! last-check [forms r])
                 (:ok r)))
        _ (println "seed" seed "-" n "programs of up to" nforms "expressions" (if (seq opts) (pr-str opts) ""))
        result (tc/quick-check n prop :seed seed :max-size 50
                               :reporter-fn (fn [{:keys [type num-tests]}]
                                              (when (and (= type :trial) (zero? (mod num-tests 10)))
                                                (println " " num-tests "programs") (flush))
                                              (when (= type :shrink-step) (print ".") (flush))))]
    (if (:pass? result)
      (do (println "all" n "programs agree") (shutdown-agents) (System/exit 0))
      (let [[forms] (get-in result [:shrunk :smallest])
            r (binding [*opts* opts] (check forms dir))
            out-dir (io/file "fuzz-failures") _ (.mkdirs out-dir)
            base (io/file out-dir (str "seed-" seed))
            [i e a] (first-diff (:expected r) (:actual r))]
        (spit (str base ".clj") (program-text forms))
        (spit (str base ".expected") (:expected r))
        (spit (str base ".actual") (str (:actual r) (when (not= 0 (:exit r)) (str "\n[exit " (:exit r) "]\n" (:err r)))))
        (println "\nFAILED, shrunk to" (count forms) "expression(s):")
        (doseq [f forms] (println " " (pr-str f)))
        (when i (println "  line" (inc i) "\n    JVM:    " e "\n    native: " a))
        (when (not= 0 (:exit r)) (println "  exit" (:exit r) "\n" (:err r)))
        (println "written to" (str base ".clj") "(.expected, .actual)")
        (shutdown-agents)
        (System/exit 1)))))
