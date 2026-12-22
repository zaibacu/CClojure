(ns cclojure.emit
  "Generates C from the analyzer's AST.

  Expressions are lowered to A-normal form: every intermediate value goes into
  its own C variable, which keeps Clojure's left-to-right evaluation order.
  `emit-to` compiles a node for a destination: [:return], [:assign var] or
  [:discard]. That lets `if`, `let`, `loop` and `recur` become plain C
  statements and gotos."
  (:refer-clojure :exclude [ident? deliver])
  (:require [cclojure.analyzer :as a]
            [cclojure.escape :as escape]
            [cclojure.types :as types]
            [cclojure.versions :as versions]
            [clojure.java.io :as io]
            [clojure.string :as str]))

(def ^:dynamic *ctx* nil)   ; atom, see new-ctx
(def ^:dynamic *sb* nil)    ; StringBuilder of the C function being written
(def ^:dynamic *indent* "  ")

(def ^:dynamic *debug*
  "nil, or for a --debug build what its debug symbols show: :clj, the Clojure
  source (by #line directives), or :c, the generated C."
  nil)
(def ^:private ^:dynamic *at* nil)   ; volatile: [file line] of the code being written

(defn new-ctx []
  (atom {:consts [] :const-index {} :fn-defs [] :fn-decls []
         :prim-wrappers {} :wrapper-defs [] :tmp 0}))

(declare c-string)

(def ^:private source-path
  "Absolute path of a source file, so that a debugger finds it from anywhere."
  (memoize
   (fn [file]
     (let [f (io/file file) r (io/resource file)]
       (cond (.isFile f) (.getCanonicalPath f)
             (and r (= "file" (.getProtocol r))) (.getPath (io/file r))
             :else file)))))

(defn- line [& parts]
  (when-let [[file l] (and (= :clj *debug*) *at* @*at*)]
    (.append ^StringBuilder *sb* (str "#line " l " " (c-string (source-path file)) "\n")))
  (.append ^StringBuilder *sb* ^String *indent*)
  (doseq [p parts] (.append ^StringBuilder *sb* (str p)))
  (.append ^StringBuilder *sb* "\n"))

(defmacro ^:private indented [& body]
  `(binding [*indent* (str *indent* "  ")] ~@body))

(defn- tmp [prefix]
  (str prefix "_t" (:tmp (swap! *ctx* update :tmp inc))))

;; ------------------------------------------------------------ debug builds
;;
;; Each function of a --debug build puts a frame on its thread's stack of
;; them (RT_FRAME, cclj.h), with its Clojure name, file and the line it is at,
;; which is set before whatever can throw or crash.

(defn- frame!
  "Writes the frame of the function that begins here."
  [name file l]
  (when *debug*
    (when *at* (vreset! *at* (when (and file l) [file l])))
    (line "RT_FRAME(" (c-string name) ", " (if file (c-string file) "NULL") ", " (or l 0) ");")))

(defn- at-line!
  "The code that follows is of the node's line."
  [node]
  (when-let [l (and *debug* *at* @*at* (:line node))]
    (vreset! *at* [(first @*at*) l])
    (line "fr_.line = " l ";")))

(defn- end-lines!
  "After a function: what follows is of no Clojure line."
  []
  (when (= :clj *debug*)
    (.append ^StringBuilder *sb* "#line 1 \"<generated C>\"\n")))

;; --------------------------------------------------------------- C text

(defn c-string
  "A C string literal holding the UTF-8 bytes of s."
  [^String s]
  (let [sb (StringBuilder. "\"")]
    (doseq [b (.getBytes s "UTF-8")]
      (let [c (bit-and b 0xff)]
        (cond
          (= c 34) (.append sb "\\\"")
          (= c 92) (.append sb "\\\\")
          (= c 10) (.append sb "\\n")
          (= c 9) (.append sb "\\t")
          (= c 13) (.append sb "\\r")
          (= c 63) (.append sb "\\?")          ; avoid trigraphs
          (and (>= c 32) (< c 127)) (.append sb (char c))
          :else (.append sb (format "\\%03o" c)))))
    (.append sb "\"")
    (str sb)))

(defn- byte-len [^String s] (count (.getBytes s "UTF-8")))

(def ^:private fix-max (dec (bit-shift-left 1 62)))
(def ^:private fix-min (- (bit-shift-left 1 62)))

(defn- c-int64 [n]
  (if (= n Long/MIN_VALUE) "INT64_MIN" (str "INT64_C(" n ")")))

(defn- c-double [^double d]
  (cond (Double/isNaN d) "NAN"
        (Double/isInfinite d) (if (pos? d) "INFINITY" "(-INFINITY)")
        :else (Double/toHexString d)))

;; ------------------------------------------------------------ constants

(defn- add-const!
  "Stores a C initializer expression in a constant slot; returns K[i]."
  [key init]
  (or (when key (get-in @*ctx* [:const-index key]))
      (let [i (count (:consts @*ctx*))
            ref (str "K[" i "]")]
        (swap! *ctx* #(cond-> (update % :consts conj init)
                        key (assoc-in [:const-index key] ref)))
        ref)))

(declare const-expr)

(defn- array-arg [exprs]
  (if (empty? exprs) "0, NULL" (str (count exprs) ", (V[]){" (str/join ", " exprs) "}")))

(defn const-expr [v]
  (cond
    (nil? v) "NIL"
    (true? v) "TRUE_V"
    (false? v) "FALSE_V"
    (or (instance? Long v) (instance? Integer v) (instance? Short v) (instance? Byte v))
    (let [n (long v)]
      (if (<= fix-min n fix-max)
        (str "FIX(" (c-int64 n) ")")
        (add-const! [:long n] (str "rt_from_i64(" (c-int64 n) ")"))))
    (or (instance? Double v) (instance? Float v))
    (add-const! [:double (Double/doubleToLongBits (double v))] (str "rt_from_double(" (c-double (double v)) ")"))
    (ratio? v)
    (add-const! [:ratio v] (str "rt_div(" (const-expr (num (bigint (numerator v)))) ", " (const-expr (num (bigint (denominator v)))) ")"))
    (or (instance? clojure.lang.BigInt v) (instance? java.math.BigInteger v))
    (add-const! [:big (class v) (str v)]
                (str "rt_big_lit(\"" (str/replace (str v) "-" "") "\", 10, " (if (neg? v) "true" "false") ", "
                     (if (instance? clojure.lang.BigInt v) "BIG_INT" "BIG_JAVA") ")"))
    (decimal? v)
    (add-const! [:decimal (str v)] (str "rt_dec_lit(\"" v "\")"))
    (string? v)
    (add-const! [:string v] (str "rt_str_perm(" (c-string v) ", " (byte-len v) ")"))
    (keyword? v)
    (add-const! [:keyword v] (str "rt_keyword(" (if (namespace v) (c-string (namespace v)) "NULL")
                                  ", " (c-string (name v)) ")"))
    (symbol? v)
    (add-const! [:symbol v] (str "rt_symbol(" (if (namespace v) (c-string (namespace v)) "NULL")
                                 ", " (c-string (name v)) ")"))
    (char? v)
    (if (< (int v) 128)
      (str "rt_char(" (int v) ")")
      (add-const! [:char v] (str "rt_char(" (int v) ")")))
    (instance? java.util.UUID v)
    (add-const! [:uuid v] (str "rt_uuid_new(" (c-int64 (.getMostSignificantBits ^java.util.UUID v)) ", "
                               (c-int64 (.getLeastSignificantBits ^java.util.UUID v)) ")"))
    (instance? java.util.Date v)
    (add-const! [:inst v] (str "rt_inst(" (const-expr (.getTime ^java.util.Date v)) ")"))
    (instance? java.util.regex.Pattern v)
    (add-const! [:regex (str v)] (str "rt_re_pattern(" (const-expr (str v)) ")"))
    (and (seq? v) (empty? v)) "EMPTY_V"
    (seq? v) (add-const! nil (str "rt_list_n(" (array-arg (map const-expr v)) ")"))
    (vector? v) (add-const! nil (str "rt_vector_n(" (array-arg (map const-expr v)) ")"))
    (map? v) (add-const! nil (str "rt_hash_map_n(" (array-arg (map const-expr (mapcat identity v))) ")"))
    (set? v) (add-const! nil (str "rt_hash_set_n(" (array-arg (map const-expr v)) ")"))
    ;; a JVM class in a macro's expansion (a var's :tag): a class is its name here
    (class? v) (const-expr (symbol (.getName ^Class v)))
    :else (throw (ex-info (str "Cannot emit constant: " (pr-str v)) {}))))

;; ----------------------------------------------------------- primitives

(defn- ident? [s] (re-matches #"[A-Za-z_][A-Za-z0-9_]*" s))

(defn- apply-template [c args]
  (if (ident? c)
    (str c "(" (str/join ", " args) ")")
    (reduce (fn [s [i a]] (str/replace s (str "%" (inc i)) a))
            c
            (reverse (map-indexed vector args)))))

(defn- prim-wrapper
  "Name of a static function object wrapping primitive `sym` (created once)."
  [sym {:keys [arities varargs fold]}]
  (or (get-in @*ctx* [:prim-wrappers sym])
      (let [n (count (:prim-wrappers @*ctx*))
            fname (str "pw_" n)
            oname (str "pv_" n)
            sb (StringBuilder.)]
        (binding [*sb* sb *indent* "" *at* (volatile! nil)]     ; not the lines of the fn being emitted
          (line "static V " fname "(V self, int argc, V *argv) {")
          (indented
           (line "(void)argv;")
           (frame! (str (if (namespace sym) sym (str "clojure.core/" sym))) nil nil)
           (line "switch (argc) {")
           (doseq [[n c] (sort-by key arities)]
             (line "case " n ": {"
                   (apply str (map #(str " V a" % " = argv[" % "];") (range n)))
                   (apply str (map #(str " argv[" % "] = NIL;") (range n)))
                   " return " (apply-template c (map #(str "a" %) (range n))) "; }"))
           (line "}")
           (when (or varargs fold)
             ;; argv may be the shared rt_argbuf, which user code run by the
             ;; primitive (e.g. realizing a lazy seq) would overwrite
             (line "V *args = __builtin_alloca(sizeof(V) * (argc ? argc : 1));")
             (line "for (int i = 0; i < argc; i++) { args[i] = argv[i]; argv[i] = NIL; }"))
           (cond
             varargs (line "return " varargs "(argc, args);")
             fold (do (line "if (argc > 2) { V acc = " fold "(args[0], args[1]);")
                      (line "  for (int i = 2; i < argc; i++) acc = " fold "(acc, args[i]);")
                      (line "  return acc; }")
                      (line "rt_arity_error(self, argc);"))
             :else (line "rt_arity_error(self, argc);")))
          (line "}")
          (line "static Fn " oname " = {{T_FN, 0}, " fname ", " (c-string (str (if (namespace sym) sym (str "clojure.core/" sym)))) ", 0};"))
        (let [ref (str "((V)&" oname ")")]
          (swap! *ctx* #(-> % (assoc-in [:prim-wrappers sym] ref) (update :wrapper-defs conj (str sb))))
          ref))))

;; --------------------------------------------------------------- emitter

(declare emit-expr emit-to emit-fn-create init-name deliver-value)

(def ^:dynamic *stack-alloc*
  "Whether values that never leave their function are built in its frame
  (see cclojure.escape). CCLJ_NO_STACK, set when compiling, turns it off."
  (not (System/getenv "CCLJ_NO_STACK")))

;; the function being emitted: {:id fn id :sites {site {:kind :n}}}
(def ^:dynamic *frame* nil)

;; ------------------------------------------------------- typed values

(def ^:dynamic *typed*
  "Whether values known to be longs, doubles or booleans are kept in C
  variables of those types (see cclojure.types). CCLJ_NO_TYPES, set when
  compiling, turns it off."
  (not (System/getenv "CCLJ_NO_TYPES")))

;; the typed locals of the function being emitted: cname -> type
(def ^:dynamic *ltypes* nil)

(def ^:private ctype {:long "int64_t" :double "double" :bool "bool"})

(defn- box [t e]
  (case t :long (str "rt_box_long(" e ")") :double (str "rt_from_double(" e ")") :bool (str "BOOL(" e ")")))

(defn- local-v
  "A local as a generic value: boxed if it is a typed one."
  [cname]
  (if-let [t (and *ltypes* (@*ltypes* cname))] (box t cname) cname))

(defn- declare-local! [cname t]
  (when (and t *ltypes*) (swap! *ltypes* assoc cname t)))

(defn- conv [from to e]
  (cond (= from to) e
        (and (= from :long) (= to :double)) (str "((double)" e ")")
        :else (throw (ex-info (str "typed value: " from " where " to " is wanted") {}))))

(defn- c-literal [v]
  (case (types/const-type v)
    :long (if (= v Long/MIN_VALUE) "INT64_MIN" (str "INT64_C(" v ")"))
    :double (let [d (double v)]
              (cond (Double/isNaN d) "NAN"
                    (Double/isInfinite d) (if (pos? d) "INFINITY" "(-INFINITY)")
                    :else (str "(" d ")")))
    :bool (if v "true" "false")))

(declare emit-typed spec-call node-spec)

(defn- typed-arg
  "An argument of a typed primitive: [type C expr], the expr in its own type
  when it has one, else a generic value."
  [node]
  (if-let [t (#{:long :double :bool} (:t node))]
    [t (emit-typed node t)]
    [nil (emit-expr node)]))

(defn- num2 [ta a tb b]
  (if (and (= ta :long) (= tb :long)) [a b] [(conv ta :double a) (conv tb :double b)]))

(defn- typed-prim
  "C expression of type (:t node) for a typed primitive call."
  [node]
  (let [targs (mapv typed-arg (:args node))
        t (:t node)
        c (or (:fold node) (:c node))
        bin (fn [lop dop [ta a] [tb b]]
              (let [[x y] (num2 ta a tb b)]
                (if (and (= ta :long) (= tb :long)) (str lop "(" x ", " y ")") (str "(" x " " dop " " y ")"))))
        cmp (fn [op [[ta a] [tb b]]] (let [[x y] (num2 ta a tb b)] (str "(" x " " op " " y ")")))
        un (fn [[[ta a]]] a)
        m1 (some (fn [[k f]] (when (= c (str "rt_math1(FIX(" k "), %1)")) f)) types/math1)]
    (cond
      m1 (str m1 "(" (conv (first (first targs)) :double (second (first targs))) ")")
      :else
      (case c
        ("rt_add" "rt_sub" "rt_mul")
        (let [[lop dop] ({"rt_add" ["rt_l_add" "+"] "rt_sub" ["rt_l_sub" "-"] "rt_mul" ["rt_l_mul" "*"]} c)]
          ;; a fold: left to right, each step in the type it has
          (let [[t0 e0] (first targs)]
            (first (reduce (fn [[acc ta] [tb b]]
                             [(bin lop dop [ta acc] [tb b]) (if (and (= ta :long) (= tb :long)) :long :double)])
                           [e0 t0] (rest targs)))))
        "rt_div" (let [[[ta a] [tb b]] targs] (str "(" (conv ta :double a) " / " (conv tb :double b) ")"))
        "rt_neg" (let [[[ta a]] targs] (if (= ta :long) (str "rt_l_neg(" a ")") (str "(-" a ")")))
        "rt_inc" (let [[[ta a]] targs] (if (= ta :long) (str "rt_l_add(" a ", 1)") (str "(" a " + 1.0)")))
        "rt_dec" (let [[[ta a]] targs] (if (= ta :long) (str "rt_l_sub(" a ", 1)") (str "(" a " - 1.0)")))
        "rt_abs" (let [[[ta a]] targs] (if (= ta :long) (str "rt_l_abs(" a ")") (str "fabs(" a ")")))
        "rt_lt" (cmp "<" targs) "rt_gt" (cmp ">" targs) "rt_lte" (cmp "<=" targs) "rt_gte" (cmp ">=" targs)
        "rt_numeq" (cmp "==" targs)
        "rt_eq" (let [[[ta a] [tb b]] targs]
                  (if (or (= ta tb) (not (and (#{:long :double} ta) (#{:long :double} tb))))
                    (str "(" a " == " b ")")
                    "false"))                        ; (= 1 1.0): a long and a double are not =
        "rt_zero_p" (let [[[ta a]] targs] (str "(" a " == 0)"))
        "rt_pos_p" (let [[[ta a]] targs] (str "(" a " > 0)"))
        "rt_neg_p" (let [[[ta a]] targs] (str "(" a " < 0)"))
        "rt_even_p" (str "((" (un targs) " & 1) == 0)")
        "rt_odd_p" (str "((" (un targs) " & 1) != 0)")
        "rt_quot" (let [[[_ a] [_ b]] targs] (str "rt_l_quot(" a ", " b ")"))
        "rt_rem" (let [[[_ a] [_ b]] targs] (str "rt_l_rem(" a ", " b ")"))
        "rt_mod" (let [[[_ a] [_ b]] targs] (str "rt_l_mod(" a ", " b ")"))
        "rt_to_dbl" (let [[[ta a]] targs] (conv ta :double a))
        "rt_cast_long" (let [[[ta a]] targs] (if (= ta :long) a (str "rt_d2l(" a ")")))
        "rt_math_pow" (let [[[ta a] [tb b]] targs] (str "pow(" (conv ta :double a) ", " (conv tb :double b) ")"))
        "rt_math_atan2" (let [[[ta a] [tb b]] targs] (str "atan2(" (conv ta :double a) ", " (conv tb :double b) ")"))
        "rt_math_hypot" (let [[[ta a] [tb b]] targs] (str "hypot(" (conv ta :double a) ", " (conv tb :double b) ")"))
        "rt_count" (str "rt_count_c(" (second (first targs)) ")")
        "rt_not" (let [[[ta a]] targs] (if (= ta :bool) (str "(!" a ")") (str "(!TRUTHY(" (if ta (box ta a) a) "))")))
        "rt_nil_p" (let [[[ta a]] targs] (if ta "false" (str "(" a " == NIL)")))
        "rt_some_p" (let [[[ta a]] targs] (if ta "true" (str "(" a " != NIL)")))))))

(defn emit-typed
  "Emits what computes `node`, whose type is t (or a long where t is a
  double); returns a C expression of t's C type."
  [node t]
  (let [nt (:t node)]
    (case (:op node)
      :const (conv (types/const-type (:val node)) t (c-literal (:val node)))
      :local (conv nt t (:cname node))
      :prim-call (let [e (typed-prim node) v (tmp "n")]
                   (at-line! node)
                   (line (ctype nt) " " v " = " e ";")
                   (conv nt t v))
      :invoke (conv nt t (spec-call node (node-spec node)))
      (let [v (tmp "n")]
        (line (ctype t) " " v ";")
        (emit-to node [:assign v t])
        v))))

(defn- frame-site
  "The C storage of node's site, if the node is built in the frame."
  [node]
  (when-let [site (:site node)]
    (when (get-in *frame* [:sites site])
      (str "st_" (:id *frame*) "_" site))))

(defn- site-decl [id site {:keys [kind n]}]
  (str "_Alignas(16) char st_" id "_" site "["
       (case kind :fn "RT_FN_AT_SIZE" :vector "RT_VECTOR_AT_SIZE" :map "RT_AMAP_AT_SIZE")
       "(" n ")];"))

(defn- clear-unread!
  "Before a tail call: the frame's values the call cannot see are dropped,
  so the frame, which C no longer replaces with the callee's, keeps nothing
  alive (a lazy seq's head) for as long as the call runs."
  [node]
  (doseq [site (sort (keys (:sites *frame*)))
          :when (not (contains? (:reads node) site))]
    (line "__builtin_memset(st_" (:id *frame*) "_" site ", 0, sizeof st_" (:id *frame*) "_" site ");")))

(defn- global-ref
  "C lvalue of a global; records references to library globals so the
  program can include their headers."
  [node]
  (when-let [ns (:lib-ns node)]
    (when-not (= ns (:unit-ns @*ctx*))
      (swap! *ctx* update :lib-refs (fnil conj #{}) [ns (:cname node)])))
  (when-let [ns (:user-ns node)]
    (when-not (= ns (:unit-ns @*ctx*))
      (swap! *ctx* update :user-refs (fnil conj #{}) ns)))
  (:cname node))

(defn- c-ns-ref
  "Records a use of a C function declared in namespace `ns`, whose header the
  current module must then include."
  [ns]
  (when (and ns (not= ns (:unit-ns @*ctx*)))
    (swap! *ctx* update :user-refs (fnil conj #{}) ns)))

(defn- fill [template x] (.replace ^String template "%" ^String x))

(defn- deliver [dest expr]
  (case (first dest)
    :return (line "return " expr ";")
    :assign (line (second dest) " = " expr ";")
    :discard (when-not (re-matches #"[A-Za-z_][A-Za-z0-9_\[\]]*|NIL|TRUE_V|FALSE_V|EMPTY_V|FIX\(.*\)" expr)
               (line "(void)" expr ";"))))

;; ------------------------------------------- versions compiled for types

(declare emit-spec-body spec-call)

(defn- ensure-spec
  "{:name :ret}: the C name of a version of `fnode` compiled for its
  arguments being of `types` (nil: generic), and the type of its result
  (nil: generic); or nil if there is no such version (see cclojure.versions)."
  [fnode types]
  (when fnode
    (let [key [(:id fnode) types]]
      (if (contains? (:specs @*ctx*) key)
        (get-in @*ctx* [:specs key])
        (let [spec (when-let [v (versions/version fnode types)]
                     (assoc v :name (str (:id fnode) "__s" (count (:specs @*ctx*))) :fnode fnode))]
          (swap! *ctx* assoc-in [:specs key] spec)
          (when spec
            (swap! *ctx* update :pending-specs (fnil conj []) spec))
          spec)))))

(defn- node-spec
  "The version a call node can call directly, or nil."
  [node]
  (when-let [types (:spec-types node)]
    (ensure-spec (versions/callee (:fn node)) types)))

(defn- unbox [t e]
  (case t :long (str "rt_to_i64(" e ")") :double (str "rt_to_double(" e ")") :bool (str "TRUTHY(" e ")") e))

(defn- spec-call
  "A call of a version; returns a C variable of the type of its result.
  Where the call can only reach that function (a local; the function being
  emitted, calling itself), a plain C call. A global that is never redefined
  is checked for being defined yet, any other for still holding the fn the
  version was compiled from: if not, the call is made as usual."
  [node {:keys [name ret fnode]}]
  (let [global? (= :global (:op (:fn node)))
        stable? (versions/stable? fnode)
        own? (and global? stable? (= (:id fnode) (:fn-id *frame*)))
        f (cond own? "self"
                global? (let [v (tmp "f")] (line "V " v " = " (emit-expr (:fn node)) ";") v)
                :else (emit-expr (:fn node)))
        targs (mapv (fn [a t] (if t [t (emit-typed a t)] [nil (emit-expr a)])) (:args node) (:spec-types node))
        r (tmp "v")
        call (str name "(" f (apply str (map #(str ", " (second %)) targs)) ")")
        rtype (if ret (ctype ret) "V")]
    (at-line! node)
    (if (or own? (not global?))
      (line rtype " " r " = " call ";")
      (do
        (line rtype " " r ";")
        (line "if (" (if stable?
                       (str "__builtin_expect(" f " != NIL, 1)")
                       (str "IS_OBJ(" f ") && " f "->tag == T_FN && ((Fn *)" f ")->code == " (:id fnode))) ") {")
        (line "  " r " = " call ";")
        (line "} else {")
        (doseq [[i [t e]] (map-indexed vector targs)]
          (line "  rt_argbuf[" i "] = " (if t (box t e) e) ";"))
        (line "  " r " = " (unbox ret (str "rt_call(" f ", " (count targs) ", " (if (seq targs) "rt_argbuf" "NULL") ")")) ";")
        (line "}")))
    r))

(defn- musttail?
  "Whether a call in tail position is made a jump that leaves this frame
  (musttail): from a fn of FnCode's signature (a typed version's is not), not
  in a debug build (its frames are popped on return), and the call reads no
  value in the frame it leaves."
  [node]
  (and (:generic *frame*) (not *debug*)
       (not-any? #(contains? (:sites *frame*) %) (:reads node))))

(defn- tail-call!
  "Emits node, a call in tail position, as a jump (rt_tailcall,
  rt_apply_tail) and returns true; nil for any other call. A call of a typed
  version keeps it where the frame holds no values (C makes that call a jump
  itself)."
  [node]
  (when (musttail? node)
    (let [argbuf! (fn [args]
                    (doseq [[i a] (map-indexed vector args)] (line "rt_argbuf[" i "] = " a ";"))
                    (if (seq args) "rt_argbuf" "NULL"))]
      (cond
        (and (= :invoke (:op node)) (<= (count (:args node)) 64)
             (not (and (some #{:long :double} (:spec-types node)) (empty? (:sites *frame*)) (node-spec node))))
        (let [f (emit-expr (:fn node))
              args (mapv emit-expr (:args node))]
          (at-line! node)
          (let [buf (argbuf! args)]
            (clear-unread! node)
            (line "RT_MUSTTAIL return rt_tailcall(" f ", " (count args) ", " buf ");"))
          true)

        (and (= :prim-call (:op node)) (= "rt_apply_n" (:varargs node)) (not (frame-site node))
             (<= 2 (count (:args node)) 65))
        (let [[f & args] (mapv emit-expr (:args node))]
          (c-ns-ref (:c-ns node))
          (at-line! node)
          (let [buf (argbuf! args)]
            (clear-unread! node)
            (line "RT_MUSTTAIL return rt_apply_tail(" f ", " (count args) ", " buf ");"))
          true)))))

(defn- call-expr
  "C expression for a call node whose arguments are already atoms."
  [node]
  (case (:op node)
    :prim-call
    (let [args (mapv emit-expr (:args node))
          st (frame-site node)]
      (c-ns-ref (:c-ns node))
      (at-line! node)
      (cond
        st (str (case (:varargs node) "rt_vector_n" "rt_vector_at(" "rt_map_lit_n" "rt_amap_at(")
                st ", " (array-arg args) ")")
        (:fold node) (reduce (fn [acc a] (str (:fold node) "(" acc ", " a ")")) args)
        (:varargs node) (str (:varargs node) "(" (array-arg args) ")")
        ;; nth at a long index the compiler keeps in a C variable: unboxed
        (and (= "rt_nth_fast" (:c node)) (= :local (:op (second (:args node))))
             *ltypes* (= :long (@*ltypes* (:cname (second (:args node))))))
        (str "rt_nth_l(" (first args) ", " (:cname (second (:args node))) ")")
        :else (apply-template (:c node) args)))
    :invoke
    (if-let [spec (node-spec node)]
      (let [r (spec-call node spec)] (if (:ret spec) (box (:ret spec) r) r))
    (let [f (emit-expr (:fn node))
          args (mapv emit-expr (:args node))]
      (at-line! node)
      (if (<= (count args) 64)
        (do (doseq [[i a] (map-indexed vector args)]
              (line "rt_argbuf[" i "] = " a ";"))
            (str "rt_call(" f ", " (count args) ", " (if (seq args) "rt_argbuf" "NULL") ")"))
        (str "rt_call(" f ", " (array-arg args) ")"))))))

(defn emit-expr
  "Emits the statements computing `node`; returns a C expression for its value
  that is cheap and side-effect free (a variable or a constant)."
  [node]
  (case (:op node)
    :const (const-expr (:val node))
    :local (local-v (:cname node))
    :global (if (:dynamic node)
              ;; this thread's binding, if any, else the root
              (str "rt_dyn_get(" (const-expr (symbol (:name node))) ", " (global-ref node) ")")
              (global-ref node))
    :var
    (let [t (tmp "var")]
      (line "V " t " = rt_var_new(&" (global-ref node) ", " (const-expr (symbol (:name node))) ", "
            (if (:dynamic node) 1 0) ");")
      t)
    :late-global
    (let [{:keys [ns sym]} node
          info (get-in @a/*state* [:ns-globals ns sym])
          self? (= ns (:unit-ns @*ctx*))
          entry? (= ns (:entry-ns @a/*state*))]
      (if-not info
        "NIL"
        (do (when-not self?
              (swap! *ctx* update :late-refs (fnil conj #{}) [(when-not entry? ns) (:cname info)])
              (when-not entry? (line (init-name ns) "();")))
            (if (:dynamic info)
              (str "rt_dyn_get(" (const-expr (symbol (:name info))) ", " (:cname info) ")")
              (:cname info)))))
    :prim-val (do (c-ns-ref (:c-ns (:spec node)))
                  (prim-wrapper (:sym node) (:spec node)))
    :c-expr
    (let [from (:from (a/c-types (:type node)))
          t (when from (tmp "v"))]
      (at-line! node)
      (if from
        (line "V " t " = " (fill from (str "(" (:code node) ")")) ";")
        (line "(void)(" (:code node) ");"))
      (line "if (rt_c_pending) rt_c_rethrow();")
      (or t "NIL"))
    (:prim-call :invoke)
    (if-let [ty (#{:long :double :bool} (:t node))]
      (box ty (emit-typed node ty))
      (let [e (call-expr node) t (tmp "v")]
        (line "V " t " = " e ";")
        t))
    :throw
    (let [e (emit-expr (:expr node))]
      (at-line! node)
      (line "rt_throw(" e ");")
      "NIL")
    :fn (emit-fn-create node)
    (let [t (tmp "r")]
      (line "V " t " = NIL;")
      (emit-to node [:assign t])
      t)))

(defn- emit-try [node dest]
  (let [res (tmp "try")
        h (tmp "h")
        fin (:finally node)
        pending (tmp "pend")
        has-pending (tmp "haspend")
        dispatch (fn []
                   (let [ex (tmp "ex")]
                     (line "V " ex " = rt_exc;")
                     (doseq [[i {:keys [class cname body]}] (map-indexed vector (:catches node))]
                       (line (if (zero? i) "" "} else ") "if (rt_exc_matches(" ex ", " (c-string class) ")) {")
                       (indented
                        (line "V " cname " = " ex ";")
                        (emit-to body [:assign res])))
                     (if (seq (:catches node))
                       (line "} else {")
                       (line "{"))
                     (indented
                      (if fin
                        (do (line has-pending " = 1;") (line pending " = " ex ";"))
                        (line "rt_throw(" ex ");")))
                     (line "}")))]
    (line "volatile V " res " = NIL;")
    (when fin
      (line "volatile V " pending " = NIL;")
      (line "volatile int " has-pending " = 0;"))
    (line "{")
    (indented
     (line "rt_handler " h ";")
     (line "rt_push_handler(&" h ");")
     (line "if (!RT_SETJMP(" h ".jb)) {")
     (indented
      (emit-to (:body node) [:assign res])
      (line "rt_pop_handler(&" h ");"))
     (line "} else {")
     (indented
      (if fin
        (let [h2 (tmp "h")]
          (line "rt_handler " h2 ";")
          (line "rt_push_handler(&" h2 ");")
          (line "if (!RT_SETJMP(" h2 ".jb)) {")
          (indented (dispatch) (line "rt_pop_handler(&" h2 ");"))
          (line "} else {")
          (indented (line has-pending " = 1;") (line pending " = rt_exc;"))
          (line "}"))
        (dispatch)))
     (line "}"))
    (line "}")
    (when fin
      (emit-to fin [:discard])
      (line "if (" has-pending ") rt_throw(" pending ");"))
    (deliver dest res)))

(defn emit-to [node dest]
  (case (:op node)
    :if
    (let [test (:test node)
          c (if (= :bool (:t test)) (emit-typed test :bool) (str "TRUTHY(" (emit-expr test) ")"))]
      (line "if (" c ") {")
      (indented (emit-to (:then node) dest))
      (line "} else {")
      (indented (emit-to (:else node) dest))
      (line "}"))

    :do
    (do (doseq [s (:statements node)] (emit-to s [:discard]))
        (emit-to (:ret node) dest))

    (:let :loop)
    (do (doseq [[cname init] (:bindings node)]
          (if-let [t (get (:ltypes node) cname)]
            (do (line (ctype t) " " cname " = " (emit-typed init t) ";")
                (declare-local! cname t))
            (line "V " cname " = " (emit-expr init) ";")))
        (when (= :loop (:op node)) (line (:label node) ": ;"))
        (emit-to (:body node) dest))

    :recur
    (let [tts (or (:ttypes node) (repeat nil))
          vals (mapv (fn [a t] (if t (emit-typed a t) (emit-expr a))) (:args node) tts)
          tmps (mapv (fn [v t] (let [tv (tmp "rc")] (line (if t (ctype t) "V") " " tv " = " v ";") tv)) vals tts)]
      (doseq [[target t] (map vector (:targets node) tmps)]
        (line target " = " t ";"))
      ;; another thread may be waiting to collect
      (line "RT_POLL();")
      (line "goto " (:label node) ";"))

    :letfn
    (let [created (mapv (fn [[cname fnode]]
                          (let [free (:order @(:free fnode))]
                            (line "V " cname " = rt_make_fn(" (:id fnode) ", " (c-string (:name fnode)) ", " (count free) ");")
                            [cname fnode free]))
                        (:bindings node))]
      (doseq [[cname fnode free] created]
        (swap! *ctx* update :pending-fns (fnil conj []) fnode)
        (doseq [[i v] (map-indexed vector free)]
          (line "FN_FREE(" cname ", " i ") = " (local-v v) ";")))
      (emit-to (:body node) dest))

    :def
    (do (when (and (:init node) (not (contains? (:static-defs @*ctx*) (:cname node))))
          (line (global-ref node) " = " (emit-expr (:init node)) ";"))
        (deliver dest "NIL"))

    :throw
    (let [e (emit-expr (:expr node))]
      (at-line! node)
      (line "rt_throw(" e ");"))

    :set-global
    (let [v (emit-expr (:val node))]
      (line (global-ref node) " = " v ";")
      (deliver dest v))

    :try (emit-try node dest)

    (:prim-call :invoke)
    (if (#{:long :double :bool} (:t node))
      (deliver-value dest node)
      (when-not (and (= :return (first dest)) (tail-call! node))
        (let [e (call-expr node)]
          (when (and (= :return (first dest)) (seq (:sites *frame*))) (clear-unread! node))
          (deliver dest e))))

    (deliver-value dest node)))

(defn- deliver-value
  "Delivers node's value to dest, in dest's type ([:assign var type]) or as
  a generic value."
  [dest node]
  (let [want (get dest 2)
        t (#{:long :double :bool} (:t node))]
    (cond
      want (deliver dest (emit-typed node want))
      (and t (= :discard (first dest))) (line "(void)" (emit-typed node t) ";")
      :else (deliver dest (emit-expr node)))))

;; ------------------------------------------------------------ functions

(defn- emit-fn-body [node]
  (let [{node :node sites :sites} (if *stack-alloc* (escape/analyze-fn node) {:node node :sites {}})
        sb (StringBuilder.)
        free (:order @(:free node))]
    (binding [*sb* sb *indent* "" *at* (volatile! nil) *frame* {:id (:id node) :fn-id (:id node) :sites sites :generic true}
              *ltypes* (atom {})]
      (when (and (:file node) (:line node)) (vreset! *at* [(:file node) (:line node)]))
      (line "static V " (:id node) "(V self, int argc, V *argv) {")
      (indented
       (line "(void)self; (void)argv;")
       (doseq [[site info] (sort sites)] (line (site-decl (:id node) site info)))
       (frame! (:frame-name node) (:file node) (:line node))
       (line "RT_POLL();")
       (doseq [[i v] (map-indexed vector free)]
         (line "V " v " = FN_FREE(self, " i ");"))
       (when (:self node)
         (line "V " (:self node) " = self;"))
       (let [arities (sort-by (fn [a] [(if (:rest a) 1 0) (count (:params a))]) (:arities node))
             arities (if *typed* (map #(types/infer-arity % nil false) arities) arities)]
         (doseq [{:keys [params rest label body ptypes ptags]} arities]
           (line (if rest
                   (str "if (argc >= " (count params) ") {")
                   (str "if (argc == " (count params) ") {")))
           (indented
            (doseq [[i p] (map-indexed vector params)]
              (let [hint (types/hint-types (get ptags i))
                    t (get ptypes p)
                    arg (str "argv[" i "]")]
                ;; ^long / ^double: converted as (long x) / (double x) would
                (cond
                  (= t :long) (line "int64_t " p " = rt_to_i64(rt_cast_long(" arg "));")
                  (= t :double) (line "double " p " = rt_to_double(rt_to_dbl(" arg "));")
                  (= hint :long) (line "V " p " = rt_cast_long(" arg ");")
                  (= hint :double) (line "V " p " = rt_to_dbl(" arg ");")
                  :else (line "V " p " = " arg ";"))
                (declare-local! p t)))
            (when rest
              (line "V " rest " = rt_list_from_array(argc - " (count params) ", argv + " (count params) ");"))
            ;; drop the caller's references so lazy seq heads are not retained
            (line "for (int i_ = 0; i_ < argc; i_++) argv[i_] = NIL;")
            (line label ": ;")
            (emit-to body [:return]))
           (line "}")))
       (at-line! node)
       (line "rt_arity_error(self, argc);"))
      (line "}")
      (end-lines!))
    (swap! *ctx* #(-> %
                      (update :fn-decls conj (str "static V " (:id node) "(V self, int argc, V *argv);"))
                      (update :fn-defs conj (str sb))))))

(defn- emit-spec-body
  "A version of one arity of a fn compiled for typed parameters:
  <ret> name(V self, <param types>), self giving the closure's values."
  [{:keys [name fnode arity sites ret]}]
  (let [sb (StringBuilder.)
        free (:order @(:free fnode))
        {:keys [params label body ptypes]} arity
        cparams (str/join ", " (cons "V self" (for [p params] (str (if-let [t (get ptypes p)] (ctype t) "V") " " p))))]
    (binding [*sb* sb *indent* "" *at* (volatile! nil) *frame* {:id name :fn-id (:id fnode) :sites sites} *ltypes* (atom {})]
      (when (and (:file fnode) (:line fnode)) (vreset! *at* [(:file fnode) (:line fnode)]))
      (line "static " (if ret (ctype ret) "V") " " name "(" cparams ") {")
      (indented
       (line "(void)self;")
       (doseq [[site info] (sort sites)] (line (site-decl name site info)))
       (frame! (:frame-name fnode) (:file fnode) (:line fnode))
       (line "RT_POLL();")
       (doseq [p params] (declare-local! p (get ptypes p)))
       (doseq [[i v] (map-indexed vector free)]
         (line "V " v " = FN_FREE(self, " i ");"))
       (when (:self fnode)
         (line "V " (:self fnode) " = self;"))
       (line label ": ;")
       (emit-to body (if ret [:return nil ret] [:return])))
      (line "}")
      (end-lines!))
    (swap! *ctx* #(-> %
                      (update :fn-decls conj (str "static " (if ret (ctype ret) "V") " " name "(" cparams ");"))
                      (update :fn-defs conj (str sb))))))

(defn- flush-pending-fns []
  (loop []
    (let [{fns :pending-fns specs :pending-specs} @*ctx*]
      (when (or (seq fns) (seq specs))
        (swap! *ctx* assoc :pending-fns [] :pending-specs [])
        ;; a version for types makes the closures the generic body makes: once each
        (doseq [f fns :when (not (contains? (:emitted @*ctx*) (:id f)))]
          (swap! *ctx* update :emitted (fnil conj #{}) (:id f))
          (emit-fn-body f))
        (doseq [sp specs] (emit-spec-body sp))
        (recur)))))

(defn emit-fn-create [node]
  (let [free (:order @(:free node))
        t (tmp "fn")
        st (frame-site node)]
    (swap! *ctx* update :pending-fns (fnil conj []) node)
    (line "V " t " = " (if st (str "rt_make_fn_at(" st ", ") "rt_make_fn(")
          (:id node) ", " (c-string (:name node)) ", " (count free) ");")
    (doseq [[i v] (map-indexed vector free)]
      (line "FN_FREE(" t ", " i ") = " (local-v v) ";"))
    t))

;; --------------------------------------------------------------- program

(defn header-name [ns] (str (a/ns-c-prefix ns) ".h"))
(defn c-name [ns] (str (a/ns-c-prefix ns) ".c"))
(defn init-name [ns]
  (if-let [p (get a/lib-prefixes ns)]
    (str "clj_init_" p)
    (str "init_" (a/ns-c-prefix ns))))

(defn- ns-order
  "Library namespaces in initialization order (clojure.core first)."
  [nss]
  (sort-by (fn [ns] [(if (= ns "clojure.core") 0 1) ns]) nss))

(defn- emit-tops [items]
  (vec (map-indexed
        (fn [i node]
          (let [sb (StringBuilder.)
                name (str "top_" i)]
            (binding [*sb* sb *indent* "" *at* (volatile! nil) *ltypes* (atom {})]
              (line "static void " name "(void) {")
              (indented
               (frame! (str (:unit-ns @*ctx*) " (top level)") (:top-file node) (:top-line node))
               (emit-to (if *typed* (types/infer node {}) node) [:discard]))
              (line "}")
              (end-lines!))
            (flush-pending-fns)
            [name (str sb)]))
        items)))

(defn- emit-body-sections
  "Constants, prototypes, primitive wrappers, `extra` (global definitions),
  functions and top-level forms, in an order where everything is declared
  before use."
  [out tops extra]
  (let [{:keys [consts fn-decls fn-defs wrapper-defs]} @*ctx*]
    (binding [*sb* out *indent* ""]
      (line "static V K[" (max 1 (count consts)) "];")
      (line "")
      (doseq [d fn-decls] (line d))
      (line "")
      (doseq [w wrapper-defs] (.append ^StringBuilder out ^String w))
      (line "")
      (doseq [x extra] (line x))
      (line "")
      (doseq [d fn-defs] (.append ^StringBuilder out ^String d) (line ""))
      (doseq [[_ body] tops] (.append ^StringBuilder out ^String body))
      (line "")
      (line "static void init_constants(void) {")
      (indented (doseq [[i c] (map-indexed vector consts)] (line "K[" i "] = " c ";")))
      (line "}")
      (line ""))))

(defn- c-wrapper-proto [{:keys [wrapper params]}]
  (str "V " wrapper "(" (if (empty? params) "void" (str/join ", " (map #(str "V a" %) (range (count params))))) ")"))

(defn- c-decl-of [type name]
  (let [c (:c (a/c-types type))]
    (str c (if (str/ends-with? c "*") "" " ") name)))

(defn- c-call-body
  "Body that calls C function (or pointer) `f` with arguments a0.. converted
  from Clojure values, and converts its result. The C function runs in a
  blocking region (other threads may collect meanwhile), unless a parameter
  or the result is a Clojure `value`, which C may use to call the runtime."
  [f ret params]
  (let [conv (map-indexed (fn [i t] (str "  " (c-decl-of t (str "c" i)) " = "
                                         (fill (:to (a/c-types t)) (str "a" i)) ";\n"))
                          params)
        call (str f "(" (str/join ", " (map #(str "c" %) (range (count params)))) ")")
        ret-c (:c (a/c-types ret))
        void? (= "void" ret-c)
        blocking? (not-any? #{"V"} (map (comp :c a/c-types) (cons ret params)))]
    (str (apply str conv)
         (when blocking? "  rt_blocking_enter();\n")
         (if void? (str "  " call ";\n") (str "  " (c-decl-of ret "r") " = " call ";\n"))
         (when blocking?
           (str "  rt_blocking_leave();\n"
                (apply str (map #(str "  RT_KEEP(a" % ");\n") (range (count params))))))
         ;; a callback may have thrown while C ran
         "  if (rt_c_pending) rt_c_rethrow();\n"
         (if void? "  return NIL;\n" (str "  return " (fill (:from (a/c-types ret)) "r") ";\n")))))

(defn- c-wrapper
  "Definition of the function that calls C function `c-name`, converting its
  arguments from and its result to Clojure values."
  [{:keys [c-name ret params file line] :as d}]
  ;; C compiler errors (say, an undeclared function) point at the c/defn
  (str (c-wrapper-proto d) " {\n"
       (when *debug*
         (str "  RT_FRAME(" (c-string (str "C function " c-name)) ", " (if file (c-string (str file)) "NULL") ", " (or line 0) ");\n"))
       (when (and file line) (str "#line " line " " (c-string (str file)) "\n"))
       (c-call-body c-name ret params)
       "}"))

(defn- c-invoker-proto [{:keys [base params]}]
  (str "V " base "__invoke(V fp" (apply str (map #(str ", V a" %) (range (count params)))) ")"))

(defn- c-callback-defs
  "Trampolines, frame and table of a callback type declared with
  cclojure.c/defcallback: C calls trampoline i, which runs the function bound
  to slot i."
  [{:keys [base name ret params slots]}]
  (let [ret-c (:c (a/c-types ret))
        void? (= "void" ret-c)
        to (:to (a/c-types ret))
        n (count params)
        cparams (str/join ", " (map-indexed (fn [i t] (c-decl-of t (str "a" i))) params))
        cparams (if (empty? cparams) "void" cparams)
        args (str/join ", " (map #(str "a" %) (range n)))
        frame (str base "__frame")]
    (str/join
     "\n"
     (concat
      [(str "struct " frame " {" (apply str (map-indexed (fn [i t] (str " " (c-decl-of t (str "a" i)) ";")) params))
            (when-not void? (str " " (c-decl-of ret "ret") ";"))
            (when (and void? (zero? n)) " char unused;") " };")
       (str "static void " base "__call(V f, void *p) {")
       (str "  struct " frame " *fr = p;")]
      (for [[i t] (map-indexed vector params)]
        (str "  rt_argbuf[" i "] = " (fill (:from (a/c-types t)) (str "fr->a" i)) ";"))
      [(let [call (str "rt_call(f, " n ", " (if (pos? n) "rt_argbuf" "NULL") ")")]
         (if void? (str "  (void)" call ";") (str "  fr->ret = " (fill to call) ";")))
       "}"
       (str "static " (c-decl-of ret (str base "__run")) "(int slot" (apply str (map-indexed (fn [i t] (str ", " (c-decl-of t (str "a" i)))) params)) ") {")
       (str "  struct " frame " fr = {" (str/join ", " (or (seq (concat (map #(str "a" %) (range n)) (when-not void? ["0"]))) ["0"])) "};")
       (str "  rt_c_invoke(&" base "__cb, slot, " base "__call, &fr);")
       (if void? "}" (str "  return fr.ret;\n}"))]
      (for [i (range slots)]
        (str "static " (c-decl-of ret (str base "__t" i)) "(" cparams ") { "
             (if void? "" "return ") base "__run(" i (if (pos? n) ", " "") args "); }"))
      ;; calling a C function pointer of this type from Clojure
      [(str "V " base "__invoke(V fp" (apply str (map #(str ", V a" %) (range n))) ") {")
       (str "  " (c-decl-of ret (str "(*fn)(" cparams ")")) " = (" ret-c " (*)(" cparams "))rt_c_fn_pointer(fp);")
       (str (c-call-body "fn" ret params) "}")]
      [(str "static V " base "__fns[" slots "];")
       (str "static void *const " base "__trampolines[" slots "] = {"
            (str/join ", " (map #(str "(void *)" base "__t" %) (range slots))) "};")
       (str "CallbackTable " base "__cb = {" (c-string name) ", " slots ", " base "__fns, " base "__trampolines};")]))))

(defmacro ^:private with-versions
  "Runs body with the functions of the unit `items` known to calls."
  [items stable & body]
  `(binding [versions/*unit* (when *typed* (versions/unit ~items ~stable *stack-alloc*))
             types/*callee* versions/callee
             types/*call-type* versions/call-type]
     ~@body))

(defn emit-ns-unit
  "C module of program namespace `ns`. Returns {:c text :h text-or-nil}.

  items:    analyzed top-level nodes in execution order
  globals:  analyzer infos of the namespace's globals
  requires: program namespaces it requires (initialized first, in order)
  entry?:   the entry namespace gets main() instead of a header;
            main is the C name of its -main, if any
  stable:   cnames of the globals the program never redefines
            (see cclojure.versions)"
  [{:keys [ns items globals requires entry? entry-shared? main c-includes c-defs c-cb-defs stable]}]
  (with-versions items stable
   (binding [*ctx* (new-ctx)]
    (swap! *ctx* assoc :unit-ns ns)
    (let [tops (emit-tops items)
          {:keys [lib-refs user-refs late-refs]} @*ctx*
          lib-nss (ns-order (distinct (map first lib-refs)))
          user-nss (distinct (concat requires (sort user-refs)))
          globals (sort-by :id globals)
          out (StringBuilder.)]
      (binding [*sb* out *indent* ""]
        (line "/* Generated by cclojure: " ns " */")
        (line "#include \"cclj.h\"")
        (doseq [h (distinct c-includes)]
          (line "#include " (if (str/starts-with? h "<") h (str "\"" h "\""))))
        (doseq [n lib-nss] (line "#include \"" (header-name n) "\""))
        (doseq [n user-nss] (line "#include \"" (header-name n) "\""))
        (line "#include <math.h>")
        ;; requiring-resolve: a namespace initialized on first use, not first
        (doseq [n (sort (distinct (keep first late-refs)))] (line "void " (init-name n) "(void);"))
        (doseq [c (sort (distinct (map second late-refs)))] (line "extern V " c ";"))
        ;; before the functions made of those used as values
        (doseq [d c-defs] (line (c-wrapper-proto d) ";"))
        (doseq [d c-cb-defs]
          (line "extern CallbackTable " (:base d) "__cb;")
          (line (c-invoker-proto d) ";"))
        (line ""))
      (emit-body-sections out tops
                          (doall
                           (for [g globals]
                             (str (if (and (or (and entry? (not entry-shared?)) (:private g)) (not (:shared g))) "static " "") "V " (:cname g) " = NIL;"))))
      (binding [*sb* out *indent* ""]
        (if entry?
          (line "static void program(void) {")
          (do (line "void " (init-name ns) "(void) {")
              (line "  static int done;")
              (line "  if (done) return;")
              (line "  done = 1;")))
        (indented
         (doseq [n lib-nss] (line (init-name n) "();"))
         ;; the entry namespace (required by one loaded through requiring-resolve)
         ;; is the program's, initialized first
         (doseq [n user-nss :when (not= n (:entry-ns @a/*state*))] (line (init-name n) "();"))
         (line "rt_gc_add_root(K, sizeof K);")
         (doseq [g globals] (line "rt_gc_add_root(&" (:cname g) ", sizeof(V));"))
         ;; requiring-resolve of a symbol known at run time finds them here
         (when-let [pub (and (:dynamic-resolve @a/*state*) (seq (remove :private globals)))]
           (line "{")
           (line "  static const char *const names[] = {" (str/join ", " (map #(c-string (str (:sym %))) pub)) "};")
           (line "  static V *const cells[] = {" (str/join ", " (map #(str "&" (:cname %)) pub)) "};")
           (line "  rt_register_vars(" (c-string ns) ", " (count pub) ", names, cells);")
           (line "}"))
         ;; library globals can be rebound (with-redefs, set!)
         (doseq [[_ cname] (sort lib-refs)] (line "rt_gc_add_root(&" cname ", sizeof(V));"))
         (line "init_constants();")
         (doseq [[name _] tops] (line name "();"))
         (when (and entry? main)
           (line "rt_apply_n(2, (V[]){" main ", rt_command_line_args});")))
        (line "}")
        (when entry?
          (line "")
          (line "int main(int argc, char **argv) { return rt_main(argc, argv, program); }"))
        ;; last: their #line directives renumber everything after them
        (doseq [d c-cb-defs] (line "") (line (c-callback-defs d)))
        (doseq [d c-defs] (line "") (line (c-wrapper d))))
      {:c (str out)
       :h (when (or (not entry?) entry-shared?)
            (let [guard (str "CCLJ_NS_" (str/upper-case (a/ns-c-prefix ns)) "_H")
                  h (StringBuilder.)]
              (binding [*sb* h *indent* ""]
                (line "/* Generated by cclojure: " ns " */")
                (line "#ifndef " guard)
                (line "#define " guard)
                (line "#include \"cclj.h\"")
                (line "")
                (doseq [g globals :when (or (not (:private g)) (:shared g))] (line "extern V " (:cname g) ";"))
                (doseq [d c-defs] (line (c-wrapper-proto d) ";  /* calls " (:c-name d) " */"))
                (doseq [d c-cb-defs]
                  (line "extern CallbackTable " (:base d) "__cb;  /* callback type " (:name d) " */")
                  (line (c-invoker-proto d) ";"))
                (line "")
                (line "void " (init-name ns) "(void);")
                (line "")
                (line "#endif"))
              (str h)))}))))

(defn- static-fn-def?
  "A def whose value is a closed fn can be a statically initialized object,
  which no init code references, so the linker can drop it when unused."
  [node defined-twice]
  (and (= :def (:op node))
       (= :fn (:op (:init node)))
       (empty? (:order @(:free (:init node))))
       (not (defined-twice (:cname node)))))

(defn emit-library-unit
  "C source and header of library namespace `ns`, given its analyzed top-level
  items. Returns {:c text :h text}."
  [ns items]
  (with-versions items #{}                     ; a program may redefine any
   (binding [*ctx* (new-ctx)]
    (swap! *ctx* assoc :unit-ns ns)
    (let [defs (filter #(= :def (:op %)) items)
          defined-twice (set (for [[c n] (frequencies (map :cname defs)) :when (> n 1)] c))
          statics (filter #(static-fn-def? % defined-twice) defs)
          _ (swap! *ctx* assoc :static-defs (set (map :cname statics)))
          static-lines (vec (for [d statics]
                              (let [f (:init d) obj (str (:cname d) "__obj")]
                                (swap! *ctx* update :pending-fns (fnil conj []) f)
                                (str "static Fn " obj " = {{T_FN, 0}, " (:id f) ", " (c-string (:name f)) ", 0};\n"
                                     "V " (:cname d) " = (V)&" obj ";"))))
          dynamic (remove (comp (:static-defs @*ctx*) :cname) defs)
          dyn-cnames (distinct (map :cname dynamic))
          tops (emit-tops (remove #(contains? (:static-defs @*ctx*) (:cname %)) items))
          _ (flush-pending-fns)
          deps (ns-order (distinct (map first (:lib-refs @*ctx*))))
          out (StringBuilder.)]
      (binding [*sb* out *indent* ""]
        (line "/* Generated by cclojure: " ns " */")
        (line "#include \"cclj.h\"")
        (line "#include \"" (header-name ns) "\"")
        (doseq [d deps] (line "#include \"" (header-name d) "\""))
        (line "#include <math.h>")
        (line ""))
      (emit-body-sections out tops (concat static-lines (map #(str "V " % " = NIL;") dyn-cnames)))
      (binding [*sb* out *indent* ""]
        (line "void " (init-name ns) "(void) {")
        (indented
         (line "static int done;")
         (line "if (done) return;")
         (line "done = 1;")
         (doseq [d deps] (line (init-name d) "();"))
         (line "rt_gc_add_root(K, sizeof K);")
         (doseq [c dyn-cnames] (line "rt_gc_add_root(&" c ", sizeof(V));"))
         (line "init_constants();")
         (doseq [[name _] tops] (line name "();")))
        (line "}"))
      (let [guard (str "CCLJ_" (str/upper-case (str/replace ns "." "_")) "_H")
            h (StringBuilder.)]
        (binding [*sb* h *indent* ""]
          (line "/* Generated by cclojure: " ns " */")
          (line "#ifndef " guard)
          (line "#define " guard)
          (line "#include \"cclj.h\"")
          (line "")
          (doseq [c (distinct (map :cname defs))] (line "extern V " c ";"))
          (line "")
          (line "void " (init-name ns) "(void);")
          (line "")
          (line "#endif"))
        {:c (str out) :h (str h)})))))

;; ------------------------------------------------------------ library C API

(def ^:private c-types
  "Type hint -> {:c C type of a parameter, :ret C type of a result,
  :in C expr -> V, :out V expr -> C, :fail value returned on failure}."
  (let [long {:c "int64_t" :in #(str "rt_from_i64(" % ")") :out #(str "rt_to_i64(" % ")") :fail "0"}
        int {:c "int32_t" :in #(str "rt_from_i64(" % ")") :out #(str "rt_lib_to_i32(" % ")") :fail "0"}
        dbl {:c "double" :in #(str "rt_from_double(" % ")") :out #(str "rt_to_double(" % ")") :fail "0.0"}
        bool {:c "bool" :in #(str "BOOL(" % ")") :out #(str "TRUTHY(" % ")") :fail "false"}
        string {:c "const char *" :ret "char *" :in #(str "(" % " ? rt_str_cstr(" % ") : NIL)")
                :out #(str "rt_lib_to_cstr(" % ")") :fail "NULL"}]
    {'long long 'Long long 'java.lang.Long long
     'int int 'Integer int 'java.lang.Integer int
     'double dbl 'Double dbl 'java.lang.Double dbl
     'boolean bool 'Boolean bool 'java.lang.Boolean bool
     'String string 'java.lang.String string
     'pointer {:c "void *" :in #(str "rt_c_from_pointer(" % ")") :out #(str "rt_c_pointer(" % ")") :fail "NULL"}
     ;; :c is <prefix>_handle (see export-signature); a result is a new handle
     ;; the host owns, an argument a live handle the host lends
     'handle {:handle true :in #(str "rt_handle_get(" % ")") :fail "NULL"}
     'void {:ret "void" :out #(str "(void)" %)}}))

(def ^:private c-keywords
  #{"auto" "break" "case" "char" "const" "continue" "default" "do" "double" "else" "enum"
    "extern" "float" "for" "goto" "if" "inline" "int" "long" "register" "restrict" "return"
    "short" "signed" "sizeof" "static" "struct" "switch" "typedef" "union" "unsigned" "void"
    "volatile" "while" "bool" "true" "false" "self" "argc" "argv" "f"})

(defn c-ident
  "A readable C identifier for a Clojure name: valid-name? -> valid_name_p."
  [s]
  (let [m (apply str (map (fn [c]
                            (cond (and (< (int c) 128) (or (Character/isLetterOrDigit c) (= c \_))) (str c)
                                  (= c \-) "_" (= c \?) "_p" (= c \!) "_bang" (= c \*) "_star"
                                  (= c \>) "_gt" (= c \<) "_lt" (= c \=) "_eq" (= c \+) "_plus"
                                  :else (format "_x%02X" (int c))))
                          (str s)))]
    (if (re-matches #"[0-9].*" m) (str "_" m) m)))

(defn- export-error [ex msg]
  (throw (ex-info (str "Cannot export " (:ns ex) "/" (:sym ex) ": " msg)
                  {:cclojure/error true :line (:line ex) :file (:file ex)})))

(defn- c-type [ex tag what]
  (or (get c-types tag)
      (export-error ex (if tag
                         (str "unsupported type hint ^" tag " on " what
                              " (use long, int, double, boolean, String, pointer or handle" (when (= what "the result") ", or void") ")")
                         (str "the type of " what " needs a hint such as ^long, ^double, ^boolean or ^String")))))

(defn- prefixed-type
  "A type of the library with this prefix: handle's C type is <prefix>_handle."
  [prefix t]
  (if (:handle t)
    (let [c (str prefix "_handle")]
      (assoc t :c c :out #(str "(" c ")rt_handle_new(" % ")")))
    t))

(defn export-signature
  "C signature of an ^:export def: {:name :ret :params [{:name :type}] ...}."
  [prefix ex]
  (let [c-type (fn [ex tag what] (prefixed-type prefix (c-type ex tag what)))
        arglists (let [a (:arglists ex)] (if (and (seq? a) (= 'quote (first a))) (second a) a))
        _ (when-not (= 1 (count arglists))
            (export-error ex (if (seq arglists)
                               "only functions with a single arity can be exported"
                               "only functions (defn) can be exported")))
        params (first arglists)
        _ (when (some #{'&} params) (export-error ex "variadic functions cannot be exported"))
        _ (when-not (every? symbol? params)
            (export-error ex "parameters of exported functions must be plain symbols (no destructuring)"))
        ret-tag (or (:tag (meta params)) (:tag ex))
        ret (c-type ex ret-tag "the result")
        _ (when-not (:out ret) (export-error ex "void is only valid as a result type"))
        cname (let [e (:export ex)]
                (if (string? e) e (str prefix "_" (c-ident (:sym ex)))))
        _ (when-not (re-matches #"[A-Za-z_][A-Za-z0-9_]*" cname)
            (export-error ex (str "\"" cname "\" is not a C identifier")))
        pnames (reduce (fn [acc p]
                         (let [n (c-ident p)
                               n (if (or (c-keywords n) (some #{n} acc)) (str n "_" (count acc)) n)]
                           (conj acc n)))
                       [] params)]
    (assoc ex
           :c-name cname
           :ret ret
           :params (mapv (fn [p n]
                           (let [t (c-type ex (:tag (meta p)) (str "parameter " p))]
                             (when-not (:in t) (export-error ex "void is only valid as a result type"))
                             {:name n :type t}))
                         params pnames))))

(defn- c-decl [ret params-str name]
  (let [r (or (:ret ret) (:c ret))]
    (str r (if (str/ends-with? r "*") "" " ") name "(" params-str ")")))

(defn- params-str [params]
  (if (empty? params)
    "void"
    (str/join ", " (for [{:keys [name type]} params]
                     (let [t (:c type)] (str t (if (str/ends-with? t "*") "" " ") name))))))

(defn uses-handles?
  "Whether the signatures of a library's exports take or return handles."
  [sigs]
  (boolean (some :handle (mapcat #(cons (:ret %) (map :type (:params %))) sigs))))

(defn emit-lib-api
  "The C API of a library: {:h public header, :c wrappers}.
  sigs: export-signature results; init-nss: namespaces to initialize, in order."
  [{:keys [prefix sigs init-nss header-include]}]
  (let [guard (str (str/upper-case prefix) "_H")
        h (StringBuilder.)
        c (StringBuilder.)]
    (binding [*sb* h *indent* ""]
      (line "/* Generated by cclojure: C API of the " prefix " library. */")
      (line "#ifndef " guard)
      (line "#define " guard)
      (line "")
      (line "#include <stdbool.h>")
      (line "#include <stdint.h>")
      (line "")
      (line "#ifdef __cplusplus")
      (line "extern \"C\" {")
      (line "#endif")
      (line "")
      (line "/* Every function may be called from any thread; calls are serialized.")
      (line "   The first call initializes the library (runs its namespaces' top-level")
      (line "   forms); " prefix "_init does that explicitly.")
      (line "")
      (line "   If a call throws, it returns 0, 0.0, false or NULL and")
      (line "   " prefix "_last_error() describes the exception (\"class: message\");")
      (line "   after a call that returns normally it is NULL. Strings returned by the")
      (line "   library are malloc'd and owned by the caller (free with " prefix "_free);")
      (line "   string arguments are copied, and NULL stands for nil. */")
      (line "")
      (line "/* Returns 0 on success, -1 if initialization threw. */")
      (line "int " prefix "_init(void);")
      (line "const char *" prefix "_last_error(void);")
      (line "void " prefix "_free(void *p);")
      (when (uses-handles? sigs)
        (line "")
        (line "/* A Clojure value, which stays alive until the handle is released.")
        (line "   Every handle a function returns is the caller's: release it once with")
        (line "   " prefix "_release_handle (any thread may). NULL stands for nil. */")
        (line "typedef struct " prefix "_handle_s *" prefix "_handle;")
        (line "void " prefix "_release_handle(" prefix "_handle h);"))
      (doseq [s sigs]
        (line "")
        (line "/* " (:ns s) "/" (:sym s)
              (when-let [d (:doc s)] (str "\n   " (str/replace (str/trim d) #"\s*\n\s*" "\n   ")))
              " */")
        (line (c-decl (:ret s) (params-str (:params s)) (:c-name s)) ";"))
      (line "")
      (line "#ifdef __cplusplus")
      (line "}")
      (line "#endif")
      (line "")
      (line "#endif"))
    (binding [*sb* c *indent* ""]
      (line "/* Generated by cclojure: wrappers of the " prefix " library's C API. */")
      (line "#include \"cclj.h\"")
      (doseq [ns (distinct (concat init-nss (map :ns sigs)))]
        (line "#include \"" (header-name ns) "\""))
      (line "#include \"" header-include "\"")
      (line "#include <stdlib.h>")
      (line "")
      (line "static void lib_init(void) {")
      (indented (doseq [ns init-nss] (line (init-name ns) "();")))
      (line "}")
      (line "")
      (line "int " prefix "_init(void) { return rt_lib_call(NULL, NULL, lib_init) ? 0 : -1; }")
      (line "const char *" prefix "_last_error(void) { return rt_lib_error(); }")
      (line "void " prefix "_free(void *p) { free(p); }")
      (when (uses-handles? sigs)
        (line "void " prefix "_release_handle(" prefix "_handle h) { rt_handle_release(h); }"))
      (doseq [{:keys [c-name ret params cname] :as s} sigs]
        (let [frame (str c-name "__frame")
              void? (= "void" (:ret ret))
              rtype (or (:ret ret) (:c ret))]
          (line "")
          ;; arguments and result live in the host's frame as C values; the
          ;; call itself runs inside rt_lib_call
          (line "struct " frame " {"
                (str/join " " (for [{:keys [name type]} params] (str (:c type) " " name ";")))
                (when-not void? (str " " rtype " ret;"))
                (when (and void? (empty? params)) " char unused;")
                " };")
          (line "static void " c-name "__call(void *p) {")
          (indented
           (line "struct " frame " *f = p;")
           (doseq [[i {:keys [name type]}] (map-indexed vector params)]
             (line "rt_argbuf[" i "] = " ((:in type) (str "f->" name)) ";"))
           (let [call (str "rt_call(" cname ", " (count params) ", rt_argbuf)")]
             (if void?
               (line ((:out ret) call) ";")
               (line "f->ret = " ((:out ret) call) ";"))))
          (line "}")
          (line (c-decl ret (params-str params) c-name) " {")
          (indented
           (line "struct " frame " f = {" (str/join ", " (or (seq (concat (map :name params) (when-not void? [(:fail ret)]))) ["0"])) "};")
           (line "if (!rt_lib_call(" c-name "__call, &f, lib_init)) return" (if void? "" (str " " (:fail ret))) ";")
           (when-not void? (line "return f.ret;")))
          (line "}"))))
    {:h (str h) :c (str c)}))
