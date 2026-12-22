(ns cclojure.analyzer
  "Turns (macroexpanded) Clojure forms into an AST of maps keyed by :op.

  Every local gets a unique C name. Each fn node records, in its :free atom,
  the outer locals it closes over (closure conversion), so the emitter can
  copy them into the function object when it is created."
  (:require [cclojure.macros :as m]
            [cclojure.prims :as p]
            [clojure.java.io :as io]
            [clojure.string :as str]))

(def ^:dynamic *state*
  "atom: {:core-globals {sym info}          library globals
          :ns-globals {ns-str {sym info}}   globals of the program's namespaces
          :ns-macros {ns-str {sym fn}}      their macros
          :user-nss #{ns-str}               program namespaces seen so far
          :aliases {sym ns-sym} :refers {sym full-sym} :refer-all #{ns-str}
                                            of the namespace being analyzed
          :ns sym :mode :core|:user :next-global n :counter n}"
  nil)

(def ^:dynamic *refs* "atom: set of global ids referenced by the current top-level form" nil)

(def ^:dynamic *form* "innermost form being analyzed, for error messages" nil)

(def ^:dynamic *toplevel-line* "line of the top-level form being analyzed" nil)

(defn new-state []
  (atom {:core-globals {} :ns-globals {} :ns-macros {} :user-nss #{} :next-global 0
         :aliases {} :refers {} :refer-all #{} :ns 'user :mode :core :counter 0}))

(def ^:private ^:dynamic *fn-path* "names of the functions around the form, outermost first" [])
(def ^:dynamic *toplevel-file* "file of the top-level form, when not the namespace's own (load)" nil)

(defn error [msg & [data]]
  (throw (ex-info msg (merge (cond-> {:cclojure/error true
                                      :form *form*
                                      :line (or (:line (meta *form*)) *toplevel-line*)}
                               *toplevel-file* (assoc :file *toplevel-file*))
                             data))))

;; ----------------------------------------------------------------- names

(def ^:private char-map
  {\- "_" \? "_Q" \! "_B" \* "_S" \> "_G" \< "_L" \= "_E" \+ "_P" \/ "_D"
   \. "_" \' "_q" \& "_A" \% "_pc" \# "_H" \$ "_Dl" \_ "_"})

(defn mangle [s]
  (let [s (apply str (map (fn [c]
                            (cond (or (Character/isLetterOrDigit c)) (if (< (int c) 128) (str c) "X")
                                  :else (get char-map c "X")))
                          (str s)))]
    (if (or (empty? s) (Character/isDigit (first s))) (str "_" s) s)))

(defn uniq [base]
  (let [n (:counter (swap! *state* update :counter inc))]
    (str (mangle base) "_" n)))

;; -------------------------------------------------------------- globals

(defn- user-mode? [] (= :user (:mode @*state*)))

(def lib-prefixes
  "C name prefix of each library namespace (see lib-cname)."
  {"clojure.core" "core" "clojure.string" "str" "clojure.set" "set"
   "clojure.walk" "walk" "clojure.java.io" "io" "clojure.edn" "edn"
   "clojure.java.shell" "shell" "cclojure.c" "c"})

(def ^:private lib-char-names
  {\- "_" \? "_p" \! "_bang" \* "_star" \> "_gt" \< "_lt" \= "_eq" \+ "_plus"
   \/ "_div" \. "_dot" \' "_q" \& "_amp" \% "_pct" \# "_hash" \$ "_dollar" \_ "_u"})

(defn lib-cname
  "Stable C name of library global `sym` (clojure.core unless qualified),
  e.g. every? -> clj_core_every_p. Library and programs are compiled
  separately, so this must not depend on compilation state."
  [sym]
  (let [ns (or (namespace sym) "clojure.core")
        prefix (or (lib-prefixes ns)
                   (throw (ex-info (str "No C prefix for library namespace " ns) {})))]
    (str "clj_" prefix "_"
         (apply str (map (fn [c]
                           (cond (and (< (int c) 128) (Character/isLetterOrDigit c)) (str c)
                                 :else (get lib-char-names c (format "_x%02X" (int c)))))
                         (name sym))))))

(defn lib-ns-of [sym] (or (namespace sym) "clojure.core"))

(defn ns-c-prefix
  "C identifier for a program namespace: app.my-util -> app_my_util."
  [ns]
  (apply str (map (fn [c]
                    (cond (and (< (int c) 128) (Character/isLetterOrDigit c)) (str c)
                          (#{\. \- \_} c) "_"
                          :else (format "_x%02X" (int c))))
                  (str ns))))

(defn user-cname
  "Stable C name of global `sym` of program namespace `ns`:
  app.util/shout! -> app_util__shout_bang."
  [ns sym]
  (str (ns-c-prefix ns) "__" (subs (lib-cname (symbol "clojure.core" (name sym))) 9)))

(defn cur-ns [] (str (:ns @*state*)))

(defn enter-ns!
  "Starts analyzing program namespace `ns` (no aliases or refers yet)."
  [ns]
  (swap! *state* #(-> % (assoc :ns (symbol (str ns)) :mode :user :aliases {} :refers {} :refer-all #{} :imports {})
                      (update :user-nss conj (str ns)))))

(defn- define-global! [sym private? dynamic?]
  (if (user-mode?)
    (let [ns (cur-ns)
          existing (get-in @*state* [:ns-globals ns sym])
          info (or existing
                   {:id (:next-global @*state*) :sym sym :user-ns ns
                    :cname (user-cname ns sym) :name (str ns "/" sym)})
          info (cond-> (assoc info :private (boolean private?))
                 dynamic? (assoc :dynamic true))]
      (swap! *state* #(cond-> (assoc-in % [:ns-globals ns sym] info)
                        (not existing) (update :next-global inc)))
      info)
    (or (get-in @*state* [:core-globals sym])
        (let [info (cond-> {:id (:next-global @*state*) :sym sym
                            :cname (lib-cname sym)
                            :lib-ns (lib-ns-of sym)
                            :name (if (namespace sym) (str sym) (str "clojure.core/" sym))}
                     dynamic? (assoc :dynamic true))]
          (swap! *state* #(-> % (assoc-in [:core-globals sym] info) (update :next-global inc)))
          info))))

(defn- global-info [node]
  (get-in @*state* (if (:user-ns node) [:ns-globals (:user-ns node) (:sym node)] [:core-globals (:sym node)])))

(def ^:private runtime-lookups
  "Core functions that look up the program's globals at run time: a program
  using them has its public globals in the runtime's table"
  '#{resolve find-var ns-resolve ns-publics ns-interns ns-map find-ns all-ns resolve-at-runtime*})

(defn- global-node [info]
  (when *refs* (swap! *refs* conj (:id info)))
  (when (and (nil? (:user-ns info)) (runtime-lookups (:sym info)) (= :user (:mode @*state*)))
    (swap! *state* assoc :dynamic-resolve true))
  {:op :global :id (:id info) :cname (:cname info) :lib-ns (:lib-ns info)
   :user-ns (:user-ns info) :sym (:sym info)
   :dynamic (:dynamic info) :name (:name info)})

(defn- core-lookup [sym]
  (if-let [info (get-in @*state* [:core-globals sym])]
    (global-node info)
    (if-let [spec (get p/prims sym)]
      {:op :prim-val :sym sym :spec spec}
      (if-let [f (get p/static-fns sym)]
        (core-lookup f)
        (when (contains? p/static-fields sym)
          {:op :const :val (get p/static-fields sym)})))))

(defn- normalize-ns [ns-str]
  (let [s (get (:aliases @*state*) (symbol ns-str) (symbol ns-str))
        s (str s)]
    (cond (str/starts-with? s "java.lang.") (subs s 10)
          (str/starts-with? s "java.math.") (subs s 10)
          (#{"java.io.File" "java.nio.file.Files"} s) (subs s (inc (.lastIndexOf s ".")))
          (= s "clojure.lang.Numbers") "Math"
          (= s "Arrays") "java.util.Arrays"
          (#{"java.util.regex.Pattern" "java.util.regex.Matcher"} s) (subs s 16)
          (= s "java.util.UUID") "UUID"
          :else s)))

(def ^:private ^:dynamic *private-ok*
  "Whether a private name of another namespace resolves: in #'ns/name."
  false)

;; Java classes written in Clojure: (java-class* java.time.LocalDate {...})

(defn java-class
  "What java-class* declared of the class `nm` (a string) names, in full or
  simply (LocalDate), or nil."
  [nm]
  (let [{:keys [java java-simple]} @*state*]
    (or (get java nm) (get java (get java-simple nm)))))

(declare resolve-symbol const type-node)

(defn- java-class-node
  "The value of the class java-class* declared as `nm`, what (class x) gives, or nil."
  [nm]
  (when-let [{:keys [name type]} (java-class nm)]
    (if type
      (binding [*private-ok* true] (resolve-symbol type {}))
      (const (symbol name)))))

(defn- java-static
  "The global that is the static method or field `sym` (LocalDate/of), or nil."
  [sym]
  (when-let [f (and (not (get-in @*state* [:ns-globals (namespace sym)]))
                    (get-in (java-class (str (get (:aliases @*state*) (symbol (namespace sym)) (namespace sym))))
                            [:static (symbol (name sym))]))]
    (binding [*private-ok* true] (resolve-symbol f {}))))

(defn- c-fn-node
  "A C function declared with cclojure.c/defn in namespace `ns`."
  [ns nm]
  (when-let [spec (get-in @*state* [:c-fns ns nm])]
    {:op :prim-val :sym (symbol ns (str nm)) :spec spec}))

(defn- ns-global
  "Global `nm` of program namespace `ns`, as seen from the current namespace."
  [ns nm]
  (if-let [info (get-in @*state* [:ns-globals ns nm])]
    (do (when (and (:private info) (not *private-ok*) (not= ns (cur-ns)))
          (error (str "var: #'" ns "/" nm " is not public")))
        (when (and (:private info) (not= ns (cur-ns)))     ; its C variable is seen outside its file
          (swap! *state* assoc-in [:ns-globals ns nm :shared] true))
        (global-node info))
    (c-fn-node ns nm)))

(defn- resolve-qualified [sym]
  (let [ns (normalize-ns (namespace sym))
        nm (symbol (name sym))]
    (cond
      (= ns "clojure.core") (core-lookup nm)
      (= ns (cur-ns)) (or (ns-global ns nm) (core-lookup nm))
      (contains? (:user-nss @*state*) ns) (ns-global ns nm)
      :else (core-lookup (symbol ns (name sym))))))

(defn- refer-all-lookup [nm]
  (some (fn [ns] (if-let [info (get-in @*state* [:ns-globals ns nm])]
                   (when-not (:private info) (global-node info))
                   (c-fn-node ns nm)))
        (:refer-all @*state*)))

(defn- local-node [sym info env]
  (let [d (:depth info) cd (:depth env)]
    (when (< d cd)
      (doseq [i (range d cd)]
        (swap! (nth (:scopes env) i)
               (fn [s] (if ((:set s) (:cname info))
                         s
                         (-> s (update :order conj (:cname info)) (update :set conj (:cname info))))))))
    {:op :local :cname (:cname info) :sym sym}))

(declare analyze)

(defn resolve-symbol* [sym env]
  (or (when-not (namespace sym)
        (when-let [info (get-in env [:locals sym])]
          (if-let [[t i] (:field info)]
            (analyze (list 'clojure.core/field-at* t i) env)
            (local-node sym info env))))
      (if (namespace sym)
        (or (java-static sym) (resolve-qualified sym))
        (or (when (user-mode?)
              (if-let [info (get-in @*state* [:ns-globals (cur-ns) sym])]
                (global-node info)
                (c-fn-node (cur-ns) sym)))
            (when-let [full (get-in @*state* [:refers sym])]
              (resolve-qualified full))
            (when (user-mode?) (refer-all-lookup sym))
            (core-lookup sym)))
      (error (str "Unable to resolve symbol: " sym " in this context"))))

(defn resolve-symbol
  "The node of what `sym` names. One marked ::any names a private global too."
  [sym env]
  (if (::any (meta sym))
    (binding [*private-ok* true] (resolve-symbol* sym env))
    (resolve-symbol* sym env)))

;; ------------------------------------------------------------------ AST

(defn const [v] {:op :const :val v})

(declare analyze)

(defn- non-tail [env] (assoc env :loop nil))

(defn- analyze-body [forms env]
  (let [forms (seq forms)]
    (cond
      (nil? forms) (const nil)
      (nil? (next forms)) (analyze (first forms) env)
      :else {:op :do
             :statements (mapv #(analyze % (non-tail env)) (butlast forms))
             :ret (analyze (last forms) env)})))

(defn- bind-local [env sym]
  (when (or (not (symbol? sym)) (namespace sym))
    (error (str "Can't let qualified name or non-symbol: " sym)))
  (let [cname (uniq sym)]
    [(assoc-in env [:locals sym] {:cname cname :depth (:depth env)}) cname]))

(defn- analyze-let [[_ bindings & body] env]
  (when-not (and (vector? bindings) (even? (count bindings)))
    (error "let* requires an even number of forms in binding vector"))
  (loop [pairs (partition 2 bindings) env env out []]
    (if-let [[[sym init] & more] (seq pairs)]
      (let [init-node (analyze init (non-tail env))
            [env' cname] (bind-local env sym)]
        (recur more env' (conj out [cname init-node])))
      {:op :let :bindings out :body (analyze-body body env)})))

(defn- analyze-loop [[_ bindings & body] env]
  (when-not (and (vector? bindings) (even? (count bindings)))
    (error "loop* requires an even number of forms in binding vector"))
  (loop [pairs (partition 2 bindings) env env out []]
    (if-let [[[sym init] & more] (seq pairs)]
      (let [init-node (analyze init (non-tail env))
            [env' cname] (bind-local env sym)]
        (recur more env' (conj out [cname init-node])))
      (let [label (uniq "loop")]
        {:op :loop :label label :bindings out
         :body (analyze-body body (assoc env :loop {:label label :targets (mapv first out)}))}))))

(defn- analyze-recur [[_ & args] env]
  (let [{:keys [label targets] :as target} (:loop env)]
    (when-not target (error "Can only recur from tail position"))
    (when-not (= (count args) (count targets))
      (error (str "Mismatched argument count to recur, expected: " (count targets)
                  " args, got: " (count args))))
    {:op :recur :label label :targets targets
     :args (mapv #(analyze % (non-tail env)) args)}))

(defn- source-file []
  (or *toplevel-file* (:file @*state*) "cclojure/prelude.clj"))

(defn- analyze-fn [[_ & more :as form] env def-name]
  (let [[nm arities] (if (symbol? (first more)) [(first more) (rest more)] [nil more])
        arities (if (vector? (first arities)) [arities] arities)
        depth (inc (:depth env))
        scope (atom {:order [] :set #{}})
        self-cname (when nm (uniq nm))
        base-env (cond-> (assoc env :depth depth :scopes (conj (:scopes env) scope) :loop nil)
                   nm (assoc-in [:locals nm] {:cname self-cname :depth depth}))
        id (uniq (str "fn_" (or nm def-name "anon")))
        path (conj *fn-path* (str (or (::frame (meta form)) def-name nm "fn")))
        arity-nodes
        (mapv (fn [arity]
                (when-not (and (seq? arity) (vector? (first arity)))
                  (error (str "Invalid fn arity: " (pr-str arity))))
                (let [[params & body] arity
                      [fixed rest-part] (split-with #(not= '& %) params)
                      rest-sym (second rest-part)
                      _ (when (and (seq rest-part) (or (nil? rest-sym) (> (count rest-part) 2)))
                          (error (str "Invalid variadic parameter list: " (pr-str params))))
                      [env fixed-c] (reduce (fn [[e cs] s] (let [[e' c] (bind-local e s)] [e' (conj cs c)]))
                                            [base-env []] fixed)
                      [env rest-c] (if rest-sym (bind-local env rest-sym) [env nil])
                      label (uniq "arity")
                      targets (cond-> fixed-c rest-c (conj rest-c))]
                  {:params fixed-c :rest rest-c :label label
                   :ptags (mapv #(:tag (meta %)) fixed)
                   :body (binding [*fn-path* path]
                           (analyze-body body (assoc env :loop {:label label :targets targets})))}))
              arities)
        variadic (filter :rest arity-nodes)
        fixed-counts (map (comp count :params) (remove :rest arity-nodes))]
    (when (> (count variadic) 1) (error "Can't have more than 1 variadic overload"))
    (when (not= (count fixed-counts) (count (distinct fixed-counts)))
      (error "Can't have 2 overloads with same arity"))
    (when (and (seq variadic) (seq fixed-counts)
               (> (apply max fixed-counts) (count (:params (first variadic)))))
      (error "Can't have fixed arity function with more params than variadic function"))
    {:op :fn :id id
     :name (str (if (user-mode?) (:ns @*state*) "clojure.core") "/" (or def-name nm "fn"))
     ;; for the frames of a --debug build: a function within others is outer/inner
     :line (or (:line (meta form)) (:line (meta *form*)) *toplevel-line*) :file (source-file)
     :frame-name (str (if (user-mode?) (:ns @*state*) "clojure.core") "/" (str/join "/" path))
     :self self-cname :arities arity-nodes :free scope}))

(defn- analyze-letfn [[_ bindings & body] env]
  (let [pairs (partition 2 bindings)
        [env' cnames] (reduce (fn [[e cs] [s _]] (let [[e' c] (bind-local e s)] [e' (conj cs c)]))
                              [env []] pairs)
        fns (mapv (fn [[s f] c]
                    (let [n (analyze f (non-tail env'))]
                      (when-not (= :fn (:op n)) (error "letfn bindings must be functions"))
                      [c n]))
                  pairs cnames)]
    {:op :letfn :bindings fns :body (analyze-body body env')}))

(defn- class-name [sym]
  (let [s (str sym)
        simple (last (str/split s #"\."))]
    (get p/exception-classes simple s)))

(defn- analyze-try [[_ & forms] env]
  (let [catch? #(and (seq? %) (= 'catch (first %)))
        finally? #(and (seq? %) (= 'finally (first %)))
        body (take-while #(not (or (catch? %) (finally? %))) forms)
        tail (drop (count body) forms)
        catches (filter catch? tail)
        fin (first (filter finally? tail))
        env (non-tail env)]
    {:op :try
     :body (analyze-body body env)
     :catches (mapv (fn [[_ cls sym & cbody]]
                      (let [[env' cname] (bind-local env sym)]
                        {:class (class-name cls) :cname cname :body (analyze-body cbody env')}))
                    catches)
     :finally (when fin (analyze-body (rest fin) env))}))

(defn- keyword-node? [node] (and (= :const (:op node)) (keyword? (:val node))))

(defn- prim-call [sym spec args]
  (let [n (count args)
        {:keys [arities varargs fold]} spec]
    (cond
      ;; (get m :k), as destructuring makes: as (:k m)
      (and (#{"rt_get2" "rt_get3"} (get arities n)) (keyword-node? (second args)))
      {:op :prim-call :c (if (= n 2) "rt_kw_get2" "rt_kw_get3") :args args}
      (contains? arities n) {:op :prim-call :c (get arities n) :args args :c-ns (:c-ns spec)}
      (and fold (> n 2)) {:op :prim-call :fold fold :args args}
      varargs {:op :prim-call :varargs varargs :args args}
      :else (error (str "Wrong number of args (" n ") passed to: " sym)))))

(defn- analyze-def [[_ sym & more] env]
  (when-not (symbol? sym) (error "First argument to def must be a Symbol"))
  (let [sym-form sym
        private? (:private (meta sym))
        sym (if (user-mode?) (symbol (name sym)) sym)
        _ (when (and (user-mode?) (get-in @*state* [:c-fns (cur-ns) sym]))
            (error (str sym " is already declared as a C function in " (cur-ns))))
        info (define-global! sym private? (:dynamic (meta sym-form)))
        init (if (and (string? (first more)) (next more)) (second more) (first more))
        init-node (when (seq more)
                    (let [form init]
                      (if (and (seq? form) (#{'fn* 'fn 'clojure.core/fn} (first form)))
                        (analyze-fn (if (= 'fn* (first form)) form (m/expand-fn form))
                                    (assoc (non-tail env) :loop nil)
                                    (name sym))
                        (analyze form (non-tail env)))))]
    (when *refs* (swap! *refs* disj (:id info)))
    (when (and (seq? init) (= 'clojure.core/make-type* (first init)))    ; a defrecord or deftype
      (swap! *state* assoc-in (if (:user-ns info) [:ns-globals (:user-ns info) sym :type?] [:core-globals sym :type?]) true))
    (when (and (user-mode?) (:export (meta sym-form)))
      (swap! *state* update :exports (fnil conj [])
             (assoc (select-keys (meta sym-form) [:export :arglists :tag :doc :private])
                    :line (or (:line (meta sym-form)) (:line (meta *form*)) *toplevel-line*)
                    :ns (cur-ns) :sym sym :cname (:cname info))))
    {:op :def :id (:id info) :cname (:cname info) :lib-ns (:lib-ns info) :user-ns (:user-ns info)
     :sym sym :init init-node}))

;; ------------------------------------------------- compile-time evaluation
;;
;; A macro runs on the JVM at compile time, and may call functions of the
;; program (its own namespace's, those of the namespaces it requires). Each
;; program namespace has a JVM namespace of the same name, made when it is
;; read (cclojure.compiler/reading-ns), its aliases set up. The definitions
;; of a namespace (def, defn, declare, ...) are noted as they are analyzed,
;; and evaluated there only when a macro that can see them is defined or
;; expanded: most programs never evaluate anything. A definition that
;; cannot run on the JVM (C interop, say) is skipped; it matters only if a
;; macro calls it, and the macro's error then names it.

(declare parse-ns-form toplevel-requires)

(def ^:private mirrored-heads '#{def defn defn- defonce declare defmulti defmethod})

(defn mirror-note!
  "Notes a top-level form of the program namespace being analyzed, to be
  evaluated on the JVM if a macro needs it."
  [form]
  (when (and (user-mode?) (seq? form) (symbol? (first form))
             (not (contains? (:bundled @*state*) (cur-ns))))
    (let [head (first form)
          core? (or (nil? (namespace head)) (= "clojure.core" (namespace head)))]
      (cond
        (and core? (mirrored-heads (symbol (name head))))
        (swap! *state* update :mirror-pending (fnil conj []) {:ns (cur-ns) :form form})
        (= 'ns head)
        (swap! *state* update :mirror-pending (fnil conj []) {:ns (cur-ns) :refers (:requires (parse-ns-form form))})
        (#{'require 'use} head)
        (swap! *state* update :mirror-pending (fnil conj []) {:ns (cur-ns) :refers (toplevel-requires form)})))))

(defn- ns-closure
  "Program namespace `ns` and those it requires, transitively."
  [ns]
  (let [reqs (:ns-requires @*state*)]
    (loop [todo [ns] seen #{}]
      (if-let [[n & more] (seq todo)]
        (if (seen n) (recur more seen) (recur (into (vec more) (get reqs n)) (conj seen n)))
        seen))))

(def ^:private null-writer
  (proxy [java.io.Writer] [] (write ([_]) ([_ _ _])) (flush []) (close [])))

(defn refer-var!
  "Makes `s` name the var `v` in namespace `n`, whatever it named before."
  [^clojure.lang.Namespace n s ^clojure.lang.Var v]
  (when-not (identical? v (.getMapping n s))
    (.unmap n s)
    (.refer n s v)))

(defn- mirror-refer! [n {:keys [lib refer]}]
  (when-let [from (find-ns lib)]
    (doseq [[s v] (if (= :all refer) (ns-publics from) (map (fn [s] [s (get (ns-publics from) s)]) refer))
            :when v]
      (refer-var! n s v))))

(defn mirror-flush!
  "Evaluates on the JVM the noted definitions of `ns` and of the namespaces
  it requires, in order."
  [ns]
  (when (seq (:mirror-pending @*state*))
    (let [scope (ns-closure ns)
          {now true later false} (group-by #(contains? scope (:ns %)) (:mirror-pending @*state*))]
      (swap! *state* assoc :mirror-pending (vec later))
      (doseq [{:keys [ns form refers]} now
              :let [n (create-ns (symbol ns))]]
        (if refers
          (doseq [r refers] (mirror-refer! n r))
          (binding [*ns* n *out* null-writer *err* null-writer
                    *in* (clojure.lang.LineNumberingPushbackReader. (java.io.StringReader. ""))]
            (try (eval form)
                 (catch Throwable t
                   (swap! *state* update-in [:mirror-failed ns]
                          (fnil conj []) [(second form) (.getMessage (or (.getCause t) t))])))))))))

(defn- mirror-failures
  "What could not be evaluated at compile time in `ns` and its requires, for
  an error message."
  [ns]
  (let [fs (for [n (sort (ns-closure ns)) [sym msg] (get-in @*state* [:mirror-failed n])]
             (str n "/" sym ": " msg))]
    (when (seq fs)
      (str "\n  could not evaluate at compile time:\n    "
           (str/join "\n    " (take 5 fs))
           (when (> (count fs) 5) (str "\n    ... and " (- (count fs) 5) " more"))))))

;; ------------------------------------------------------------ clojure.test
;;
;; Its functions are a namespace compiled into the program, its macros the
;; compiler's (cclojure.test-macros).

(defn- assert-expr-def?
  "Whether `form`, in the current namespace, is a method of clojure.test's
  assert-expr: how the compiler expands an assertion, nothing at run time."
  [form]
  (and (seq? form) (= 'defmethod (first form)) (symbol? (second form))
       (= "assert-expr" (name (second form)))
       (contains? (:bundled @*state*) "clojure.test")
       (let [sym (second form)]
         (if (namespace sym)
           (= "clojure.test" (normalize-ns (namespace sym)))
           (or (= 'clojure.test/assert-expr (get-in @*state* [:refers sym]))
               (contains? (:refer-all @*state*) "clojure.test"))))))

(defn- note-assert-method! []
  (swap! *state* assoc :assert-methods? true)
  nil)

(defn flush-assert-methods!
  "Evaluates the program's assert-expr methods noted so far."
  []
  (when (:assert-methods? @*state*)
    (swap! *state* dissoc :assert-methods?)
    (mirror-flush! (cur-ns))
    (when-let [[_ msg] (first (filter #(and (symbol? (first %)) (= "assert-expr" (name (first %))))
                                      (get-in @*state* [:mirror-failed (cur-ns)])))]
      (error (str "Could not evaluate the assert-expr method: " msg (mirror-failures (cur-ns)))))))

(declare macro-fn special-forms)

(defn function-symbol?
  "Whether `sym` names a function, not a macro or a method: what
  clojure.test/function? tells `is`."
  [sym]
  (boolean
   (and (symbol? sym)
        (not (special-forms sym))
        (not (re-find #"^\.|\.$" (name sym)))
        (not (macro-fn sym {}))
        (let [node (try (resolve-symbol sym {}) (catch clojure.lang.ExceptionInfo _ nil))]
          (case (:op node)
            ;; not File/createTempFile
            :global (not (and (namespace sym) (p/static-fns (symbol (normalize-ns (namespace sym)) (name sym)))))
            ;; not Long/parseLong
            :prim-val (or (nil? (namespace (:sym node))) (some? (:c-ns (:spec node)))
                          (contains? lib-prefixes (namespace (:sym node))))
            false)))))

(defn- define-macro! [[_ name & more :as form]]
  (let [ns (cur-ns)
        _ (mirror-flush! ns)
        more (if (string? (first more)) (rest more) more)
        more (if (map? (first more)) (rest more) more)
        arities (if (vector? (first more)) [more] more)
        fn-form (list* 'fn (map (fn [[params & body]] (list* (into '[&form &env] params) body)) arities))
        msg #(.getMessage (or (.getCause ^Throwable %) %))
        ;; in the program namespace's JVM twin, where its functions are; a
        ;; macro written for older versions may lean on cclojure.macro-host's
        ;; str/set/walk aliases instead
        f (or (try (binding [*ns* (create-ns (symbol ns)) *err* null-writer]
                     (let [^clojure.lang.Var v (eval (list 'def (symbol (clojure.core/name name)) fn-form))]
                       (.setMacro v)
                       @v))
                   (catch Throwable e
                     (swap! *state* assoc ::macro-error (msg e))
                     nil))
              (binding [*ns* (the-ns 'cclojure.macro-host)]
                (try (eval fn-form)
                     (catch Exception _
                       (error (str "Could not compile macro " name ": " (::macro-error @*state*)
                                   (mirror-failures ns)))))))]
    (swap! *state* assoc-in [:ns-macros ns (symbol (clojure.core/name name))] f)
    (const nil)))

(defn- lib-specs
  "Expands one :require/:use spec into [{:lib sym :as sym :refer [syms]|:all}]."
  [spec use?]
  (cond
    (symbol? spec) [{:lib spec :refer (when use? :all)}]
    (vector? spec)
    (let [[lib & opts] spec
          o (apply hash-map (if (odd? (count opts)) (butlast opts) opts))]
      [{:lib lib :as (or (:as o) (:as-alias o))
        :refer (if use? (or (:only o) :all) (:refer o))}])
    ;; prefix list: (app [util :as u] core)
    (seq? spec)
    (let [[prefix & libs] spec]
      (mapcat (fn [l]
                (lib-specs (if (vector? l)
                             (into [(symbol (str prefix "." (first l)))] (rest l))
                             (symbol (str prefix "." l)))
                           use?))
              libs))
    :else []))

(defn parse-ns-form
  "{:name ns-sym :requires [{:lib :as :refer}]} of an (ns ...) form."
  [[_ ns-name & clauses]]
  {:name ns-name
   :requires (vec (for [c clauses
                        :when (and (seq? c) (#{:require :use} (first c)))
                        spec (rest c)
                        r (lib-specs spec (= :use (first c)))]
                    r))
   ;; {simple-name full-name} of (:import [pkg A B] pkg.C)
   :imports (into {} (for [c clauses
                           :when (and (seq? c) (= :import (first c)))
                           spec (rest c)
                           full (cond (symbol? spec) [spec]
                                      (and (sequential? spec) (symbol? (first spec)))
                                      (map #(symbol (str (first spec) "." %)) (rest spec)))]
                       [(symbol (last (str/split (str full) #"\."))) full]))})

(defn toplevel-requires
  "Specs of a (require 'spec ...) or (use 'spec ...) call, as parse-ns-form's
  :requires. Specs must be quoted literals; flags like :reload are ignored."
  [[op & args]]
  (vec (for [a args
             :let [spec (if (and (seq? a) (= 'quote (first a))) (second a) a)]
             :when (not (keyword? spec))
             r (lib-specs spec (= 'use op))]
         r)))

(defn- add-requires! [requires]
  (when (user-mode?)
    (swap! *state* update-in [:ns-requires (cur-ns)] (fnil into #{}) (map (comp str :lib) requires)))
  (doseq [{:keys [lib as refer]} requires]
    (when as (swap! *state* assoc-in [:aliases as] lib))
    (cond
      (= :all refer) (swap! *state* update :refer-all conj (str lib))
      (sequential? refer)
      (doseq [r refer] (swap! *state* assoc-in [:refers r] (symbol (str lib) (str r))))))
  (const nil))

(defn- handle-ns! [form]
  (let [{:keys [name requires imports]} (parse-ns-form form)]
    (enter-ns! name)
    (swap! *state* assoc :imports imports)
    (add-requires! requires)))

(defn user-macro
  "[ns f] of the program macro `sym` names, or nil."
  [sym]
  (when (user-mode?)
    (let [macros (:ns-macros @*state*)
          at (fn [ns nm] (when-let [f (get-in macros [ns nm])] [ns f]))]
      (if (namespace sym)
        (at (normalize-ns (namespace sym)) (symbol (name sym)))
        (or (at (cur-ns) sym)
            (when-let [full (get-in @*state* [:refers sym])]
              (at (namespace full) (symbol (name full))))
            (some #(at % sym) (:refer-all @*state*)))))))

(def ^:private macro-and-fn
  "Core macros the prelude also has as functions, for their use as values:
  a call is the macro's"
  '#{make-array alter-var-root})

(defn- shadowed-by-global? [sym]
  (and (nil? (namespace sym))
       (or (and (user-mode?) (get-in @*state* [:ns-globals (cur-ns) sym]))
           (and (get-in @*state* [:core-globals sym]) (not (macro-and-fn sym))))))

(defn macro-fn
  "Returns an expander (fn [form] ...) if `sym` names a macro, else nil."
  [sym env]
  (when (and (symbol? sym) (not (get-in env [:locals sym])) (not (shadowed-by-global? sym)))
    (if-let [[ns f] (user-macro sym)]
      (fn [form]
        (when-not (contains? (:bundled @*state*) ns) (mirror-flush! ns))
        ;; as on the JVM, the macro sees what is defined before it in the
        ;; namespace compiled (SCI's copy-ns reads its publics)
        (when (and (user-mode?) (not= ns (cur-ns))) (mirror-flush! (cur-ns)))
        ;; as on the JVM, *ns* is the namespace being compiled (its twin)
        (binding [*ns* (or (when (user-mode?) (find-ns (symbol (cur-ns)))) *ns*)]
          (apply f form nil (rest form))))
      (if-let [f (m/own-macro sym)]
        f
        (when-let [f (m/host-macro sym)]
          (fn [form] (apply f form nil (rest form))))))))

(defn- source-path
  "Path of the file being analyzed under its source root, as a JVM's *file*."
  []
  (when-let [f (:file @*state*)]
    (let [rel (-> (cur-ns) (str/replace "-" "_") (str/replace "." "/"))]
      (or (some #(when (str/ends-with? (str f) %) %) [(str rel ".clj") (str rel ".cljc")])
          (.getName (io/file f))))))

(defn- expand [f form]
  (binding [*file* (or (when (user-mode?) (source-path)) *file*)]
    (f form)))

;; ------------------------------------------------------------- C interop

(def c-types
  "C types usable with cclojure.c: hint symbol -> {:c C type, :to template
  V -> C, :from template C -> V} (% stands for the expression)."
  (let [signed (fn [c lo hi] {:c c :to (str "(" c ")rt_c_range(%, " lo ", " hi ", \"" c "\")")
                              :from "rt_from_i64((int64_t)(%))"})
        unsigned (fn [c hi] {:c c :to (str "(" c ")rt_c_range(%, 0, " hi ", \"" c "\")")
                             :from "rt_from_i64((int64_t)(%))"})
        u64 (fn [c] {:c c :to (str "(" c ")rt_c_range(%, 0, INT64_MAX, \"" c "\")")
                     :from "rt_c_from_u64((uint64_t)(%))"})
        i64 {:c "int64_t" :to "rt_c_range(%, INT64_MIN, INT64_MAX, \"long\")" :from "rt_from_i64((int64_t)(%))"}
        dbl {:c "double" :to "rt_to_double(%)" :from "rt_from_double((double)(%))"}
        flt {:c "float" :to "(float)rt_to_double(%)" :from "rt_from_double((double)(%))"}
        bool {:c "bool" :to "TRUTHY(%)" :from "BOOL(%)"}
        string {:c "const char *" :to "rt_c_string(%)" :from "rt_c_from_string(%)"}]
    {'long i64 'int64_t i64 'Long i64
     'int (signed "int" "INT32_MIN" "INT32_MAX") 'int32_t (signed "int32_t" "INT32_MIN" "INT32_MAX")
     'short (signed "short" "INT16_MIN" "INT16_MAX") 'int16_t (signed "int16_t" "INT16_MIN" "INT16_MAX")
     'byte (signed "int8_t" "INT8_MIN" "INT8_MAX") 'int8_t (signed "int8_t" "INT8_MIN" "INT8_MAX")
     'char (signed "char" "-128" "127")
     'uint8_t (unsigned "uint8_t" "UINT8_MAX") 'uint16_t (unsigned "uint16_t" "UINT16_MAX")
     'unsigned (unsigned "unsigned" "UINT32_MAX") 'uint32_t (unsigned "uint32_t" "UINT32_MAX")
     'uint64_t (u64 "uint64_t") 'size_t (u64 "size_t")
     'double dbl 'Double dbl 'float flt
     'boolean bool 'bool bool 'Boolean bool
     'String string 'cstring string
     'pointer {:c "void *" :to "rt_c_pointer(%)" :from "rt_c_from_pointer((void *)(%))"}
     'value {:c "V" :to "%" :from "%"}
     ;; to C: a new handle, which C owns; from C: the value of a live handle
     'handle {:c "void *" :to "rt_handle_new(%)" :from "rt_handle_get(%)"}
     'void {:c "void" :from nil}}))

(def ^:private c-form-names
  #{"include" "source" "link" "cflags" "defn" "def" "expr" "sizeof" "defcallback" "callback" "call"})

(defn- c-form-name
  "Name of the cclojure.c form `op` stands for (via an alias, the full name or
  an explicit :refer), or nil."
  [op env]
  (when (and (symbol? op) (not (get-in env [:locals op])))
    (let [nm (if-let [ns (namespace op)]
               (when (= "cclojure.c" (normalize-ns ns)) (name op))
               (when-let [full (get-in @*state* [:refers op])]
                 (when (= "cclojure.c" (namespace full)) (name full))))]
      (c-form-names nm))))

(defn- c-type [tag what]
  (or (get c-types tag)
      (error (if tag
               (str "Unknown C type ^" tag " for " what "; known types: "
                    (str/join " " (sort (map str (keys c-types)))))
               (str "Missing C type for " what " (a hint such as ^long, ^double, ^String, ^pointer"
                    (when (str/includes? what "result") " or ^void") ")")))))

(defn- c-info! [k vs]
  (swap! *state* update-in [:c-info (cur-ns) k] (fnil into []) vs))

(defn- source-dir []
  (some-> (:file @*state*) io/file .getAbsoluteFile .getParentFile))

(defn- c-strings [form what]
  (let [xs (rest form)]
    (when-not (and (seq xs) (every? string? xs))
      (error (str what " takes one or more strings")))
    xs))

(defn- callback-type
  "[ns info] of the callback type `tsym` names."
  [tsym]
  (let [[ns nm] (if-let [q (namespace tsym)]
                  [(normalize-ns q) (symbol (name tsym))]
                  (if-let [full (get-in @*state* [:refers tsym])]
                    [(namespace full) (symbol (name full))]
                    [(cur-ns) tsym]))]
    [ns (or (get-in @*state* [:c-callbacks ns nm])
            (error (str "Unknown callback type " tsym " (declare it with cclojure.c/defcallback)")))]))

(defn- analyze-c-form [nm form env]
  (case nm
    "include"
    (let [hs (c-strings form "cclojure.c/include")]
      (doseq [h hs]
        (when-not (re-matches #"<[^<>]+>|[^<>\"]+" h)
          (error (str "Bad header name: " h " (write \"<stdio.h>\" or \"mylib.h\")"))))
      (c-info! :includes hs)
      (when (some #(not (str/starts-with? % "<")) hs)
        (when-let [d (source-dir)] (c-info! :include-dirs [(str d)])))
      (const nil))

    "source"
    (let [fs (for [f (c-strings form "cclojure.c/source")]
               (let [file (if (.isAbsolute (io/file f)) (io/file f) (io/file (source-dir) f))]
                 (when-not (.isFile file) (error (str "C source not found: " file)))
                 (str (.getCanonicalFile file))))]
      (c-info! :sources fs)
      (when-let [d (source-dir)] (c-info! :include-dirs [(str d)]))
      (const nil))

    "link"
    (do (c-info! :ldflags (for [l (c-strings form "cclojure.c/link")]
                            (if (or (str/starts-with? l "-") (str/includes? l "/") (re-find #"\.(a|so|dylib)$" l))
                              l
                              (str "-l" l))))
        (const nil))

    "cflags"
    (do (c-info! :cflags (c-strings form "cclojure.c/cflags")) (const nil))

    "defn"
    (let [[_ sym & more] form
          _ (when-not (symbol? sym) (error "cclojure.c/defn needs a name"))
          [c-name more] (if (string? (first more)) [(first more) (rest more)] [nil more])
          params (first more)
          _ (when-not (and (vector? params) (empty? (rest more)))
              (error "Usage: (cclojure.c/defn ^ret-type name \"c_name\"? [^type param ...])"))
          _ (when (some #{'&} params) (error "Variadic C functions need one declaration per signature"))
          _ (when-not (every? symbol? params) (error "Parameters of a C function must be hinted symbols"))
          c-name (or c-name (str/replace (name sym) "-" "_"))
          _ (when-not (re-matches #"[A-Za-z_][A-Za-z0-9_]*" c-name)
              (error (str "\"" c-name "\" is not a C identifier")))
          ret-tag (or (:tag (meta params)) (:tag (meta sym)))
          _ (c-type ret-tag (str "the result of " sym))
          ptags (mapv (fn [p] (let [t (:tag (meta p))]
                                (c-type t (str "parameter " p " of " sym))
                                (when (= 'void t) (error "void is only valid as a result type"))
                                t))
                      params)
          ns (cur-ns)
          sym (symbol (name sym))
          wrapper (str (user-cname ns sym) "__c")]
      (when (get-in @*state* [:ns-globals ns sym])
        (error (str sym " is already defined in " ns)))
      (swap! *state* assoc-in [:c-fns ns sym] {:arities {(count params) wrapper} :c-ns ns})
      (swap! *state* update-in [:c-defs ns] (fnil conj [])
             {:wrapper wrapper :c-name c-name :ret ret-tag :params ptags :sym sym
              :file (:file @*state*) :line (or (:line (meta form)) *toplevel-line*)})
      (const nil))

    "def"
    (let [[_ sym code & more] form]
      (when-not (and (symbol? sym) (string? code) (empty? more))
        (error "Usage: (cclojure.c/def ^type name \"C expression\")"))
      (analyze-def (list 'def (vary-meta sym dissoc :tag)
                         (list 'cclojure.c/expr (or (:tag (meta sym)) 'MISSING-TYPE) code))
                   env))

    "expr"
    (let [[_ tag code & more] form]
      (when-not (and (symbol? tag) (string? code) (empty? more))
        (error "Usage: (cclojure.c/expr type \"C expression\"), e.g. (cclojure.c/expr long \"INT_MAX\")"))
      (c-type (when-not (= 'MISSING-TYPE tag) tag) (str "the C expression " code))
      {:op :c-expr :type tag :code code})

    "defcallback"
    (let [[_ sym params & more] form
          _ (when-not (and (symbol? sym) (vector? params) (empty? more) (every? symbol? params)
                           (not (some #{'&} params)))
              (error "Usage: (cclojure.c/defcallback ^ret-type name [^type param ...])"))
          ret-tag (or (:tag (meta params)) (:tag (meta sym)))
          _ (c-type ret-tag (str "the result of callback " sym))
          _ (when (#{'String 'cstring} ret-tag)
              (error (str "A callback cannot return a String: C would get memory the collector may free. "
                          "Return a ^pointer (e.g. from cclojure.c/malloc) instead")))
          ptags (mapv (fn [p] (let [t (:tag (meta p))]
                                (c-type t (str "parameter " p " of callback " sym))
                                (when (= 'void t) (error "void is only valid as a result type"))
                                t))
                      params)
          slots (or (:slots (meta sym)) 32)
          _ (when-not (and (integer? slots) (<= 1 slots 4096))
              (error "^{:slots n} takes a number from 1 to 4096"))
          ns (cur-ns)
          sym (symbol (name sym))]
      (when (get-in @*state* [:c-callbacks ns sym])
        (error (str "Callback type " sym " is already declared in " ns)))
      (swap! *state* assoc-in [:c-callbacks ns sym] {:table (str (user-cname ns sym) "__cb")
                                                     :invoker (str (user-cname ns sym) "__invoke")
                                                     :arity (count params)})
      (swap! *state* update-in [:c-cb-defs ns] (fnil conj [])
             {:base (user-cname ns sym) :name (str ns "/" sym) :ret ret-tag :params ptags :slots slots})
      (const nil))

    "callback"
    (let [[_ tsym f & more] form
          _ (when-not (and (symbol? tsym) (some? f) (empty? more))
              (error "Usage: (cclojure.c/callback callback-type f)"))
          [ns info] (callback-type tsym)]
      {:op :prim-call :c (str "rt_c_callback(&" (:table info) ", %1)") :c-ns ns
       :args [(analyze f (non-tail env))]})

    "call"
    (let [[_ tsym fp & args] form
          _ (when-not (and (symbol? tsym) (>= (count form) 3))
              (error "Usage: (cclojure.c/call callback-type function-pointer arg ...)"))
          [ns info] (callback-type tsym)]
      (when-not (= (count args) (:arity info))
        (error (str "Wrong number of args (" (count args) ") for C function pointer of type " tsym
                    " (takes " (:arity info) ")")))
      {:op :prim-call :c (:invoker info) :c-ns ns
       :args (mapv #(analyze % (non-tail env)) (cons fp args))})

    "sizeof"
    (let [[_ t & more] form]
      (when-not (and (string? t) (empty? more))
        (error "Usage: (cclojure.c/sizeof \"C type\")"))
      {:op :c-expr :type 'long :code (str "sizeof(" t ")")})))

(def special-forms
  '#{. def if do let* loop* recur fn* letfn* quote throw try var new set! ns in-ns
     require use import refer-clojure defmacro exception-instance? monitor-enter monitor-exit
     requiring-resolve clojure.core/requiring-resolve resolve clojure.core/resolve
     clojure.core/set-root!* clojure.core/var-key* clojure.core/var-root* clojure.core/exception-instance?
     Class/forName java.lang.Class/forName
     java-class* clojure.core/java-class* clojure.core/qualified-sym* clojure.core/mutable-fields*
     clojure.core/protocol-methods* clojure.core/protocol-iface* clojure.core/type-fields* clojure.core/reflect* clojure.core/ns-publics-info* clojure.core/instance-check* clojure.core/class-key*})

;; these a local can shadow, as they are functions or macros on the JVM
(def ^:private shadowable-forms
  '#{ns in-ns require use import refer-clojure defmacro exception-instance? requiring-resolve resolve})

(defn- declare-java-class!
  "(java-class* java.time.LocalDate
     {:new f, :static {of f, EPOCH v}, :methods {plusDays f}, :type T or :instance p})
  Says which functions and values of this namespace stand for a Java class in
  the code compiled after it: (LocalDate. ...) is (f ...), LocalDate/of is f,
  (.plusDays d 1) is (f d 1) when d is one. One is an instance of the deftype
  T, or what p is true of, or else a host object of the class (host-object*).
  All are names of functions or values, none is an expression."
  [[_ cls {:keys [static methods type instance] ctor :new :as spec} & more]]
  (when-not (and (symbol? cls) (map? spec) (empty? more) (every? symbol? (concat (vals static) (vals methods))))
    (error "Usage: (java-class* java.pkg.Class {:new f :static {name f} :methods {name f} :type T :instance p})"))
  (let [here (if (user-mode?) (cur-ns) "clojure.core")
        full (fn [s]
               (when s
                 (let [node (binding [*private-ok* true] (resolve-symbol s {}))]
                   (cond (:user-ns node) (with-meta (symbol (:user-ns node) (str (:sym node))) {::any true})
                         (= :global (:op node)) (symbol (:name node))
                         (= :prim-val (:op node)) (symbol "clojure.core" (name s))
                         :else (error (str s " is not a global of " here))))))
        nm (str cls)]
    (swap! *state*
           #(-> %
                (assoc-in [:java nm] {:name nm :new (full ctor) :type (full type) :instance (full instance)
                                      :static (update-vals static full) :methods (update-vals methods full)})
                (assoc-in [:java-simple (last (str/split nm #"\."))] nm)
                (update :java-methods
                        (fn [t] (reduce (fn [t m] (update t m (fnil (comp vec distinct conj) []) nm)) t (keys methods))))))
    (const nil)))

(defn- java-instance-form [{:keys [type instance name]} x]
  (cond type (list 'clojure.core/instance-of* type x)
        instance (list instance x)
        :else (list 'clojure.core/class-instance?* (list 'quote (symbol name)) x)))

(defn- java-method-form
  "The call (.m target args) of a method some java-class* has: its function
  when target is of the class, else `(other target args)`. The classes that
  are a type are tried first (one comparison each), then the others, each
  in the order they were declared."
  [m target args other]
  (let [t (gensym "target__")
        as (mapv (fn [_] (gensym "arg__")) args)
        classes (map java-class (get-in @*state* [:java-methods m]))
        classes (concat (filter :type classes) (remove :type classes))]
    (list 'let* (into [t target] (interleave as args))
          (reduce (fn [else c]
                    (list 'if (java-instance-form c t) (list* (get (:methods c) m) t as) else))
                  (other t as)
                  (reverse classes)))))

(defn- class-for-name-form
  "(Class/forName name): the class, as its name in the program gives it, if it
  is one the compiler knows or the program has by here, else a
  ClassNotFoundException."
  [[_ nm :as form]]
  ;; (Class/forName name initialize? loader): the loader means nothing here
  (when-not (#{2 4} (count form)) (error "Class/forName takes the name (and, optionally, initialize? and a loader)"))
  (let [known (into (sorted-set) (concat (m/known-classes) (keys (:java @*state*))))]
    (if (string? nm)
      (if-let [t (and (re-find #"\." nm) (type-node (symbol nm) {}))]
        (if (:user-ns t) (symbol (:user-ns t) (str (:sym t))) (symbol nm))
        (if (known nm) (symbol nm) (list 'clojure.core/class-for-name* nm #{})))
      (list 'clojure.core/class-for-name* nm (list 'quote (set known))))))

(defn- protocol-name
  "The interface name (ns.P) of the protocol `sym` names, or nil."
  [sym env]
  (when (symbol? sym)
    (let [node (type-node sym env)]
      (when (= :global (:op node))
        (get-in @*state* [:protocols (symbol (or (:user-ns node) "clojure.core") (name (:sym node)))])))))

(defn- protocol-method-form
  "(.m x args) where m is a method of the program's protocols: the protocol's
  function when x has it, else `(other x args)`."
  [m cands target args other]
  (let [t (gensym "target__")
        as (mapv (fn [_] (gensym "arg__")) args)]
    (list 'let* (into [t target] (interleave as args))
          (reduce (fn [else [p f]]
                    (list 'if (list 'clojure.core/satisfies? (with-meta p {::any true}) t)
                          (list* (with-meta f {::any true}) t as) else))
                  (other t as)
                  (reverse cands)))))

(defn- analyze-interop [[op & args :as form] env]
  (let [nm (name op)]
    (cond
      ;; (.-field obj)
      (and (str/starts-with? nm ".-") (> (count nm) 2))
      (do (when-not (= 1 (count args)) (error (str "Field access " nm " takes one argument")))
          (analyze (with-meta (list 'clojure.core/field* (first args) (keyword (subs nm 2))) (meta form)) env))
      ;; (.method obj args) of a method of the program's protocols
      (and (str/starts-with? nm ".") (> (count nm) 1) (not= nm "..") (seq args)
           (not (::no-protocol (meta op)))
           (get-in @*state* [:proto-methods (symbol (subs nm 1))]))
      (analyze (with-meta
                 (protocol-method-form (symbol (subs nm 1)) (get-in @*state* [:proto-methods (symbol (subs nm 1))])
                                       (first args) (rest args)
                                       (fn [t as]
                                         (let [op' (vary-meta op assoc ::no-protocol true)
                                               m (symbol (subs nm 1))]
                                           (if (or (get-in @*state* [:java-methods m]) (get p/methods (symbol nm))
                                                   (contains? m/interface-methods m)
                                                   (and (empty? as) (contains? (:type-fields @*state*) m)))
                                             (list* op' t as)
                                             ;; no other class has it: an error when it runs
                                             (list 'clojure.core/imethod-call* t (list 'quote (symbol (subs nm 1)))
                                                   (list* 'clojure.core/list as))))))
                 (meta form))
               env)
      ;; (.method obj args)
      (and (str/starts-with? nm ".") (> (count nm) 1) (not= nm ".."))
      (if-let [target (and (not (::plain (meta op))) (get-in @*state* [:java-methods (symbol (subs nm 1))]))]
        (do (when (empty? args) (error (str "Method call " nm " needs an object")))
            (analyze (with-meta
                       (java-method-form (symbol (subs nm 1)) (first args) (rest args)
                                         (if (if-let [f (get p/methods (symbol nm))]
                                               ;; (.get x) is no call of get: only the classes have it
                                               (let [{:keys [arities varargs]} (when-not (get-in @*state* [:core-globals f])
                                                                                 (get p/prims f))]
                                                 (or (nil? arities) varargs (contains? arities (count args))))
                                               (contains? m/interface-methods (symbol (subs nm 1))))
                                           (fn [t as] (list* (with-meta op {::plain true}) t as))
                                           (fn [t as] (list 'clojure.core/imethod-call* t (list 'quote (symbol (subs nm 1)))
                                                            (list* 'clojure.core/list as)))))
                       (meta form))
                     env))
      (if-let [target (get p/methods (symbol nm))]
        (analyze (with-meta (list* (if (namespace target) target (symbol "clojure.core" (name target))) args)
                   (meta form))
                 env)
        (if (or (contains? m/interface-methods (symbol (subs nm 1)))
                ;; (.f x): field f of a type, as (.-f x)
                (and (= 1 (count args)) (contains? (:type-fields @*state*) (symbol (subs nm 1)))))
          ;; a method of an interface a deftype / reify implements
          (do (when (empty? args) (error (str "Method call " nm " needs an object")))
              (analyze (with-meta (list 'clojure.core/imethod-call* (first args) (list 'quote (symbol (subs nm 1)))
                                        (list* 'clojure.core/list (rest args)))
                         (meta form))
                       env))
          (error (str "Unsupported Java interop method: " nm)))))
      ;; (Class. args)
      (and (str/ends-with? nm ".") (> (count nm) 1))
      (analyze (with-meta (list* 'new (symbol (subs nm 0 (dec (count nm)))) args) (meta form)) env))))

(defn- analyze-dot
  "(. x method args ...), (. x (method args ...)), (. Class method ...)"
  [[_ target member & args :as form] env]
  (when (< (count form) 3) (error "Malformed member expression, expecting (. target member ...)"))
  (let [[member args] (if (seq? member) [(first member) (rest member)] [member args])
        class? (and (symbol? target) (nil? (namespace target)) (not (get-in env [:locals target]))
                    (re-find #"^([a-z]+\.)+[A-Z]|^[A-Z]" (name target))
                    (not (get-in @*state* [:ns-globals (cur-ns) target])))
        field? (and (not (seq? (nth form 2))) (empty? args))]
    (analyze (with-meta (if class?
                          (let [static (symbol (name target) (name member))]
                            (if (and field? (contains? p/static-fields (symbol (normalize-ns (name target)) (name member))))
                              (list 'do static)
                              (list* static args)))
                          (list* (symbol (str "." (name member))) target args))
               (meta form))
             env)))

(declare analyze-new* type-node)

(def ^:private io-constructors
  "java.io, java.math (and String) constructors, by simple class name: the form each becomes."
  (let [cc #(symbol "clojure.core" (name %))]
    {"StringWriter" (fn [] (list (cc 'string-writer*)))
     "StringReader" (fn [s] (list (cc 'string-reader*) s))
     "ByteArrayInputStream" (fn ([b] (let [g (gensym "b")] (list (cc 'let) [g b] (list (cc 'bytes-input-stream*) g 0 (list (cc 'alength) g)))))
                              ([b off len] (list (cc 'bytes-input-stream*) b off len)))
     "ByteArrayOutputStream" (fn ([] (list (cc 'sink*) 32 false)) ([n] (list (cc 'sink*) n false)))
     "BigDecimal" (fn ([x] (list (cc 'new-decimal*) x)) ([x scale] (list (cc 'new-decimal*) x scale)))
     "BigInteger" (fn ([x] (list (cc 'new-biginteger*) x)) ([x y] (list (cc 'new-biginteger*) x y)))
     "MathContext" (fn ([p] [p ''HALF_UP]) ([p mode] [p mode]))
     "MapEntry" (fn [k v] (list (cc 'map-entry) k v))
     "BufferedReader" (fn ([r] r) ([r _] r))
     "BufferedWriter" (fn ([w] w) ([w _] w))
     "PrintWriter" (fn ([w] (list 'clojure.java.io/writer w)) ([w _] (list 'clojure.java.io/writer w)))
     "InputStreamReader" (fn ([in] (list (cc 'reader*) in nil)) ([in cs] (list (cc 'reader*) in cs)))
     "OutputStreamWriter" (fn ([out] (list (cc 'writer*) out nil)) ([out cs] (list (cc 'writer*) out cs)))
     "FileReader" (fn [f] (list 'clojure.java.io/reader f))
     "FileWriter" (fn ([f] (list 'clojure.java.io/writer f)) ([f append] (list 'clojure.java.io/writer f :append append)))
     "FileInputStream" (fn [f] (list (cc 'open-file*) f 0))
     "FileOutputStream" (fn ([f] (list (cc 'open-file*) f 1)) ([f append] (list (cc 'open-file*) f (list 'if append 2 1))))
     "BufferedInputStream" (fn ([in] (list (cc 'buffered-stream*) in)) ([in _] (list (cc 'buffered-stream*) in)))
     "BufferedOutputStream" (fn ([out] (list (cc 'buffered-stream*) out)) ([out _] (list (cc 'buffered-stream*) out)))
     "PushbackReader" (fn ([r] (list (cc 'pushback-reader*) r)) ([r _] (list (cc 'pushback-reader*) r)))
     "File" (fn ([p] (list 'clojure.java.io/file p)) ([parent child] (list (cc 'file-of*) parent child)))
     "String" (fn ([b] (list (cc 'bytes->string*) b)) ([b cs] (list (cc 'bytes->string*) b cs))
                ([a off len] (list (cc 'string-of-part*) a off len)) ([b off len cs] (list (cc 'string-of-part*) b off len cs)))}))

(defn- analyze-new [[_ cls & raw-args :as form] env]
  (if-let [ctor (and (contains? #{"java.io" "java.lang" "java.math" "clojure.lang" nil} (some->> (str cls) (re-find #"^(.*)\.[^.]+$") second))
                     ;; a type of the program's own goes first: (StringReader. s n 0)
                     (not (and (not (re-find #"\." (str cls))) (:user-ns (type-node cls env))))
                     (io-constructors (last (str/split (str cls) #"\."))))]
    (analyze (with-meta (apply ctor raw-args) (meta form)) env)
    (if-let [ctor (and (not (:user-ns (type-node cls env))) (:new (java-class (str cls))))]
      (analyze (with-meta (list* ctor raw-args) (meta form)) env)
      (analyze-new* form env))))

(defn- analyze-new* [[_ cls & args] env]
  (let [full (class-name cls)
        args (mapv #(analyze % (non-tail env)) args)]
    (cond
      (= full "clojure.lang.ExceptionInfo")
      (prim-call 'ex-info (get p/prims 'ex-info) args)
      ;; a fresh object for (locking ...)
      (and (#{"Object" "java.lang.Object"} (str cls)) (empty? args))
      {:op :prim-call :c "rt_atom(NIL)" :args []}
      (#{"StringBuilder" "java.lang.StringBuilder" "StringBuffer" "java.lang.StringBuffer"} (str cls))
      (do (when (> (count args) 1) (error "StringBuilder takes at most one argument"))
          (prim-call 'string-builder* (get p/prims 'string-builder*) args))
      (#{"UUID" "java.util.UUID"} (str cls))
      (do (when-not (= 2 (count args)) (error "UUID takes two arguments: the most and least significant bits"))
          (prim-call 'uuid* (get p/prims 'uuid*) args))
      (#{"Date" "java.util.Date"} (str cls))
      (do (when (> (count args) 1) (error "Date takes at most one argument: milliseconds since 1970"))
          (prim-call 'inst-new* (get p/prims 'inst-new*) args))
      (#{"Thread" "java.lang.Thread"} (str cls))
      (do (when-not (#{1 2} (count args)) (error "Thread takes the function to run and, optionally, a name"))
          (prim-call 'thread-new* (get p/prims 'thread-new*) args))
      (or (some #{full} (vals p/exception-classes)) (re-find #"(Exception|Error)$" full))
      (case (count args)
        (0 1) {:op :prim-call :c (str "rt_make_exception(\"" full "\", %1)")
               :args [(or (first args) (const nil))]}
        ;; (Ex. message cause)
        2 {:op :prim-call :c "rt_make_exception3(%1, %2, %3)"
           :args [(const full) (first args) (second args)]}
        (error (str "Unsupported constructor arguments for " cls)))
      ;; (Point. 1 2) for a defrecord or deftype
      (type-node cls env)
      (prim-call 'new* (get p/prims 'new*) (into [(type-node cls env)] args))
      :else (error (str "Unsupported Java constructor: " cls)))))

(defn- type-node
  "The global holding the defrecord / deftype `sym` names, written Point,
  geo/Point or geo.Point (as its JVM class), or nil."
  [sym env]
  (when (symbol? sym)
    (let [try-sym (fn [s] (let [n (try (resolve-symbol s env) (catch clojure.lang.ExceptionInfo _ nil))]
                            (when (= :global (:op n)) n)))
          s (str sym)
          dot (.lastIndexOf s ".")]
      (or (when-not (and (nil? (namespace sym)) (pos? dot)) (try-sym sym))
          ;; (:import [ns P]) of a program protocol or type, ns.P
          (when-let [full (and (nil? (namespace sym)) (neg? dot) (get (:imports @*state*) sym))]
            (type-node full env))
          (when (and (nil? (namespace sym)) (pos? dot))
            ;; the JVM class of a record: namespace (with _ for -) and name
            (let [ns (subs s 0 dot) nm (subs s (inc dot))]
              (some try-sym (cond-> [(symbol ns nm) (symbol (str/replace ns "_" "-") nm)]
                              ;; the prelude's own types: clojure.lang.PersistentTreeMap
                              (= ns "clojure.lang") (conj (symbol "clojure.core" nm))))))))))

;; requiring-resolve: the program is compiled whole, so the namespace a quoted
;; symbol names is in it (cclojure.compiler/load-program adds it, after the
;; namespaces that need it rather than before, which is how it breaks load
;; cycles). Here, it is loaded when the call runs: its init, then the global.
;; Any other symbol is looked up at run time among the public globals of the
;; program's namespaces that are loaded.

(defn late-ref
  "ns/sym of a (requiring-resolve 'ns/sym), or nil."
  [form]
  (when (and (seq? form) ('#{requiring-resolve clojure.core/requiring-resolve} (first form))
             (= 2 (count form)))
    (let [a (second form)]
      (when (and (seq? a) (= 'quote (first a)) (symbol? (second a)) (namespace (second a)))
        (second a)))))

(defn- analyze-requiring-resolve [form env]
  (when-not (= 2 (count form))
    (error (str "Wrong number of args (" (dec (count form)) ") passed to: clojure.core/requiring-resolve")))
  (if-let [sym (late-ref form)]
    (let [ns (normalize-ns (namespace sym))
          nm (symbol (name sym))]
      (swap! *state* update :late-refs (fnil conj #{}) [ns nm])
      {:op :late-global :ns ns :sym nm})
    (do (swap! *state* assoc :dynamic-resolve true)
        (prim-call 'requiring-resolve* {:arities {1 "rt_resolve_var"}}
                   [(analyze (second form) (non-tail env))]))))

(defn- analyze-resolve
  "(resolve 'sym): the var of a global the compiler knows, else nil. Of a
  symbol known only when it runs: a public global of the program's
  namespaces, or nil."
  [form env]
  (let [args (rest form)
        a (last args)]
    (if (and (<= 1 (count args) 2) (seq? a) (= 'quote (first a)) (symbol? (second a)))
      (let [node (try (resolve-symbol (second a) env) (catch clojure.lang.ExceptionInfo _ nil))]
        (if (= :global (:op node)) (assoc node :op :var) (const nil)))
      (do (swap! *state* assoc :dynamic-resolve true)
          (analyze (list* 'clojure.core/resolve-at-runtime* args) env)))))

(defn- var-key
  "The symbol naming dynamic var `sym`: the key of its thread bindings."
  [node]
  (symbol (:name node)))

(defn- set-root [target value env]
  (let [node (when (symbol? target) (binding [*private-ok* true] (resolve-symbol target env)))]
    (when-not (= :global (:op node)) (error (str "Can't change the root of " target)))
    {:op :set-global :id (:id node) :cname (:cname node) :lib-ns (:lib-ns node)
     :user-ns (:user-ns node) :val (analyze value (non-tail env))}))

(defn- analyze-var-key
  "(clojure.core/var-key* x): the binding key of dynamic var x, for binding."
  [[_ target]]
  (let [node (when (and (symbol? target) (not (#{"*in*" "*out*" "*err*"} (name target))))
               (try (resolve-symbol target {}) (catch clojure.lang.ExceptionInfo _ nil)))]
    (cond
      (#{"*in*" "*out*" "*err*"} (name target)) (const (symbol "clojure.core" (name target)))
      ;; *ns* reads as the namespace compiled, whatever is bound: binding it
      ;; changes nothing (code that loads code at run time has no use here)
      (= "*ns*" (name target)) (const 'clojure.core/*ns*)
      (not= :global (:op node)) (error (str "Unable to resolve var: " target " in this context"))
      (not (:dynamic node)) (error (str "Can't dynamically bind non-dynamic var: " (:name node)))
      :else (const (var-key node)))))

(defn- analyze-set! [[_ target value] env]
  (cond
    (and (symbol? target) (get-in env [:locals target :field]))
    (let [[t i] (get-in env [:locals target :field])]
      (analyze (list 'clojure.core/set-field-at* t i value) env))
    ;; (set! (.-f x) v): a mutable field
    (and (seq? target) (symbol? (first target)) (str/starts-with? (name (first target)) ".-") (= 2 (count target)))
    (analyze (list 'clojure.core/set-field* (second target) (keyword (subs (name (first target)) 2)) value) env)
    :else
  (let [node (when (symbol? target)
               (try (resolve-symbol target env) (catch clojure.lang.ExceptionInfo _ nil)))]
    (cond
      ;; a dynamic var: its binding in this thread
      (and (= :global (:op node)) (:dynamic node))
      (prim-call 'set! {:arities {2 "rt_dyn_set"}} [(const (var-key node)) (analyze value (non-tail env))])
      (= :global (:op node))
      {:op :set-global :id (:id node) :cname (:cname node) :lib-ns (:lib-ns node)
       :val (analyze value (non-tail env))}
      ;; host settings such as *warn-on-reflection*
      (and (symbol? target) (str/starts-with? (name target) "*"))
      (const nil)
      :else (error (str "Can't set! " target))))))

(defn analyze-seq [form env]
  (let [op (first form)]
    (cond
      (and (symbol? op) (special-forms op)
           (not (and (shadowable-forms op) (get-in env [:locals op]))))
      (case op
        quote (const (second form))
        if (do (when-not (<= 3 (count form) 4) (error "Wrong number of args to if"))
               {:op :if
                :test (analyze (nth form 1) (non-tail env))
                :then (analyze (nth form 2) env)
                :else (analyze (nth form 3 nil) env)})
        do (analyze-body (rest form) env)
        let* (analyze-let form env)
        loop* (analyze-loop form env)
        recur (analyze-recur form env)
        fn* (if-let [fields (seq (for [[f {[t i] :field}] (:locals env)
                                       :when (and t (some #{f} (tree-seq coll? seq (rest form))))]
                                   [f (list 'clojure.core/field-at* t i)]))]
              ;; as on the JVM, a closure has the value of a mutable field when it is made
              (analyze (list 'let* (vec (apply concat fields)) form) env)
              (analyze-fn form env nil))
        letfn* (analyze-letfn form env)
        def (analyze-def form env)
        throw {:op :throw :expr (analyze (second form) (non-tail env))}
        try (analyze-try form env)
        var (let [node (binding [*private-ok* true] (resolve-symbol (second form) env))]
              ;; a global's var is an object: its cell, deref'd when used
              (if (= :global (:op node)) (assoc node :op :var) node))
        new (analyze-new form env)
        . (analyze-dot form env)
        set! (analyze-set! form env)
        ;; (protocol-methods* P [m ...]) after a defprotocol: (.m x) calls P's m
        ;; when x has it, and P is an interface named ns.P (instance?)
        clojure.core/protocol-methods*
        (let [[_ p ms] form
              ns (if (user-mode?) (cur-ns) "clojure.core")
              q (symbol ns (name p))]
          (swap! *state* #(-> %
                              (assoc-in [:protocols q] (str (str/replace ns "-" "_") "." (name p)))
                              (update :proto-methods
                                      (fn [t] (reduce (fn [t m] (update t m (fnil (comp vec distinct conj) [])
                                                                        [q (symbol ns (name m))]))
                                                      t ms)))))
          (const nil))
        ;; (reflect* :invoke-method): a function of namespace cclojure.reflect,
        ;; which the compiler generates after the program (see cclojure.reflect)
        clojure.core/reflect*
        (let [sym (symbol (name (second form)))]
          (swap! *state* #(-> % (assoc :reflect true)
                              (update :late-refs (fnil conj #{}) ["cclojure.reflect" sym])))
          {:op :late-global :ns "cclojure.reflect" :sym sym})
        ;; (ns-publics-info* ns): {'name {:var #'ns/name :meta {...}}} of the public
        ;; globals of program namespace ns analyzed so far, for code that copies
        ;; a namespace (SCI's copy-ns); its macros are the compiler's, not here
        clojure.core/ns-publics-info*
        (let [ns (str (second form))
              globals (get-in @*state* [:ns-globals ns])]
          (when-not globals (error (str "No namespace: " ns " (or it is not compiled before this)")))
          (analyze (into {} (for [[sym info] globals
                                  :when (and (not (:private info)) (not (str/includes? (str sym) "__")))]
                              [(list 'quote sym)
                               {:var (list 'var (symbol ns (str sym)))
                                :meta (list 'quote (cond-> {:name sym}
                                                     (:dynamic info) (assoc :dynamic true)))}]))
                   env))
        ;; (protocol-iface* P): the interface the protocol P is, ns.P
        clojure.core/protocol-iface*
        (const (some-> (protocol-name (second form) env) symbol))
        ;; (type-fields* [f ...]) before a deftype: (.f x) is a field of the program's types
        clojure.core/type-fields*
        (do (swap! *state* update :type-fields (fnil into #{}) (map #(symbol (name %)) (second form)))
            (const nil))
        ;; (mutable-fields* [f this i ...] body): f is field i of this (deftype)
        clojure.core/mutable-fields*
        (analyze (nth form 2)
                 (reduce (fn [env [f t i]] (assoc-in env [:locals f] {:field [t i]}))
                         env (partition 3 (second form))))
        ns (handle-ns! form)
        (require use) (add-requires! (toplevel-requires form))
        (in-ns import refer-clojure) (const nil)
        monitor-enter (prim-call 'monitor-enter {:arities {1 "rt_monitor_enter"}} [(analyze (second form) (non-tail env))])
        monitor-exit (prim-call 'monitor-exit {:arities {1 "rt_monitor_exit"}} [(analyze (second form) (non-tail env))])
        clojure.core/set-root!* (set-root (second form) (nth form 2) env)
        clojure.core/var-key* (analyze-var-key form)
        ;; (qualified-sym* P): the symbol P in the current namespace
        clojure.core/qualified-sym* (const (symbol (if (user-mode?) (cur-ns) "clojure.core") (name (second form))))
        clojure.core/class-key*
        (let [t (second form)]
          (or (type-node t env)
              (java-class-node (str t))
              (if (or (namespace t) (re-find #"\." (name t)))
                (const (symbol (str t)))
                (error (str "Unable to resolve class or type: " t)))))
        ;; (instance-check* C x): x is an instance of a defrecord / deftype
        ;; C, else of an exception class by name
        clojure.core/instance-check*
        (let [[_ cls x] form
              local? (or (not (symbol? cls)) (get-in env [:locals cls]))
              node (when-not local? (type-node cls env))]
          (cond
            ;; a protocol, as the interface it is: implemented inline
            (and (not local?) (symbol? cls) (nil? (namespace cls)) (str/includes? (name cls) ".")
                 (protocol-name cls env))
            (analyze (list 'clojure.core/class-instance?* (list 'quote (symbol (protocol-name cls env))) x) env)
            ;; a class that is a value: (fn [c] (instance? c x))
            (or local? (and node (not (:type? (global-info node)))))
            (analyze (list 'clojure.core/instance-of-value* cls x) env)
            (= :global (:op node))
            (prim-call 'instance-of* (get p/prims 'instance-of*) [node (analyze x (non-tail env))])
            :else
            (let [full (or (:name (java-class (str cls))) (m/class-full-name cls))]
              (if (and full (not (re-find #"(Exception|Error|Throwable|ExceptionInfo)$" full)))
                (analyze (if-let [c (java-class full)]
                           (java-instance-form c x)
                           (list 'clojure.core/class-instance?* (list 'quote (symbol full)) x))
                         env)
                (analyze (list 'clojure.core/exception-instance? x (last (str/split (str cls) #"\."))) env)))))
        (java-class* clojure.core/java-class*) (declare-java-class! form)
        (Class/forName java.lang.Class/forName) (analyze (class-for-name-form form) env)
        clojure.core/var-root* (let [node (binding [*private-ok* true] (resolve-symbol (second form) env))]
                                 (if (= :global (:op node)) (assoc node :dynamic false) node))
        defmacro (define-macro! form)
        (requiring-resolve clojure.core/requiring-resolve) (analyze-requiring-resolve form env)
        (resolve clojure.core/resolve) (analyze-resolve form env)
        (exception-instance? clojure.core/exception-instance?)
        {:op :prim-call :c (str "BOOL(rt_exc_is(%1, \"" (nth form 2) "\"))")
         :args [(analyze (second form) (non-tail env))]})

      ;; @#'x: the global itself, its var never made
      (and ('#{deref clojure.core/deref} op) (not (get-in env [:locals op])) (= 2 (count form))
           (seq? (second form)) (= 'var (first (second form))))
      (let [node (analyze (second form) env)]
        (if (= :var (:op node)) (assoc node :op :global) node))

      (c-form-name op env)
      (analyze-c-form (c-form-name op env) form env)

      (and (symbol? op) (macro-fn op env))
      (let [expanded (try (expand (macro-fn op env) form)
                          ;; a macro's own error: reported at the form, without the form
                          (catch clojure.lang.ExceptionInfo e
                            (if (:cclojure/error (ex-data e))
                              (throw e)
                              (error (.getMessage e) {:form nil})))
                          (catch Exception e
                            (error (str "Error expanding macro " op ": " (.getMessage e)))))]
        (binding [*form* (if (instance? clojure.lang.IObj expanded)
                           (vary-meta expanded #(merge (select-keys (meta *form*) [:line]) (meta form) %))
                           expanded)]
          (analyze expanded env)))

      (and (symbol? op) (not (get-in env [:locals op]))
           (or (str/starts-with? (name op) ".") (str/ends-with? (name op) "."))
           (> (count (name op)) 1))
      (analyze-interop form env)

      :else
      (let [fnode (analyze op (non-tail env))
            args (mapv #(analyze % (non-tail env)) (rest form))]
        (cond
          (= :prim-val (:op fnode)) (prim-call (:sym fnode) (:spec fnode) args)
          ;; (:k m), (:k m default): a lookup, no call
          (and (keyword-node? fnode) (<= 1 (count args) 2))
          {:op :prim-call :c (if (next args) "rt_kw_get3" "rt_kw_get2")
           :args (into [(first args) fnode] (rest args))}
          :else {:op :invoke :fn fnode :args args})))))

(defn- all-const? [nodes] (every? #(= :const (:op %)) nodes))

(defn- form-meta
  "The metadata written on a form, without the reader's own and type hints."
  [form]
  (when (and (instance? clojure.lang.IObj form) (not-any? #(= "cclojure.analyzer" (namespace %)) (filter keyword? (keys (meta form)))))
    (not-empty (dissoc (meta form) :line :column :end-line :end-column :file :tag :rettag))))

(defn- with-meta-form? [form]
  (and (or (vector? form) (map? form) (set? form)
           (and (seq? form) (or (= 'fn* (first form))
                                (and (= 'quote (first form)) (form-meta (second form))))))
       (or (form-meta form) (= 'quote (when (seq? form) (first form))))))

(declare analyze-form)

(defn- analyze*
  "analyze-form, the node marked with its :line if it is of a kind that can
  throw, for the frames of a --debug build."
  [form env]
  (binding [*form* (if (and (seq? form) (meta form)) form *form*)]
    (let [node (analyze-form form env)]
      (if (and (#{:prim-call :invoke :throw :c-expr} (:op node)) (not (:line node)))
        (if-let [l (or (:line (meta *form*)) *toplevel-line*)]
          (assoc node :line l)
          node)
        node))))

(defn analyze
  "The node of a form. The metadata on a literal collection, a function or
  what is quoted becomes its value's."
  [form env]
  (if (with-meta-form? form)
    (let [quoted? (and (seq? form) (= 'quote (first form)))
          m (form-meta (if quoted? (second form) form))]
      (prim-call 'with-meta (get p/prims 'with-meta)
                 [(analyze* form (non-tail env)) (if quoted? (const m) (analyze m (non-tail env)))]))
    (analyze* form env)))

(defn- analyze-form [form env]
  (cond
    (and (symbol? form) (#{"clojure.lang.PersistentQueue" "PersistentQueue"} (namespace form))
         (= "EMPTY" (name form)))
    {:op :prim-call :c "rt_queue_empty()" :args []}

    ;; a protocol as the JVM's interface of it, ns.P: a class, so its name
    (and (symbol? form) (nil? (namespace form)) (str/includes? (name form) ".")
         (not (get-in env [:locals form])) (protocol-name form env))
    (const (symbol (protocol-name form env)))

    ;; the JVM's standard streams: this program's (not rebound by binding)
    (and (symbol? form) (#{"System" "java.lang.System"} (namespace form)) (#{"out" "err" "in"} (name form)))
    {:op :prim-call :c (str "rt_std_" (name form) "()") :args []}

    (symbol? form)
    (case (symbol (name form))
      *command-line-args* {:op :prim-call :c "rt_command_line()" :args []}
      *in* {:op :prim-call :c "rt_cur_in()" :args []}
      *out* {:op :prim-call :c "rt_cur_out()" :args []}
      *err* {:op :prim-call :c "rt_cur_err()" :args []}
      *ns* (const (symbol (if (user-mode?) (cur-ns) "clojure.core")))
      ;; as values: loading code at run time, which a compiled program cannot
      (require use refer-clojure) (if (or (get-in env [:locals form])
                                          (not (contains? #{nil "clojure.core"} (namespace form)))
                                          (and (nil? (namespace form)) (shadowed-by-global? form)))
                                    (resolve-symbol form env)
                                    (resolve-symbol 'clojure.core/load-at-runtime* env))
      instance? (if (get-in env [:locals form])
                  (resolve-symbol form env)
                  (resolve-symbol 'clojure.core/instance-of-value* env))
      (if-let [cls (or (:name (java-class (str form))) (m/class-full-name form))]
        ;; a class as a value is what (class x) gives: a symbol, unless
        ;; the program has a type or a var of that name
        (or (try (resolve-symbol form env) (catch clojure.lang.ExceptionInfo _ nil))
            (type-node form env)
            (java-class-node cls)
            (const (symbol cls)))
        (if (and (nil? (namespace form)) (not (get-in env [:locals form]))
                 (or (str/includes? (name form) ".") (get (:imports @*state*) form)))
          ;; sci.lang.Type: a type of the program, by its JVM class name
          (or (type-node form env) (resolve-symbol form env))
          (resolve-symbol form env))))

    (seq? form)
    (if (empty? form) (const ()) (analyze-seq form env))

    (vector? form)
    (let [items (mapv #(analyze % (non-tail env)) form)]
      (if (all-const? items)
        (const (mapv :val items))
        {:op :prim-call :varargs "rt_vector_n" :args items}))

    (map? form)
    (let [items (mapv #(analyze % (non-tail env)) (mapcat identity form))]
      (if (all-const? items)
        (const (apply array-map (map :val items)))
        {:op :prim-call :varargs "rt_map_lit_n" :args items}))

    (set? form)
    (let [items (mapv #(analyze % (non-tail env)) form)]
      (if (all-const? items)
        (const (set (map :val items)))
        {:op :prim-call :varargs "rt_set_lit_n" :args items}))

    (or (nil? form) (boolean? form) (number? form) (string? form) (keyword? form)
        (char? form) (instance? java.util.regex.Pattern form) (uuid? form) (instance? java.util.Date form))
    (const form)

    ;; a JVM twin's Var in a macro's expansion (SCI's copy-ns): the program's
    ;; var of that name; a macro's has no run-time value, so a var whose value
    ;; says so when called
    (var? form)
    (let [sym (symbol form)]
      (if (:macro (meta form))
        (analyze `(clojure.core/local-var*
                   (fn [& _#] (throw (UnsupportedOperationException.
                                      ~(str "macro " sym " is not available at run time")))))
                 env)
        (analyze (list 'var sym) env)))

    :else (error (str "Unsupported literal: " (pr-str form) " (" (type form) ")"))))

;; ------------------------------------------------------------ top level

(def empty-env {:locals {} :depth 0 :scopes [] :loop nil})

(defn- expand-head [form]
  (loop [form form]
    (if (and (seq? form) (symbol? (first form)) (not (special-forms (first form))))
      (if-let [f (macro-fn (first form) empty-env)]
        (recur (binding [*form* form]
                 (try (expand f form)
                      ;; a macro's own error: reported at the form
                      (catch clojure.lang.ExceptionInfo e
                        (if (:cclojure/error (ex-data e)) (throw e) (error (.getMessage e) {:form nil}))))))
        form)
      form)))

(declare analyze-toplevel*)

(defn analyze-toplevel
  "Analyzes one top-level form; returns a seq of
  {:node ast :defines id-or-nil :refs #{ids} :mode kw}."
  [form]
  (binding [*toplevel-line* (or (:line (meta form)) *toplevel-line*)
            *toplevel-file* (or (:file (meta form)) *toplevel-file*)]
    (analyze-toplevel* form)))

(defn- analyze-toplevel* [form]
  (let [form (if (assert-expr-def? form)
               (note-assert-method!)
               (binding [*form* form] (expand-head form)))]
    (if (and (seq? form) (= 'do (first form)))
      ;; each form of a top-level do is a top-level form, for the JVM twin too
      (doall (mapcat (fn [f] (mirror-note! f) (analyze-toplevel f)) (rest form)))
      (binding [*refs* (atom #{})
                *form* form]
        (let [node (analyze form empty-env)]
          [{:node (assoc node :top-line *toplevel-line* :top-file (source-file))
            :defines (when (= :def (:op node)) (:id node))
            :refs @*refs*
            :mode (:mode @*state*)}])))))
