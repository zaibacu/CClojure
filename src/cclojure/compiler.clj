(ns cclojure.compiler
  "Reads a Clojure program (an entry file and the namespaces it requires),
  analyzes it after the prelude, and emits one C module per namespace. Also
  compiles the prelude into the library modules, and drives the system C
  compiler to produce an executable."
  (:require [cclojure.analyzer :as a]
            [cclojure.deps :as deps]
            [cclojure.emit :as e]
            [cclojure.macro-host]
            [cclojure.progress :as p]
            [cclojure.reflect :as reflect]
            [cclojure.test-macros :as tm]
            [cclojure.versions :as versions]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str])
  (:import [clojure.lang LineNumberingPushbackReader]
           [java.security MessageDigest]))

;; ----------------------------------------------------------------- reading

(def reader-features
  "Reader conditional features, tried in the order a conditional lists them:
  `:cclj` for code written for cclojure, then `:clj`, so that portable code
  written for the JVM works unchanged. (As babashka does with `:bb`: a
  library puts its `:cclj` branch before its `:clj` one.)"
  #{:cclj :clj})

(defn- protected-ns?
  "A namespace of the compiler's own JVM (clojure.core, clojure.string, ...),
  which a program's twin must not change; a clojure.* library only the
  program has (clojure.tools.reader, say) is the program's."
  [sym]
  (let [s (str sym)
        path (-> s (str/replace "-" "_") (str/replace "." "/"))]
    (or (= s "user") (some #(str/starts-with? s %) ["cclojure." "java." "javax."])
        (and (str/starts-with? s "clojure.")
             (boolean (some #(io/resource (str path %)) [".clj" ".cljc" "__init.class"]))))))

(defn- reset-ns!
  "Namespace `sym` with no vars or aliases of its own (one compilation's
  leftovers must not leak into the next). The namespace object is kept, as
  aliases to it may already exist."
  [sym]
  (let [n (create-ns sym)]
    (when-not (protected-ns? sym)
      (doseq [[s v] (ns-map n) :when (var? v)] (ns-unmap n s))
      (doseq [[a _] (ns-aliases n)] (ns-unalias n a)))
    n))

(defn- lib-ns
  "The JVM namespace a required lib stands for: the real one for the
  clojure.* libraries the compiler can load, else an (empty) namespace of
  that name."
  [lib]
  (or (when (and (str/starts-with? (str lib) "clojure.") (not (str/starts-with? (str lib) "clojure.java.")))
        (try (require lib) (find-ns lib) (catch Throwable _ nil)))
      (create-ns lib)))

(defn- refer-vars!
  "Refers in `n` what its ns form says it refers of `lib`, so that
  syntax-quote qualifies `deftest as clojure.test/deftest. A namespace of the
  program is not read yet: its vars are made here, unbound (see
  cclojure.analyzer/mirror-refer!, which refers them again once they have
  values), and what `:refer :all` would take of it is not known."
  [^clojure.lang.Namespace n lib refer]
  (let [from (lib-ns lib)]
    (doseq [s (if (= :all refer) (keys (ns-publics from)) refer)
            :let [v (or (get (ns-interns from) s)
                        (when-not (protected-ns? lib) (intern from (with-meta s nil))))]
            :when v]
      (a/refer-var! n s v))))

(defn- reading-ns
  "The JVM namespace a program namespace is read in, and in which its
  definitions are evaluated at compile time for macros (see
  cclojure.analyzer/mirror-flush!): clojure.core referred as its ns form
  says, and its aliases set up, so that syntax-quote qualifies symbols as
  the JVM would."
  ([sym] (reading-ns sym nil))
  ([sym ns-form]
   (let [n (reset-ns! sym)
         clauses (drop 2 ns-form)
         rc (some #(when (and (seq? %) (= :refer-clojure (first %))) (apply hash-map (rest %))) clauses)]
     (binding [*ns* n] (apply refer 'clojure.core (mapcat identity rc)))
     (doseq [{:keys [lib as refer]} (when ns-form (:requires (a/parse-ns-form ns-form)))]
       (when (and as (not= (symbol (str as)) sym))
         (.addAlias n (symbol (str as)) (lib-ns lib)))
       (when refer (refer-vars! n lib refer)))
     n)))

(declare ns->path display-path)

(defn- load-target
  "The file a top-level (load \"path\") reads, as Clojure resolves it: a
  path without a leading slash is relative to the current namespace's
  directory, one with it to the source root. `file` is the file read now."
  [^java.io.File file ^String path]
  (let [ns-dir (str/join "/" (butlast (str/split (ns->path (ns-name *ns*)) #"/")))
        rel (if (str/starts-with? path "/") (subs path 1) (str (when (seq ns-dir) (str ns-dir "/")) path))
        depth (count (re-seq #"/" (ns->path (ns-name *ns*))))
        root (loop [d (.getParentFile (.getCanonicalFile file)) n depth]
               (if (or (zero? n) (nil? d)) d (recur (.getParentFile d) (dec n))))]
    (when root
      (first (for [ext [".clj" ".cljc"]
                   :let [f (io/file root (str rel ext))]
                   :when (.isFile f)]
               f)))))

(defn read-forms
  "Reads every form of `src`. Symbols in syntax-quote resolve against the
  namespace declared by the program's ns form (or user). With `file`, a
  top-level (load \"part\") is replaced by the forms of that file, read in
  the current namespace (its (in-ns 'this-ns) dropped), as the JVM loads it."
  ([src initial-ns] (read-forms src initial-ns nil))
  ([^String src initial-ns file]
   (let [rdr (LineNumberingPushbackReader. (java.io.StringReader. src))]
     (binding [*ns* (if (symbol? initial-ns) (reading-ns initial-ns) initial-ns)
               *read-eval* false]
       (loop [forms []]
         (let [form (read {:eof ::eof :read-cond :allow :features reader-features} rdr)]
           (cond
             (= form ::eof) forms
             (and file (seq? form) (= 'load (first form)) (seq (rest form)) (every? string? (rest form)))
             (recur (reduce (fn [acc p]
                              (let [f (or (load-target file p)
                                          (throw (ex-info (str "Could not locate " p ".clj for (load " (pr-str p) ") in " file)
                                                          {:cclojure/error true :file (str file)})))
                                    cur (ns-name *ns*)]
                                (into acc (comp (remove #(and (seq? %) (= 'in-ns (first %))
                                                              (= (list 'quote cur) (second %))))
                                                (map #(if (instance? clojure.lang.IObj %)
                                                        (vary-meta % assoc :file (display-path f))
                                                        %)))
                                      (read-forms (slurp f) *ns* f))))
                            forms (rest form)))
             :else
             (do (when (and (seq? form) (= 'ns (first form)) (symbol? (second form)))
                   (set! *ns* (reading-ns (second form) form)))
                 (recur (conj forms form))))))))))

(def ^:private prelude-forms
  (delay (read-forms (slurp (io/resource "cclojure/prelude.clj")) (the-ns 'clojure.core))))

;; --------------------------------------------------------------- compiling

(defn- analyze-all [forms]
  (reduce (fn [acc f]
            (let [items (a/analyze-toplevel f)]
              (a/mirror-note! f)
              (into acc items)))
          [] forms))

(defn- analyze-prelude []
  (analyze-all @prelude-forms))

(defn- cerror [msg & [data]]
  (throw (ex-info msg (merge {:cclojure/error true} data))))

(defn provided-ns?
  "Namespaces provided by the compiler rather than by source files."
  [ns]
  (let [ns (str ns)]
    (or (contains? a/lib-prefixes ns)
        (= ns "cclojure.c")
        (str/starts-with? ns "java.")
        (str/starts-with? ns "javax."))))

(defn- optional-ns?
  "Namespaces that are skipped when no source file provides them: the other
  clojure.* libraries of the JVM (clojure.pprint, clojure.edn, ...), whose
  functions the compiler implements where it supports them. A source file
  wins: clojure.data.json, say, comes from a library on the source path."
  [ns]
  (str/starts-with? (str ns) "clojure."))

(defn ns->path
  "app.my-util -> app/my_util (without extension), as Clojure looks it up."
  [ns]
  (-> (str ns) (str/replace "-" "_") (str/replace "." "/")))

(defn- ns-form [forms]
  (first (filter #(and (seq? %) (= 'ns (first %)) (symbol? (second %))) forms)))

(defn- source-root
  "The source root implied by a file declaring namespace `ns`: for
  src/app/main.clj declaring app.main, src. Nil if the path doesn't match."
  [^java.io.File file ns]
  (let [parts (str/split (ns->path ns) #"/")
        f (.getCanonicalFile file)
        stem (str/replace (.getName f) #"\.clj[cs]?$" "")]
    (when (= stem (last parts))
      (loop [dir (.getParentFile f) more (butlast parts)]
        (cond (empty? more) dir
              (and dir (= (.getName dir) (last more))) (recur (.getParentFile dir) (butlast more))
              :else nil)))))

(defn- find-ns-file
  "[file root] of namespace `ns` in the first source root holding it."
  [ns roots]
  (first (for [r roots ext [".clj" ".cljc"]
               :let [f (deps/find-in-root r (str (ns->path ns) ext))]
               :when f]
           [f r])))

(defn- display-path
  "Path of `f` for messages: relative to the working directory when inside it."
  [^java.io.File f]
  (let [cwd (str (.getCanonicalFile (io/file ".")) "/")
        p (str (.getCanonicalFile f))]
    (if (str/starts-with? p cwd) (subs p (count cwd)) (str f))))

(defn- load-file-forms [^java.io.File f expected-ns]
  (let [path (display-path f)]
    (try
      (let [forms (read-forms (slurp f) expected-ns f)]
        {:file path :forms forms})
      (catch clojure.lang.ExceptionInfo e (throw e))
      (catch Exception e
        (cerror (str "Reading " path ": " (.getMessage (or (.getCause e) e))) {:file path})))))

(def ^:private bundled
  "Namespaces whose source comes with the compiler, unless the program has
  its own: {ns {:path resource :macros {sym fn}}}."
  {"clojure.test" {:path "cclojure/lib/clojure/test.clj" :macros tm/macros}})

(defn- load-bundled [ns]
  (when-let [{:keys [path]} (bundled ns)]
    (let [text (slurp (io/resource path))]
      {:file path :forms (read-forms text (symbol ns))
       :lib {:name ns :key (str "bundled-" (deps/sha1 text))}})))

(defn- imported-classes
  "The full names of the classes an ns form's :import names."
  [nsf]
  (for [clause (rest nsf)
        :when (and (seq? clause) (= :import (first clause)))
        spec (rest clause)
        nm (cond (symbol? spec) [(str spec)]
                 (sequential? spec) (map #(str (first spec) "." %) (rest spec))
                 :else [])]
    nm))

(def ^:private class-index
  "The resource in which a library says which of its namespaces declare Java
  classes (java-class*): {class namespace}."
  "cclojure/java-classes.edn")

(defn- indexed-classes
  "{class namespace}, strings, of every class-index in the source roots."
  [roots]
  (into {} (for [r (reverse roots)
                 :let [f (deps/find-in-root r class-index)]
                 :when f
                 [c n] (edn/read-string (slurp f))]
             [(str c) (str n)])))

(defn- mentioned-classes
  "Those of the classes (a predicate on full names) that forms import or name."
  [forms class?]
  (let [imports (some-> (ns-form forms) imported-classes)
        named (for [f forms x (tree-seq coll? seq f)
                    :when (symbol? x)
                    c [(namespace x) (name x) (str/replace (name x) #"\.$" "")]
                    :when (and c (class? c))]
                c)]
    (distinct (filter class? (concat imports named)))))

(defn- link-java-classes!
  "A namespace that imports or names a Java class another namespace of the
  program declares (java-class*) comes after it: it requires it, as it
  would require a library, unless that one requires it in turn. Then the
  load order again puts what is required first."
  [units order]
  (let [flat (fn flat [f] (if (and (seq? f) (= 'do (first f))) (mapcat flat (rest f)) [f]))
        declared (into {} (for [n @order
                                f (mapcat flat (:forms (get @units n)))
                                :when (and (seq? f) ('#{java-class* clojure.core/java-class*} (first f)) (symbol? (second f)))]
                            [(str (second f)) n]))]
    (when (seq declared)
      (let [deps (fn deps [n seen]
                   (reduce (fn [seen r] (if (seen r) seen (deps r (conj seen r)))) seen (:requires (get @units n))))]
        (doseq [n @order
                :let [providers (distinct (map declared (mentioned-classes (:forms (get @units n)) declared)))]
                p providers
                :when (and (not= p n)
                           (not (some #{p} (:requires (get @units n))))
                           (not (contains? (deps p #{}) n)))]
          (swap! units update-in [n :requires] conj p))
        ;; dependencies first again, the earlier order kept where it can be
        (let [placed (atom []) done (atom #{})]
          (letfn [(place [n]
                    (when-not (@done n)
                      (swap! done conj n)
                      (doseq [r (:requires (get @units n)) :when (get @units r)] (place r))
                      (swap! placed conj n)))]
            (run! place @order))
          (reset! order @placed))))))

(defn load-program
  "Reads the entry files and, transitively, every namespace they require,
  found in the roots implied by the entry files, `source-paths`, then
  `dep-roots` (source roots from deps.edn, see cclojure.deps/resolve-deps).
  Returns {:units [{:ns str :file path :forms [...] :requires [str]
  :lib {:name :key}|nil}] in load order (dependencies first), :entries [ns
  str per entry file]}. :lib is the library a namespace came from."
  [entry-files source-paths & [dep-roots]]
  (p/stage "reading sources")
  (let [entries (for [f entry-files]
                  (let [file (io/file f)
                        {:keys [forms]} (load-file-forms file 'user)
                        nsf (ns-form forms)
                        ns (if nsf (second nsf) 'user)]
                    {:file f :forms forms :ns (str ns)
                     :root (when nsf (source-root file ns))
                     :dir (.getParentFile (.getCanonicalFile file))}))
        _ (doseq [[ns es] (group-by :ns entries) :when (> (count es) 1)]
            (cerror (str "Namespace " ns " is in several entry files: " (str/join ", " (map :file es)))))
        roots (concat (map (fn [d] {:dir d})
                           (distinct (keep identity (concat (map :root entries)
                                                            (map io/file source-paths)
                                                            (map :dir entries)))))
                      dep-roots)
        units (atom {})
        order (atom [])]
    (letfn [(requires-of [forms]
              (vec (distinct (for [f forms
                                   :when (and (seq? f) (#{'ns 'require 'use} (first f)))
                                   {:keys [lib]} (if (= 'ns (first f))
                                                   (:requires (a/parse-ns-form f))
                                                   (a/toplevel-requires f))
                                   :when (not (provided-ns? lib))]
                               (str lib)))))
            (late-of [forms]
              ;; (requiring-resolve 'ns/sym) anywhere: ns is loaded later
              (vec (distinct (for [f forms
                                   x (tree-seq coll? seq f)
                                   :let [sym (a/late-ref x)]
                                   :when sym
                                   :let [lib (namespace sym)]
                                   :when (not (provided-ns? lib))]
                               lib))))
            (load-ns [r file ns path]
              (if-let [[f root] (find-ns-file r roots)]
                (let [{rforms :forms rfile :file} (load-file-forms f (symbol r))
                      declared (some-> (ns-form rforms) second str)]
                  (when-not (= declared r)
                    (cerror (str "Namespace " r " not declared in " rfile
                                 (when declared (str " (it declares " declared ")")))
                            {:file rfile}))
                  (visit r rfile rforms (conj path ns) (:lib root)))
                (if-let [{:keys [file forms lib]} (load-bundled r)]
                  (do (visit r file forms (conj path ns) lib)
                      (swap! units assoc-in [r :bundled] true))
                  (if (optional-ns? r)
                    (swap! units assoc r {:state :skipped})
                    (cerror (str "Could not locate " (ns->path r) ".clj or " (ns->path r)
                                 ".cljc on source path (required by " ns ")")
                            {:file file})))))
            (visit [ns file forms path lib]
              (let [reqs (requires-of forms)]
                (swap! units assoc ns {:ns ns :file file :forms forms :requires reqs :state :loading :lib lib})
                (doseq [r reqs]
                  (case (get-in @units [r :state])
                    :loading (cerror (str "Cyclic load dependency: "
                                          (str/join " -> " (concat (drop-while #(not= % r) path) [ns r])))
                                     {:file file})
                    (:done :skipped) nil
                    (load-ns r file ns path)))
                (swap! units assoc-in [ns :state] :done)
                (p/step (count (swap! order conj ns)) nil ns)))
            (visit-late [ns]
              (let [{:keys [file forms]} (get @units ns)]
                (doseq [r (late-of forms) :when (not (get @units r))]
                  (load-ns r file ns [])
                  (visit-late r))))]
      (doseq [{:keys [ns file forms]} entries]
        (when-not (get @units ns)
          (visit ns (str file) forms [] nil)))
      ;; then what requiring-resolve names, the namespaces a library says
      ;; declare the Java classes named, and what those require
      (let [indexed (indexed-classes roots)]
        (loop [seen #{}]
          (let [nss (doall (remove seen (filter #(= :done (get-in @units [% :state])) @order)))]
            (when (seq nss)
              (doseq [n nss]
                (visit-late n)
                (when (seq indexed)
                  (let [{:keys [file forms]} (get @units n)]
                    (doseq [c (mentioned-classes forms indexed)
                            :let [r (indexed c)]
                            :when (not (get @units r))]
                      (load-ns r file n [])))))
              (recur (into seen nss))))))
      (link-java-classes! units order)
      (let [loaded (set @order)]
        {:units (mapv #(-> (get @units %)
                           (dissoc :state)
                           (update :requires (fn [rs] (filterv loaded rs))))
                      @order)
         :entries (mapv :ns entries)}))))

(defn test-namespaces
  "What to test for the command line's `paths`: {:nss [symbols] :roots
  [dirs]}. A file is its namespace; a directory, the namespaces below it
  whose names end in -test. `only` (names), if any, picks among them."
  [paths only]
  (let [clj? #(re-find #"\.cljc?$" (str %))
        found (for [p paths
                    :let [f (io/file p)
                          _ (when-not (.exists f) (cerror (str "No such file or directory: " p)))
                          dir? (.isDirectory f)]
                    ^java.io.File x (if dir?
                                      (sort (filter #(re-find #"_test\.cljc?$" (str %)) (file-seq f)))
                                      [f])
                    :when (and (.isFile x) (clj? x))
                    :let [ns (some-> (ns-form (:forms (load-file-forms x 'user))) second)]
                    :when (or ns (not dir?))]
                (do (when-not ns (cerror (str "No ns form in " x)))
                    {:ns ns :root (or (source-root x ns)
                                      (cerror (str "Namespace " ns " should not be in a file of this name") {:file (str x)}))}))
        wanted (set (map symbol only))
        picked (if (seq only) (filter (comp wanted :ns) found) found)]
    (when-let [missing (seq (remove (set (map :ns found)) wanted))]
      (cerror (str "No test namespace " (str/join ", " missing) " in " (str/join " " paths))))
    (when (empty? picked)
      (cerror (str "No tests (*_test.clj, *_test.cljc) in " (str/join " " paths))))
    {:nss (distinct (map :ns picked)) :roots (distinct (map (comp str :root) found))}))

(defn- check-c-names [nss]
  (doseq [[prefix group] (group-by a/ns-c-prefix nss)]
    (when (> (count group) 1)
      (cerror (str "Namespaces " (str/join " and " group) " map to the same C name " prefix)))
    ;; its header would shadow a runtime or library header
    (when (or (= prefix "cclj") (str/starts-with? prefix "cclj_")
              (contains? (set (map a/ns-c-prefix (keys a/lib-prefixes))) prefix))
      (cerror (str "Namespace name " (first group) " is reserved by the C runtime")))))

(defn- test-hook-items
  "Tells clojure.test of the function test-ns-hook of `ns`, if it has one."
  [ns requires]
  (when (and (some #{"clojure.test"} requires)
             (contains? (:bundled @a/*state*) "clojure.test")
             (get-in @a/*state* [:ns-globals ns 'test-ns-hook]))
    (a/analyze-toplevel (list 'clojure.test/set-ns-hook* (list 'quote (symbol ns)) 'test-ns-hook))))

(defn- analyze-units
  "Analyzes the prelude, then each unit in order, in the current a/*state*.
  Returns [{:ns :items}]."
  [units]
  (p/stage "analyzing")
  (analyze-prelude)
  (p/each
   units :ns
   (fn [{:keys [ns file forms requires] :as unit}]
     (do (a/enter-ns! ns)
         (when (:bundled unit)
           (swap! a/*state* #(-> (update % :bundled (fnil conj #{}) ns)
                                 (assoc-in [:ns-macros ns] (:macros (bundled ns))))))
         (swap! a/*state* assoc :file file)
         (try {:ns ns :items (map :node (into (analyze-all forms) (test-hook-items ns requires)))}
              (catch clojure.lang.ExceptionInfo e
                (throw (ex-info (.getMessage e) (update (ex-data e) :file #(or % file)) e))))))))

(defn- with-reflect
  "[analyzed units], with namespace cclojure.reflect analyzed after the
  others when the program uses reflect* (see cclojure.reflect)."
  [analyzed units]
  (if-not (:reflect @a/*state*)
    [analyzed units]
    (let [ns reflect/reflect-ns
          unit {:ns ns :file "cclojure/reflect.clj" :requires (vec (distinct (map :ns units)))}]
      (p/stage "generating the reflection table")
      (a/enter-ns! ns)
      (swap! a/*state* assoc :file (:file unit))
      (let [forms (reflect/forms)]
        (a/enter-ns! ns)
        [(conj (vec analyzed) {:ns ns :items (map :node (analyze-all forms))})
         (conj (vec units) unit)]))))

(defn- share-late-refs!
  "The globals requiring-resolve names are seen outside their file."
  []
  (doseq [[ns nm] (:late-refs @a/*state*)
          :when (get-in @a/*state* [:ns-globals ns nm])]
    (swap! a/*state* assoc-in [:ns-globals ns nm :shared] true)))

(defn- emit-units
  "{file-name text} of the C modules of analyzed units. `entry-ns` (or nil, for
  a library) gets main() instead of a header."
  [analyzed units entry-ns]
  (let [globals (:ns-globals @a/*state*)
        c-info (:c-info @a/*state*)
        c-defs (:c-defs @a/*state*)
        c-cb-defs (:c-cb-defs @a/*state*)
        uses (versions/global-uses (mapcat :items analyzed))]
    (p/stage "generating C")
    (into {}
          (p/each-cat (map vector analyzed units) (comp :ns first)
                  (fn [[{:keys [ns items]} {:keys [requires lib]}]]
                    (let [entry? (= ns entry-ns)
                          {:keys [c h]} (e/emit-ns-unit
                                         {:ns ns :items items :entry? entry?
                                          :entry-shared? (and entry? (boolean (some #(some #{ns} (:requires %)) units)))
                                          :globals (vals (get globals ns))
                                          :requires requires
                                          ;; a library is compiled once, whatever program uses it
                                          :stable (if lib
                                                    #{}
                                                    (versions/stable-fns (versions/unit-fns items) (vals (get globals ns)) uses
                                                                         (:dynamic-resolve @a/*state*)))
                                          :c-includes (get-in c-info [ns :includes])
                                          :c-defs (get c-defs ns)
                                          :c-cb-defs (get c-cb-defs ns)
                                          :main (when entry? (get-in globals [ns '-main :cname]))})]
                      (cond-> [[(str (a/ns-c-prefix ns) ".c") c]]
                        h (conj [(str (a/ns-c-prefix ns) ".h") h]))))))))

(defn- native-info
  "C sources and flags namespaces `nss` (default: all analyzed ones) asked for
  with cclojure.c: {:sources [paths] :cflags [...] :ldflags [...]}."
  ([] (native-info (keys (:c-info @a/*state*))))
  ([nss]
   (let [infos (keep #(get (:c-info @a/*state*) %) nss)
         all (fn [k] (vec (distinct (mapcat k infos))))]
     {:sources (all :sources)
      :cflags (into (vec (mapcat #(vector "-iquote" %) (all :include-dirs))) (all :cflags))
      :ldflags (all :ldflags)})))

(defn- lib-info
  "What building needs to know about the namespaces that came from libraries
  (deps.edn): {:modules {c-file-name lib-key} :native {lib-key {:sources
  :cflags}}}. Their objects are cached per library; see build-c."
  [units]
  (let [lib-units (filter :lib units)]
    {:modules (into {} (for [{:keys [ns lib]} lib-units]
                         [(str (a/ns-c-prefix ns) ".c") (:key lib)]))
     :native (into {} (for [[k us] (group-by (comp :key :lib) lib-units)]
                        [k (select-keys (native-info (map :ns us)) [:sources :cflags])]))}))

(defn dep-roots
  "Source roots from deps.edn: `deps-file`, or the working directory's
  deps.edn unless `no-deps`."
  [{:keys [deps-file aliases no-deps]}]
  (when-not no-deps
    (when-let [f (or deps-file (deps/default-deps-file))]
      (p/stage "resolving deps.edn")
      (deps/resolve-deps f aliases))))

(defn compile-program
  "Compiles a program: the entry file and the namespaces it requires, from
  `source-paths` and deps.edn (see dep-roots).
  Returns {:entry c-file-name :files {file-name text} :native {...} :libs
  {...}}: one .c per namespace, plus a .h for each required (non-entry)
  namespace. Library functions are not included: modules include the
  library headers and link against libcclj.a. :native holds every C source
  and flag the program needs; :libs tells which modules and sources belong
  to libraries (see lib-info). `debug` is nil, or for a debug build what its
  symbols show: :clj (the Clojure source) or :c (the generated C)."
  [entry-file {:keys [source-paths debug] :as opts}]
  (let [{:keys [units entries]} (load-program [entry-file] source-paths (dep-roots opts))
        entry-ns (first entries)]
    (check-c-names (map :ns units))
    (binding [a/*state* (a/new-state) e/*debug* debug]
      (swap! a/*state* assoc :entry-ns entry-ns)
      (let [[analyzed units] (with-reflect (analyze-units units) units)]
        (share-late-refs!)
        {:entry (str (a/ns-c-prefix entry-ns) ".c")
         :files (emit-units analyzed units entry-ns)
         :native (native-info)
         :libs (lib-info units)}))))

(def lib-api-file "cclj_lib_api.c")

(defn compile-lib
  "Compiles the namespaces of `files` (and those they require) into a library
  whose C API is their ^:export functions, named <prefix>_<fn>.
  Returns {:prefix :header text :exports [c names]
           :files {file-name text}}, :files holding the modules, the wrappers
  (cclj_lib_api.c) and the header (as include/<prefix>.h)."
  [files {:keys [source-paths prefix debug] :as opts}]
  (let [{:keys [units entries]} (load-program files source-paths (dep-roots opts))
        file-of (into {} (map (juxt :ns :file) units))]
    (check-c-names (map :ns units))
    (when-not (re-matches #"[A-Za-z_][A-Za-z0-9_]*" prefix)
      (cerror (str "Library prefix \"" prefix "\" is not a C identifier (use --prefix)")))
    (binding [a/*state* (a/new-state) e/*debug* debug]
      (let [[analyzed units] (with-reflect (analyze-units units) units)
            exports (:exports @a/*state*)
            sigs (mapv #(e/export-signature prefix (assoc % :file (file-of (:ns %)))) exports)
            reserved (set (map #(str prefix %) (cond-> ["_init" "_last_error" "_free"]
                                                  (e/uses-handles? sigs) (conj "_release_handle"))))]
        (share-late-refs!)
        (doseq [s sigs]
          (when (:private s)
            (cerror (str "Cannot export private " (:ns s) "/" (:sym s)) {:file (:file s) :line (:line s)}))
          (when (reserved (:c-name s))
            (cerror (str "Exported name " (:c-name s) " is reserved by the library API")
                    {:file (:file s) :line (:line s)})))
        (doseq [[n ss] (group-by :c-name sigs) :when (> (count ss) 1)]
          (cerror (str "Exported functions " (str/join " and " (map #(str (:ns %) "/" (:sym %)) ss))
                       " share the C name " n " (give one a name with ^{:export \"c_name\"})")))
        (when (empty? sigs)
          (binding [*out* *err*]
            (println "warning: the library exports no functions (mark them with ^:export)")))
        (let [header-path (str "include/" prefix ".h")
              {:keys [h c]} (e/emit-lib-api {:prefix prefix :sigs sigs :init-nss entries
                                             :header-include header-path})]
          {:prefix prefix
           :native (native-info)
           :libs (lib-info units)
           :header h
           :exports (concat (sort reserved) (map :c-name sigs))
           :files (assoc (emit-units analyzed units nil)
                         lib-api-file c
                         header-path h)})))))

(defn compile-string
  "C source of a single-namespace program given as text (requires of
  program namespaces are not followed)."
  [src]
  (let [f (java.io.File/createTempFile "cclj" ".clj")]
    (try (spit f src)
         (let [{:keys [entry files]} (compile-program (str f) {})]
           (when (> (count files) 1)
             (cerror "compile-string cannot compile programs with several namespaces"))
           (files entry))
         (finally (.delete f)))))

(defn compile-library
  "Compiles the prelude into one C module per namespace.
  Returns {file-name text}: <ns>.c and <ns>.h for each namespace."
  [debug]
  (binding [a/*state* (a/new-state) e/*debug* debug]
    (let [items (analyze-prelude)
          globals (vals (:core-globals @a/*state*))
          clashes (for [[c gs] (group-by :cname globals) :when (> (count gs) 1)] [c (map :sym gs)])
          _ (when (seq clashes)
              (throw (ex-info (str "Library C names clash: " (pr-str clashes)) {})))
          by-ns (group-by #(or (:lib-ns (:node %)) "clojure.core") items)]
      (into {}
            (mapcat (fn [[ns ns-items]]
                      (let [{:keys [c h]} (e/emit-library-unit ns (map :node ns-items))
                            base (str/replace ns "." "_")]
                        [[(str base ".c") c] [(str base ".h") h]])))
            by-ns))))

;; ---------------------------------------------------------------- building

(def runtime-files ["cclj.h" "gc.c" "core.c" "num.c" "coll.c" "array.c" "io.c" "str.c" "regex.c" "unicode.h" "crypto.c" "ffi.c" "thread.c" "proto.c" "edn.c" "jdk.c"])

(def ^:private compiler-sources
  ["cclojure/prelude.clj" "cclojure/analyzer.clj" "cclojure/emit.clj" "cclojure/compiler.clj"
   "cclojure/macros.clj" "cclojure/prims.clj" "cclojure/test_macros.clj" "cclojure/escape.clj"
   "cclojure/types.clj" "cclojure/versions.clj"])

(defn- runtime-sources
  "Every C file of the runtime: the hand-written runtime plus the compiled
  library. A debug build's cclj.h says it is one, so all that includes it agrees."
  [debug]
  (merge (into {} (for [f runtime-files] [f (slurp (io/resource (str "cclojure/runtime/" f)))]))
         (when debug
           {"cclj.h" (str "#define RT_DEBUG 1\n#line 1\n" (slurp (io/resource "cclojure/runtime/cclj.h")))})
         (compile-library debug)))

(defn- sha1 [^String s]
  (let [d (.digest (MessageDigest/getInstance "SHA-1") (.getBytes s "UTF-8"))]
    (apply str (map #(format "%02x" (bit-and % 0xff)) (take 8 d)))))

(defn- sh! [& args]
  (let [{:keys [exit out err]} (apply sh/sh args)]
    (when-not (zero? exit)
      (throw (ex-info (str (if (System/getenv "CCLJ_DEBUG")
                             (str "Command failed: " (str/join " " (take-while string? args)))
                             (str (first args) " failed"))
                           ":\n" (str/trimr (str out err)))
                      {:cclojure/error true})))
    out))

(defn write-runtime
  "Writes the runtime and library sources (C files and headers) into `dir`."
  [dir & [debug]]
  (.mkdirs (io/file dir))
  (doseq [[f s] (runtime-sources debug)] (spit (io/file dir f) s)))

(def ^:private mac? (str/includes? (str/lower-case (System/getProperty "os.name")) "mac"))

(def section-flags
  "Each function and global in its own section, so the linker can drop unused
  ones; position independent, so the code can go into shared libraries."
  ["-ffunction-sections" "-fdata-sections" "-fPIC" "-fno-common"])

(def dead-strip-flags (if mac? ["-Wl,-dead_strip"] ["-Wl,--gc-sections"]))

(def ^:private jobs
  "How many C compilers run at once."
  (.availableProcessors (Runtime/getRuntime)))

(defn- archiver
  "What makes the runtime's .a: on Linux the archive of bitcode objects needs
  LLVM's own ar for its symbol index (a Mac's ar reads bitcode itself)."
  [{:keys [release]}]
  (if (and release (not mac?)) "llvm-ar" "ar"))

(defn- release-ldflags
  "Linking with ThinLTO: on Linux by lld; on both, the machine code of each
  module kept between builds, so a rebuild makes only what changed."
  [{:keys [release]}]
  (when release
    (let [dir (str (io/file (deps/cache-root) "lto"))]
      (if mac?
        [(str "-Wl,-cache_path_lto," dir)]
        ["-fuse-ld=lld" (str "-Wl,--thinlto-cache-dir=" dir)]))))

(defn runtime-lib
  "Returns the directory holding the runtime headers and a compiled
  libcclj.a, building and caching it on first use."
  [{:keys [cc cflags debug] :as opts}]
  (let [key (sha1 (str cc " " (str/join " " cflags) (when debug (str " debug " debug)) (when-not e/*stack-alloc* " no-stack") (when-not e/*typed* " no-types") "\n"
                       (str/join (map #(slurp (io/resource (str "cclojure/runtime/" %))) runtime-files))
                       (str/join (map #(slurp (io/resource %)) compiler-sources))))
        cache (deps/cache-root)
        dir (io/file cache key)
        lib (io/file dir "libcclj.a")]
    (when-not (.exists lib)
      (let [tmp (io/file cache (str key ".tmp" (System/nanoTime)))
            _ (write-runtime tmp debug)
            map-dir (when debug [(str "-fdebug-prefix-map=" tmp "=" dir)])
            c-files (sort (filter #(str/ends-with? % ".c") (seq (.list tmp))))
            _ (p/stage "compiling the runtime" "once for these flags")
            objs (p/each-parallel c-files jobs identity
                                  (fn [f]
                                    (let [o (str (subs f 0 (- (count f) 2)) ".o")]
                                      (apply sh! (concat [cc "-c"] cflags section-flags map-dir [f "-o" o] [:dir tmp]))
                                      o)))]
        (apply sh! (concat [(archiver opts) "rcs" "libcclj.a"] objs [:dir tmp]))
        (when-not (.renameTo tmp dir)
          (when-not (.exists lib)
            (throw (ex-info (str "Could not create runtime cache in " dir) {:cclojure/error true}))))))
    (.getPath dir)))

(def default-cflags ["-O2" "-std=gnu11" "-w" "-fno-strict-aliasing"])

(def debug-cflags
  "-Og, not -O0: unoptimized code keeps every value a function has had, the
  heads of long lazy seqs among them, from the collector."
  ["-Og" "-g" "-std=gnu11" "-w" "-fno-strict-aliasing" "-fno-omit-frame-pointer" "-fno-inline" "-fno-optimize-sibling-calls"])

(def release-cflags
  "--release: ThinLTO, so that clang inlines and optimizes across files, the
  program's into the runtime's among them. The objects are LLVM bitcode, made
  into machine code when linking."
  ["-flto=thin"])

(def sanitize-cflags
  "--sanitize: the program checked by AddressSanitizer (out-of-bounds and
  use-after-free in malloc'd memory, and on the stack) and
  UndefinedBehaviorSanitizer (signed overflow, bad shifts, misaligned or null
  access...). Undefined behaviour lets clang change what the C does, more so
  the more it optimizes, so the build stays -O2 to see what an ordinary build
  would do. The first error stops the program."
  ["-fsanitize=address,undefined" "-fno-sanitize-recover=undefined"
   "-fno-omit-frame-pointer" "-g"])

(defn- cflags-of [{:keys [cflags debug release sanitize]}]
  (or cflags (cond debug debug-cflags
                   release (into default-cflags release-cflags)
                   sanitize (into default-cflags sanitize-cflags)
                   :else default-cflags)))

(defn- file-base [path] (str/replace (.getName (io/file path)) #"\.[^.]*$" ""))

(defn- delete-tree [f]
  (doseq [x (reverse (file-seq (io/file f)))] (io/delete-file x true)))

(defn- cached-object
  "Object file <name>-<hash>.o in `dir`, made by (compile! path) if missing."
  [^java.io.File dir name hash compile!]
  (let [o (io/file dir (str name "-" hash ".o"))]
    (when-not (.isFile o)
      (.mkdirs dir)
      (let [tmp (io/file dir (str name "-" hash ".tmp" (System/nanoTime) ".o"))]
        (compile! (str tmp))
        (when-not (.renameTo tmp o) (io/delete-file tmp true))))
    (str o)))

(defn library-objects
  "Compiles the modules of library namespaces among `c-paths` and the
  libraries' own C sources (`libs` is compile-program's :libs) into objects
  cached under <runtime dir>/libs/<library key>/, named by a hash of what
  they are compiled from. A library is thus compiled once; a later build
  reuses its objects as long as the library, the compiler and the flags are
  the same. Returns {:objects [paths] :c-paths [the program's own modules]
  :sources [the program's own C sources]}."
  [c-paths sources libs {:keys [cc cflags rt]}]
  (let [module-key (fn [p] (get (:modules libs) (.getName (io/file p))))
        lib-dir (fn [k] (io/file rt "libs" k))
        lib-sources (set (mapcat :sources (vals (:native libs))))
        compile-with (fn [args src] (fn [o] (apply sh! (concat [cc "-c"] args [src "-o" o]))))
        ;; [dir name hash compile! source] of each object
        specs (concat
               (for [p c-paths :let [k (module-key p)] :when k]
                 (let [args (concat cflags section-flags (get-in libs [:native k :cflags]) ["-I" rt])]
                   [(lib-dir k) (file-base p) (sha1 (str (slurp p) "\n" (str/join " " args)))
                    (compile-with args p) p]))
               (for [[k {lib-cflags :cflags srcs :sources}] (:native libs) src srcs]
                 (let [args (concat cflags section-flags lib-cflags ["-I" rt])]
                   [(lib-dir k) (file-base src)
                    (sha1 (str src "\n" (slurp src) "\n" (str/join " " args)))
                    (compile-with args src) src])))
        made? (fn [[dir name hash]] (.isFile (io/file dir (str name "-" hash ".o"))))
        todo (vals (into {} (for [s (remove made? specs)] [(take 3 s) s])))]
    (when (seq todo)
      (p/stage "compiling libraries" (str (count todo) " of " (p/files (count specs)) ", kept for later builds"))
      (p/each-parallel todo jobs #(file-base (nth % 4))
                       (fn [[dir name hash compile!]] (cached-object dir name hash compile!))))
    {:objects (mapv (fn [[dir name hash compile!]] (cached-object dir name hash compile!)) specs)
     :c-paths (remove module-key c-paths)
     :sources (remove lib-sources sources)}))

(defn build-c
  "Compiles and links C files `c-paths` (one path or several) into executable
  `exe-path`. Headers of program namespaces must sit next to their .c files.
  `native` is compile-program's :native (C sources and flags from cclojure.c)."
  [c-paths exe-path {:keys [cc native libs debug] :or {cc "cc"} :as opts}]
  (let [cflags (cflags-of opts)
        opts (assoc opts :cc cc :cflags cflags)
        rt (runtime-lib opts)
        c-paths (if (string? c-paths) [c-paths] c-paths)
        {:keys [objects c-paths sources]} (library-objects c-paths (:sources native) libs
                                                           (assoc opts :rt rt))]
    (let [tmp (.toFile (java.nio.file.Files/createTempDirectory "cclj-obj" (make-array java.nio.file.attribute.FileAttribute 0)))
          srcs (vec (concat c-paths sources))]
      (try
        (p/stage "compiling C" (p/files (count srcs)))
        (let [own (p/each-parallel (map-indexed vector srcs) jobs #(file-base (second %))
                                   (fn [[i src]]
                                     (let [o (str (io/file tmp (str i "-" (file-base src) ".o")))]
                                       (apply sh! (concat [cc "-c"] cflags (:cflags native) ["-I" rt src "-o" o]))
                                       o)))]
          (p/stage "linking")
          ;; link flags of libraries' namespaces are in :ldflags too
          (apply sh! (concat [cc] cflags own objects
                             [(str rt "/libcclj.a")] (:ldflags native) ["-lm" "-lpthread"]
                             dead-strip-flags (release-ldflags opts)
                             (when (and debug (not mac?)) ["-rdynamic"])     ; names for backtrace()
                             ["-o" exe-path]))
          ;; on a Mac the debug symbols stay in the objects: gather them first
          (when (and debug mac?) (sh! "dsymutil" exe-path)))
        (finally (delete-tree tmp))))
    exe-path))

(defn write-program
  "Writes compile-program's files: the entry module to `entry-path`, the
  other modules next to it. Returns the paths of the .c files written."
  [{:keys [entry files]} entry-path]
  (let [dir (or (.getParentFile (.getAbsoluteFile (io/file entry-path))) (io/file "."))]
    (.mkdirs dir)
    (doall
     (for [[name text] (sort-by key files)
           :let [f (if (= name entry) (io/file entry-path) (io/file dir name))]
           :when (do (spit f text) (str/ends-with? name ".c"))]
       (str f)))))

;; --------------------------------------------------------------- libraries

(defn lib-kind
  "Kind of library a file name asks for: :static (.a) or :shared (.so, .dylib)."
  [path]
  (cond (str/ends-with? path ".a") :static
        (or (str/ends-with? path ".so") (str/ends-with? path ".dylib")) :shared
        :else (cerror (str "Library name must end in .a (static), .so or .dylib (shared): " path))))

(defn default-prefix
  "C prefix for a library file name: lib/libmath-utils.a -> math_utils."
  [path]
  (-> (.getName (io/file path))
      (str/replace #"\.(a|so|dylib)$" "")
      (str/replace #"^lib" "")
      (e/c-ident)))

(defn- pkg-config
  "Text of a pkg-config file for library `out-file` with header in the same
  directory, so a host build can use `pkg-config --cflags --libs <prefix>`
  (with PKG_CONFIG_PATH holding that directory)."
  [prefix ^java.io.File out-file kind ldflags]
  (let [name (.getName out-file)
        link (if-let [[_ l] (re-matches #"lib(.+)\.(a|so|dylib)" name)]
               (str "-L${libdir} -l" l)
               (str "${libdir}/" name))]
    (str "libdir=" (.getParent out-file) "\n"
         "includedir=${libdir}\n\n"
         "Name: " prefix "\n"
         "Description: " prefix ", a C library compiled from Clojure by cclojure\n"
         "Version: 0\n"
         "Cflags: -I${includedir}\n"
         "Libs: " (str/join " " (concat [link]
                                        ;; the static library leaves these to its host
                                        (when (= kind :static) (concat ldflags ["-lm" "-lpthread"]))
                                        (when (and (= kind :shared) mac?) ["-Wl,-rpath,${libdir}"])))
         "\n")))

(defn build-lib
  "Compiles the namespaces of `files` into a static (.a) or shared (.so,
  .dylib) library at `out`, and writes its header (<prefix>.h) and a
  pkg-config file (<prefix>.pc) next to it. Returns {:lib path :header path
  :pc path :exports [names] :host-ldflags [...]}."
  [files out {:keys [cc source-paths prefix keep-c debug] :or {cc "cc"} :as opts}]
  (let [cflags (cflags-of opts)
        kind (lib-kind out)
        prefix (or prefix (default-prefix out))
        lib (compile-lib files {:source-paths source-paths :prefix prefix :debug debug})
        rt (runtime-lib (assoc opts :cc cc :cflags cflags))
        out-file (.getAbsoluteFile (io/file out))
        out-dir (.getParentFile out-file)
        ;; on a Mac the debug symbols of a static library stay in its objects
        keep-objects (when (and debug mac? (= kind :static)) (io/file out-dir (str prefix "_debug")))
        tmp (or keep-objects
                (.toFile (java.nio.file.Files/createTempDirectory "cclj-lib" (make-array java.nio.file.attribute.FileAttribute 0))))
        src-dir (io/file out-dir (str prefix "_c"))
        cflags (cond-> cflags
                 (and debug keep-c) (conj (str "-fdebug-prefix-map=" (.getCanonicalPath tmp) "=" src-dir)
                                          (str "-fdebug-prefix-map=" tmp "=" src-dir)))
        sym (fn [n] (if mac? (str "_" n) n))]
    (try
      (.mkdirs out-dir)
      (when keep-objects (delete-tree keep-objects) (.mkdirs keep-objects))
      (doseq [[name text] (:files lib)]
        (let [f (io/file tmp name)] (.mkdirs (.getParentFile f)) (spit f text)))
      (let [native (:native lib)
            c-paths (for [name (sort (keys (:files lib))) :when (str/ends-with? name ".c")]
                      (str (io/file tmp name)))
            {cached :objects c-paths :c-paths sources :sources}
            (library-objects c-paths (:sources native) (:libs lib)
                             {:cc cc :cflags (cflags-of opts) :rt rt})
            todo (concat (for [p c-paths] [p (str (subs p 0 (- (count p) 2)) ".o")])
                         (for [[i src] (map-indexed vector sources)] [src (str "native_" i ".o")]))
            _ (p/stage "compiling C" (p/files (count todo)))
            objs (concat (p/each-parallel todo jobs #(file-base (first %))
                                          (fn [[src o]]
                                            (apply sh! (concat [cc "-c"] cflags section-flags (:cflags native)
                                                               ["-I" rt src "-o" o] [:dir tmp]))
                                            o))
                         cached)
            rt-lib (str rt "/libcclj.a")]
        (p/stage "linking")
        (spit (io/file tmp "exports.txt") (str (str/join "\n" (map sym (:exports lib))) "\n"))
        (spit (io/file tmp "exports.map")
              (str "{ global: " (str/join " " (map #(str % ";") (:exports lib))) " local: *; };\n"))
        (case kind
          :static
          ;; one relocatable object in which only the API is global, so the
          ;; runtime's names cannot clash with the host's
          (let [combined "lib.o"]
            (apply sh! (concat [cc "-r" "-nostdlib" "-o" combined] objs [rt-lib]
                               (when mac? ["-Wl,-exported_symbols_list,exports.txt"])
                               [:dir tmp]))
            (when-not mac?
              (sh! "objcopy" "--keep-global-symbols=exports.txt" combined :dir tmp))
            (io/delete-file out-file true)
            (sh! "ar" "rcs" (str out-file) combined :dir tmp))
          :shared
          (apply sh! (concat [cc] (if mac?
                                    ["-dynamiclib" "-install_name" (str "@rpath/" (.getName out-file))]
                                    ["-shared"])
                             ["-o" (str out-file)] objs [rt-lib] (:ldflags native) ["-lm" "-lpthread"]
                             (if mac?
                               ["-Wl,-exported_symbols_list,exports.txt" "-Wl,-dead_strip"]
                               ["-Wl,--version-script=exports.map" "-Wl,--gc-sections"])
                             [:dir tmp])))
        (when (and debug mac? (= kind :shared)) (sh! "dsymutil" (str out-file)))
        (let [header (io/file out-dir (str prefix ".h"))
              pc (io/file out-dir (str prefix ".pc"))]
          (spit header (:header lib))
          (spit pc (pkg-config prefix out-file kind (:ldflags native)))
          (when keep-c
            (delete-tree src-dir)
            (doseq [[name text] (:files lib)]
              (let [f (io/file src-dir name)] (.mkdirs (.getParentFile f)) (spit f text))))
          {:lib (str out-file) :header (str header) :pc (str pc) :exports (:exports lib)
           :host-ldflags (when (= kind :static) (:ldflags native))}))
      (finally (when-not keep-objects (delete-tree tmp))))))
