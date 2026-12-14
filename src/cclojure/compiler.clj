(ns cclojure.compiler
  "Reads a Clojure program (an entry file and the namespaces it requires),
  analyzes it after the prelude, and emits one C module per namespace. Also
  compiles the prelude into the library modules, and drives the system C
  compiler to produce an executable."
  (:require [cclojure.analyzer :as a]
            [cclojure.emit :as e]
            [cclojure.macro-host]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str])
  (:import [clojure.lang LineNumberingPushbackReader]
           [java.security MessageDigest]))

;; ----------------------------------------------------------------- reading

(defn- reading-ns [sym]
  (let [n (create-ns sym)]
    (binding [*ns* n] (refer 'clojure.core))
    n))

(defn read-forms
  "Reads every form of `src`. Symbols in syntax-quote resolve against the
  namespace declared by the program's ns form (or user)."
  [^String src initial-ns]
  (let [rdr (LineNumberingPushbackReader. (java.io.StringReader. src))]
    (binding [*ns* (if (symbol? initial-ns) (reading-ns initial-ns) initial-ns)
              *read-eval* false]
      (loop [forms []]
        (let [form (read {:eof ::eof :read-cond :allow :features #{:clj}} rdr)]
          (if (= form ::eof)
            forms
            (do (when (and (seq? form) (= 'ns (first form)) (symbol? (second form)))
                  (set! *ns* (reading-ns (second form))))
                (recur (conj forms form)))))))))

(def ^:private prelude-forms
  (delay (read-forms (slurp (io/resource "cclojure/prelude.clj")) (the-ns 'clojure.core))))

;; --------------------------------------------------------------- compiling

(defn- analyze-all [forms]
  (reduce (fn [acc f] (into acc (a/analyze-toplevel f))) [] forms))

(defn- analyze-prelude []
  (analyze-all @prelude-forms))

(defn- cerror [msg & [data]]
  (throw (ex-info msg (merge {:cclojure/error true} data))))

(defn library-ns?
  "Namespaces provided by the compiler rather than by source files."
  [ns]
  (let [ns (str ns)]
    (or (contains? a/lib-prefixes ns)
        (str/starts-with? ns "clojure.")
        (str/starts-with? ns "java.")
        (str/starts-with? ns "javax."))))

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

(defn- find-ns-file [ns roots]
  (first (for [r roots ext [".clj" ".cljc"]
               :let [f (io/file r (str (ns->path ns) ext))]
               :when (.isFile f)]
           f)))

(defn- display-path
  "Path of `f` for messages: relative to the working directory when inside it."
  [^java.io.File f]
  (let [cwd (str (.getCanonicalFile (io/file ".")) "/")
        p (str (.getCanonicalFile f))]
    (if (str/starts-with? p cwd) (subs p (count cwd)) (str f))))

(defn- load-file-forms [^java.io.File f expected-ns]
  (let [path (display-path f)]
    (try
      (let [forms (read-forms (slurp f) expected-ns)]
        {:file path :forms forms})
      (catch clojure.lang.ExceptionInfo e (throw e))
      (catch Exception e
        (cerror (str "Reading " path ": " (.getMessage (or (.getCause e) e))) {:file path})))))

(defn load-program
  "Reads the entry file and, transitively, every program namespace it requires,
  found on `source-paths` (plus the root implied by the entry file).
  Returns namespaces in load order (dependencies first):
  [{:ns str :file path :forms [...] :requires [str]}]; the entry is last."
  [entry-file source-paths]
  (let [entry (io/file entry-file)
        {:keys [forms]} (load-file-forms entry 'user)
        nsf (ns-form forms)
        entry-ns (if nsf (second nsf) 'user)
        roots (distinct (keep identity (concat (when nsf [(source-root entry entry-ns)])
                                               (map io/file source-paths)
                                               [(.getParentFile (.getCanonicalFile entry))])))
        units (atom {})
        order (atom [])]
    (letfn [(requires-of [forms]
              (vec (distinct (for [f forms
                                   :when (and (seq? f) (#{'ns 'require 'use} (first f)))
                                   {:keys [lib]} (if (= 'ns (first f))
                                                   (:requires (a/parse-ns-form f))
                                                   (a/toplevel-requires f))
                                   :when (not (library-ns? lib))]
                               (str lib)))))
            (visit [ns file forms path]
              (let [reqs (requires-of forms)]
                (swap! units assoc ns {:ns ns :file file :forms forms :requires reqs :state :loading})
                (doseq [r reqs]
                  (case (get-in @units [r :state])
                    :loading (cerror (str "Cyclic load dependency: "
                                          (str/join " -> " (concat (drop-while #(not= % r) path) [ns r])))
                                     {:file file})
                    :done nil
                    (let [f (or (find-ns-file r roots)
                                (cerror (str "Could not locate " (ns->path r) ".clj or " (ns->path r)
                                             ".cljc on source path (required by " ns ")")
                                        {:file file}))
                          {rforms :forms rfile :file} (load-file-forms f (symbol r))
                          declared (some-> (ns-form rforms) second str)]
                      (when-not (= declared r)
                        (cerror (str "Namespace " r " not declared in " rfile
                                     (when declared (str " (it declares " declared ")")))
                                {:file rfile}))
                      (visit r rfile rforms (conj path ns)))))
                (swap! units assoc-in [ns :state] :done)
                (swap! order conj ns)))]
      (visit (str entry-ns) (str entry-file) forms [])
      (mapv #(dissoc (get @units %) :state) @order))))

(defn- check-c-names [nss]
  (doseq [[prefix group] (group-by a/ns-c-prefix nss)]
    (when (> (count group) 1)
      (cerror (str "Namespaces " (str/join " and " group) " map to the same C name " prefix)))
    ;; its header would shadow a runtime or library header
    (when (or (= prefix "cclj") (str/starts-with? prefix "clojure_"))
      (cerror (str "Namespace name " (first group) " is reserved by the C runtime")))))

(defn compile-program
  "Compiles a program: the entry file and the program namespaces it requires.
  Returns {:entry c-file-name :files {file-name text}}: one .c per namespace,
  plus a .h for each required (non-entry) namespace. Library functions are not
  included: modules include the library headers and link against libcclj.a."
  [entry-file {:keys [source-paths]}]
  (let [units (load-program entry-file source-paths)
        entry (last units)
        _ (check-c-names (map :ns units))]
    (binding [a/*state* (a/new-state)]
      (analyze-prelude)
      (let [analyzed (doall
                      (for [{:keys [ns file forms]} units]
                        (do (a/enter-ns! ns)
                            (try {:ns ns :items (map :node (analyze-all forms))}
                                 (catch clojure.lang.ExceptionInfo e
                                   (throw (ex-info (.getMessage e) (assoc (ex-data e) :file file) e)))))))
            globals (:ns-globals @a/*state*)
            entry-ns (:ns entry)
            entry-c (str (a/ns-c-prefix entry-ns) ".c")]
        {:entry entry-c
         :files (into {}
                      (mapcat (fn [{:keys [ns items]} {:keys [requires]}]
                                (let [entry? (= ns entry-ns)
                                      {:keys [c h]} (e/emit-ns-unit
                                                     {:ns ns :items items :entry? entry?
                                                      :globals (vals (get globals ns))
                                                      :requires requires
                                                      :main (when entry? (get-in globals [ns '-main :cname]))})]
                                  (cond-> [[(str (a/ns-c-prefix ns) ".c") c]]
                                    h (conj [(str (a/ns-c-prefix ns) ".h") h]))))
                              analyzed units))}))))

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
  []
  (binding [a/*state* (a/new-state)]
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

(def runtime-files ["cclj.h" "gc.c" "core.c" "coll.c" "str.c"])

(def ^:private compiler-sources
  ["cclojure/prelude.clj" "cclojure/analyzer.clj" "cclojure/emit.clj"
   "cclojure/macros.clj" "cclojure/prims.clj"])

(defn- runtime-sources
  "Every C file of the runtime: the hand-written runtime plus the compiled library."
  []
  (merge (into {} (for [f runtime-files] [f (slurp (io/resource (str "cclojure/runtime/" f)))]))
         (compile-library)))

(defn- sha1 [^String s]
  (let [d (.digest (MessageDigest/getInstance "SHA-1") (.getBytes s "UTF-8"))]
    (apply str (map #(format "%02x" (bit-and % 0xff)) (take 8 d)))))

(defn- sh! [& args]
  (let [{:keys [exit out err]} (apply sh/sh args)]
    (when-not (zero? exit)
      (throw (ex-info (str "Command failed: " (str/join " " args) "\n" out err)
                      {:cclojure/error true})))
    out))

(defn write-runtime
  "Writes the runtime and library sources (C files and headers) into `dir`."
  [dir]
  (.mkdirs (io/file dir))
  (doseq [[f s] (runtime-sources)] (spit (io/file dir f) s)))

(def ^:private mac? (str/includes? (str/lower-case (System/getProperty "os.name")) "mac"))

(def section-flags
  "Each function and global in its own section, so the linker can drop unused ones."
  ["-ffunction-sections" "-fdata-sections"])

(def dead-strip-flags (if mac? ["-Wl,-dead_strip"] ["-Wl,--gc-sections"]))

(defn runtime-lib
  "Returns the directory holding the runtime headers and a compiled
  libcclj.a, building and caching it on first use."
  [{:keys [cc cflags]}]
  (let [key (sha1 (str cc " " (str/join " " cflags) "\n"
                       (str/join (map #(slurp (io/resource (str "cclojure/runtime/" %))) runtime-files))
                       (str/join (map #(slurp (io/resource %)) compiler-sources))))
        cache (or (System/getenv "CCLJ_CACHE")
                  (str (System/getProperty "user.home") "/.cache/cclojure"))
        dir (io/file cache key)
        lib (io/file dir "libcclj.a")]
    (when-not (.exists lib)
      (let [tmp (io/file cache (str key ".tmp" (System/nanoTime)))
            _ (write-runtime tmp)
            c-files (sort (filter #(str/ends-with? % ".c") (seq (.list tmp))))
            objs (doall (for [f c-files]
                          (let [o (str (subs f 0 (- (count f) 2)) ".o")]
                            (apply sh! (concat [cc "-c"] cflags section-flags [f "-o" o] [:dir tmp]))
                            o)))]
        (apply sh! (concat ["ar" "rcs" "libcclj.a"] objs [:dir tmp]))
        (when-not (.renameTo tmp dir)
          (when-not (.exists lib)
            (throw (ex-info (str "Could not create runtime cache in " dir) {:cclojure/error true}))))))
    (.getPath dir)))

(def default-cflags ["-O2" "-std=gnu11" "-w" "-fno-strict-aliasing"])

(defn build-c
  "Compiles and links C files `c-paths` (one path or several) into executable
  `exe-path`. Headers of program namespaces must sit next to their .c files."
  [c-paths exe-path {:keys [cc cflags] :or {cc "cc" cflags default-cflags} :as opts}]
  (let [opts (assoc opts :cc cc :cflags cflags)
        rt (runtime-lib opts)
        c-paths (if (string? c-paths) [c-paths] c-paths)]
    (apply sh! (concat [cc] cflags ["-I" rt] c-paths [(str rt "/libcclj.a") "-lm" "-lpthread"]
                       dead-strip-flags ["-o" exe-path]))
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
