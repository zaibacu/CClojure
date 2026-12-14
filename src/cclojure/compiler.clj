(ns cclojure.compiler
  "Reads a Clojure program, analyzes it together with the prelude, drops the
  prelude definitions it never reaches, and emits a C translation unit. Also
  drives the system C compiler to produce an executable."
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

(defn compile-string
  "Compiles Clojure source text into the C source of a program. Library
  functions are not included: the program includes the headers of the
  library namespaces it uses and links against libcclj.a."
  [src]
  (binding [a/*state* (a/new-state)]
    (analyze-prelude)
    (swap! a/*state* assoc :mode :user :ns 'user)
    (let [user-items (analyze-all (read-forms src 'user))
          main (get-in @a/*state* [:user-globals '-main :cname])]
      (e/emit-program (map :node user-items)
                      (count (:user-globals @a/*state*))
                      main))))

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
  "Compiles C file `c-path` into executable `exe-path`."
  [c-path exe-path {:keys [cc cflags] :or {cc "cc" cflags default-cflags} :as opts}]
  (let [opts (assoc opts :cc cc :cflags cflags)
        rt (runtime-lib opts)]
    (apply sh! (concat [cc] cflags ["-I" rt c-path (str rt "/libcclj.a") "-lm" "-lpthread"]
                       dead-strip-flags ["-o" exe-path]))
    exe-path))
