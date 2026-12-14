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

(defn- reachable-ids
  "Global ids reachable from the user program through prelude definitions."
  [prelude-items user-items]
  (let [by-id (group-by :defines (filter :defines prelude-items))
        roots (into #{} (mapcat :refs) (concat user-items (remove :defines prelude-items)))]
    (loop [seen #{} todo (vec roots)]
      (if-let [id (peek todo)]
        (let [todo (pop todo)]
          (if (seen id)
            (recur seen todo)
            (recur (conj seen id) (into todo (mapcat :refs (get by-id id))))))
        seen))))

(defn compile-string
  "Compiles Clojure source text into C source text."
  [src]
  (binding [a/*state* (a/new-state)]
    (let [prelude-items (analyze-all @prelude-forms)
          _ (swap! a/*state* assoc :mode :user :ns 'user)
          user-items (analyze-all (read-forms src 'user))
          live (reachable-ids prelude-items user-items)
          kept (filter #(or (nil? (:defines %)) (live (:defines %))) prelude-items)
          main-id (get-in @a/*state* [:user-globals '-main :id])]
      (e/emit-program (map :node (concat kept user-items))
                      (:next-global @a/*state*)
                      main-id))))

;; ---------------------------------------------------------------- building

(def runtime-files ["cclj.h" "gc.c" "core.c" "coll.c" "str.c"])

(defn- runtime-sources []
  (into {} (for [f runtime-files] [f (slurp (io/resource (str "cclojure/runtime/" f)))])))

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
  "Writes the runtime sources into `dir`."
  [dir]
  (.mkdirs (io/file dir))
  (doseq [[f s] (runtime-sources)] (spit (io/file dir f) s)))

(defn runtime-lib
  "Returns the directory holding cclj.h and a compiled libcclj.a, building
  and caching it on first use."
  [{:keys [cc cflags]}]
  (let [srcs (runtime-sources)
        key (sha1 (str cc " " (str/join " " cflags) "\n" (str/join (vals srcs))))
        cache (or (System/getenv "CCLJ_CACHE")
                  (str (System/getProperty "user.home") "/.cache/cclojure"))
        dir (io/file cache key)
        lib (io/file dir "libcclj.a")]
    (when-not (.exists lib)
      (let [tmp (io/file cache (str key ".tmp" (System/nanoTime)))]
        (write-runtime tmp)
        (let [objs (for [f runtime-files :when (str/ends-with? f ".c")]
                     (let [o (str (subs f 0 (- (count f) 2)) ".o")]
                       (apply sh! (concat [cc "-c"] cflags [f "-o" o] [:dir tmp]))
                       o))]
          (apply sh! (concat ["ar" "rcs" "libcclj.a"] (doall objs) [:dir tmp])))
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
    (apply sh! (concat [cc] cflags ["-I" rt c-path (str rt "/libcclj.a") "-lm" "-o" exe-path]))
    exe-path))
