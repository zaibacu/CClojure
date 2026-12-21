(ns cclojure.test-runner
  "Compiles every program in test/programs with cclojure, runs it, and
  compares its stdout with test/expected/<name>.out, which holds the output
  of the same program on the JVM (see test/jvm-run.clj). A program is a
  .clj file, or a directory holding a multi-namespace program: a source
  root whose entry namespace is in a file named main.clj. A directory with
  a deps.edn is a project: its libraries come from that deps.edn.

  Each directory in test/libs is a C library: its src/<name>/*.clj files are
  compiled with `cclj lib` into lib<name>.a and a shared library, host.c is
  linked against each, and its output must equal expected.out.

  test/debug/crash.clj is built with --debug and made to crash in each way
  crash.edn lists, which also has what it must then print.

  A program with the line `;; test: native only` has expected output
  written by hand (--regen leaves it); `;; test: not with --debug` is
  skipped in a --debug run, `;; test: not with --sanitize` in a --sanitize
  run.

    clojure -M:test            run all tests
    clojure -M:test 03 seqs    run tests whose name contains any argument
    clojure -M:test --debug    the same, all of it built with --debug
    clojure -M:test --release  the programs built with --release (ThinLTO)
    clojure -M:test --sanitize the programs built with --sanitize (ASan, UBSan);
                               libraries and debug/crash are left out
    clojure -M:test --regen    regenerate expected output with JVM Clojure"
  (:require [cclojure.compiler :as c]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]))

(def ^:private ^:dynamic *debug* nil)     ; as compile-program's :debug
(def ^:private ^:dynamic *release* nil)   ; as build-c's :release
(def ^:private ^:dynamic *sanitize* nil)  ; as build-c's :sanitize

(defn- programs [filters]
  (->> (.listFiles (io/file "test/programs"))
       (filter #(or (str/ends-with? (.getName %) ".clj") (.isDirectory %)))
       (filter (fn [f] (or (empty? filters) (some #(str/includes? (.getName f) %) filters))))
       (sort-by #(.getName %))))

(defn- base [f] (str/replace (.getName f) #"\.clj$" ""))

(defn- deps-file [f]
  (let [d (io/file f "deps.edn")] (when (.isFile d) d)))

(defn- entry
  "The file to compile: the program itself, or a directory's main.clj (in a
  project, under its src/)."
  [f]
  (if (.isDirectory f)
    (or (first (filter #(= "main.clj" (.getName %))
                       (file-seq (if (deps-file f) (io/file f "src") f))))
        (throw (ex-info (str "No main.clj in " f) {})))
    f))

(defn- first-diff [expected actual]
  (let [e (str/split-lines expected) a (str/split-lines actual)
        i (or (first (keep-indexed (fn [i [x y]] (when (not= x y) i)) (map vector e a)))
              (min (count e) (count a)))]
    (str "  line " (inc i) "\n"
         "    expected: " (get e i "<end of output>") "\n"
         "    actual:   " (get a i "<end of output>"))))

(defn- plain
  "The output without the stack traces a debug build adds to it."
  [out]
  (if *debug* (str/replace out #"(?m)^\t(at |\.\.\.).*\n" "") out))

(defn- marked?
  "Whether any source file of the program f has the text s."
  [f s]
  (some #(str/includes? (slurp %) s)
        (filter #(re-find #"\.cljc?$" (.getName %)) (file-seq f))))

(defn- run-test [f tmp]
  (let [name (base f)
        expected (slurp (io/file "test/expected" (str name ".out")))
        exe (str tmp "/" name)
        t0 (System/nanoTime)]
    (if (or (and *debug* (marked? f ";; test: not with --debug"))
            (and *sanitize* (marked? f ";; test: not with --sanitize")))
      {:name name :ok true :skip true}
    (try
      (let [program (c/compile-program (str (entry f))
                                       (assoc (if-let [d (deps-file f)] {:deps-file d} {:no-deps true}) :debug *debug*))]
        (c/build-c (c/write-program program (str tmp "/" name "_c/" name ".c"))
                   exe (cond-> (assoc (select-keys program [:native :libs]) :debug *debug*)
                         *release* (assoc :release true)
                         *sanitize* (assoc :sanitize true))))
      (let [{:keys [exit out err]} (sh/sh exe)
            ms (quot (- (System/nanoTime) t0) 1000000)]
        (cond
          (not (zero? exit)) {:name name :ok false :msg (str "  exit " exit "\n" err)}
          (not= (plain out) expected) {:name name :ok false :msg (first-diff expected (plain out))}
          :else {:name name :ok true :ms ms}))
      (catch Exception e
        {:name name :ok false :msg (str "  " (.getMessage e))})))))

(defn- native?
  "Programs using C interop (cclojure.c), or marked, can't run on the JVM;
  their expected output is written by hand."
  [f]
  (or (marked? f "cclojure.c") (marked? f ";; test: native only")))

(defn- regen [files]
  (doseq [f (remove native? files)]
    (let [{:keys [out err exit]}
          (if (.isDirectory f)
            (sh/sh "clojure" "-Sdeps" (pr-str {:paths [(.getPath f)]}) "-M" "test/jvm-run.clj" (.getPath (entry f)))
            (sh/sh "clojure" "-M" "test/jvm-run.clj" (.getPath f)))]
      (when-not (zero? exit) (println "JVM failed on" (.getName f) "\n" err))
      (spit (io/file "test/expected" (str (base f) ".out")) out)
      (println "regenerated" (base f)))))

(def ^:private mac? (str/includes? (str/lower-case (System/getProperty "os.name")) "mac"))

(defn- libs [filters]
  (->> (.listFiles (io/file "test/libs"))
       (filter #(.isDirectory %))
       (filter (fn [f] (or (empty? filters) (some #(str/includes? (.getName f) %) filters))))
       (sort-by #(.getName %))))

(defn- pc-flags
  "Cflags and Libs of pkg-config file `pc`, as pkg-config --cflags --libs
  would print them (variables expanded)."
  [pc]
  (let [lines (str/split-lines (slurp pc))
        vars (into {} (keep #(when-let [[_ k v] (re-matches #"(\w+)=(.*)" %)] [k v]) lines))
        expand (fn expand [s] (str/replace s #"\$\{(\w+)\}" (fn [[_ k]] (expand (vars k)))))
        field (fn [k] (some #(when (str/starts-with? % (str k ": ")) (subs % (+ 2 (count k)))) lines))]
    (remove str/blank? (str/split (expand (str (field "Cflags") " " (field "Libs"))) #"\s+"))))

(defn- run-lib-test
  "Builds library dir `d` as `kind` (:static or :shared), links host.c, runs it."
  [d kind tmp]
  (let [name (.getName d)
        label (str "lib/" name " (" (clojure.core/name kind) ")")
        out-dir (io/file tmp (str "lib-" name "-" (clojure.core/name kind)))
        lib-file (io/file out-dir (str "lib" name (if (= kind :static) ".a" (if mac? ".dylib" ".so"))))
        host (str out-dir "/host")
        sources (->> (file-seq (io/file d "src")) (filter #(re-find #"\.cljc?$" (.getName %)))
                     (map str) sort)
        t0 (System/nanoTime)]
    (try
      ;; the host is built with the flags of the library's pkg-config file
      (let [{:keys [pc]} (c/build-lib sources (str lib-file) {:no-deps true :debug *debug*})
            {:keys [exit err]} (apply sh/sh (concat ["cc" (str d "/host.c")] (pc-flags pc)
                                                    (when (= kind :shared) ["-lpthread"])
                                                    (when (and (= kind :shared) (not mac?))
                                                      [(str "-Wl,-rpath," out-dir)])
                                                    ["-o" host]))]
        (when-not (zero? exit) (throw (ex-info (str "host build failed\n" err) {}))))
      (let [{:keys [exit out err]} (sh/sh host)
            expected (slurp (io/file d "expected.out"))
            ms (quot (- (System/nanoTime) t0) 1000000)]
        (cond
          (not (zero? exit)) {:name label :ok false :msg (str "  exit " exit "\n" err)}
          (not= (plain out) expected) {:name label :ok false :msg (first-diff expected (plain out))}
          :else {:name label :ok true :ms ms}))
      (catch Exception e
        {:name label :ok false :msg (str "  " (.getMessage e))}))))

(defn- missing-line
  "The first of `wanted` that no line of `text`, after those of the ones
  before it, contains."
  [wanted text]
  (loop [wanted wanted lines (str/split-lines text)]
    (when-let [[w & more] (seq wanted)]
      (if-let [found (seq (drop-while #(not (str/includes? % w)) lines))]
        (recur more (rest found))
        w))))

(defn- run-crash-tests [tmp]
  (let [exe (str tmp "/crash") t0 (System/nanoTime)
        failed (try
                 (let [program (c/compile-program "test/debug/crash.clj" {:no-deps true :debug :clj})]
                   (c/build-c (c/write-program program (str tmp "/crash_c/crash.c")) exe
                              (assoc (select-keys program [:native :libs]) :debug :clj))
                   (for [[how wanted] (edn/read-string (slurp "test/debug/crash.edn"))
                         :let [{:keys [err]} (sh/sh exe how) missing (missing-line wanted err)]
                         :when missing]
                     (str "  " how ": no line with " (pr-str missing) " (in this order) in\n" err)))
                 (catch Exception e [(str "  " (.getMessage e))]))]
    (if (seq failed)
      {:name "debug/crash" :ok false :msg (str/join "\n" failed)}
      {:name "debug/crash" :ok true :ms (quot (- (System/nanoTime) t0) 1000000)})))

(defn -main [& args]
  (let [regen? (some #{"--regen"} args)
        debug (when (some #{"--debug"} args) :clj)
        release (some #{"--release"} args)
        sanitize (some #{"--sanitize"} args)
        args (remove #{"--debug" "--release" "--sanitize"} args)
        files (programs (remove #{"--regen"} args))]
    (if regen?
      (regen files)
      (let [tmp (str (java.nio.file.Files/createTempDirectory "cclj-test" (make-array java.nio.file.attribute.FileAttribute 0)))
            filters (remove #{"--regen"} args)
            jobs (concat (for [f files] #(run-test f tmp))
                         (when-not sanitize
                           (for [d (libs filters) kind [:static :shared]] #(run-lib-test d kind tmp)))
                         (when (and (not sanitize)
                                    (or (empty? filters) (some #(str/includes? "debug/crash" %) filters)))
                           [#(run-crash-tests tmp)]))
            results (doall (for [job jobs]
                             (let [r (binding [*debug* debug *release* release *sanitize* sanitize] (job))]
                               (println (cond (:skip r) "SKIP" (:ok r) "PASS" :else "FAIL") (:name r)
                                        (if (and (:ok r) (not (:skip r))) (str "(" (:ms r) " ms)") ""))
                               (when-not (:ok r) (println (:msg r)))
                               (flush)
                               r)))
            failed (remove :ok results)]
        (println (str "\n" (- (count results) (count failed)) "/" (count results) " passed"))
        (shutdown-agents)
        (System/exit (if (seq failed) 1 0))))))
