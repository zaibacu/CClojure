(ns cclojure.main
  "Command line interface.

    cclj compile in.clj [-o out.c]     translate to C (required namespaces
                                       go next to out.c, one .c/.h each)
    cclj build   in.clj [-o program]   translate and compile to an executable
    cclj run     in.clj [args...]      build into a temp dir and run
    cclj test    [file|dir...]         build and run clojure.test tests: the
                                       namespaces of the files, and those of
                                       *_test.clj(c) files in the directories
                                       (default: test); -n NS picks one
    cclj lib     in.clj... -o libx.a   build a static (.a) or shared (.so,
                                       .dylib) C library and its header x.h
    cclj runtime DIR                   copy the C runtime sources into DIR

  Required namespaces are looked up like Clojure does (app.my-util in
  app/my_util.clj) under the source root implied by in.clj's ns form, the
  directory of in.clj, any --src DIR (also -I DIR), then the classpath of
  deps.edn: the one in the working directory, or --deps FILE, with aliases
  from -A:alias... (--no-deps ignores it). Libraries from deps.edn are
  compiled once and cached.

  clojure.java.io/resource finds, in a program of `run` or `test`, the files
  on that classpath, as on the JVM. build --resources copies them into
  resources/ beside the program, where it looks.

  While it works, cclj tells on stderr what it is doing: on a terminal in
  one changing line, which it wipes at the end, elsewhere a line a stage
  (`run` keeps quiet there, its output being the program's). -q or --quiet
  says nothing.

  --debug, with any command, makes a debug build: an uncaught exception and a
  crash in C say which Clojure functions were running and at what lines, and
  the program has debug symbols, which show the Clojure source, or with
  --keep-c the generated C.

  --release, with build, run or test, optimizes across files: clang's ThinLTO
  (-flto=thin), about 7% faster programs for a slower link and a larger
  binary. It needs clang as the C compiler, and on Linux lld and llvm-ar.

  --sanitize, with build, run or test, builds with AddressSanitizer and
  UndefinedBehaviorSanitizer: the program stops at the first memory error or
  undefined behaviour in C, saying where. Slower; for finding bugs."
  (:require [cclojure.compiler :as c]
            [cclojure.deps :as deps]
            [cclojure.progress :as p]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:gen-class))

(defn- usage []
  (println "usage: cclj compile <file.clj> [-o out.c] [source options]")
  (println "       cclj build   <file.clj> [-o program] [--resources] [--release] [--cc CC] [--keep-c] [source options]")
  (println "       cclj run     <file.clj> [source options] [args...]")
  (println "       cclj test    [file|dir...] [-n NS]... [-o program] [--cc CC] [source options]")
  (println "       cclj lib     <file.clj>... [-o libname.a|.so|.dylib] [--prefix name] [--cc CC] [--keep-c] [source options]")
  (println "       cclj runtime <dir>")
  (println "any command: --debug, a build for finding what crashed: Clojure stack traces, debug symbols")
  (println "             -q, --quiet: no word on stderr of what the build is doing")
  (println "build, run, test: --release, optimized across files (ThinLTO; clang, and on Linux lld and llvm-ar)")
  (println "build, run, test: --sanitize, checked by AddressSanitizer and UndefinedBehaviorSanitizer")
  (println "source options: --src DIR (also -I DIR), --deps deps.edn, -A:alias..., --no-deps"))

(defn- parse-opts [args]
  (loop [args args opts {:positional []}]
    (if-let [[a & more] (seq args)]
      (case a
        "-o" (recur (rest more) (assoc opts :out (first more)))
        "-n" (recur (rest more) (update opts :only (fnil conj []) (first more)))
        "--cc" (recur (rest more) (assoc opts :cc (first more)))
        "--debug" (recur more (assoc opts :debug true))
        "--release" (recur more (assoc opts :release true))
        "--sanitize" (recur more (assoc opts :sanitize true))
        "--keep-c" (recur more (assoc opts :keep-c true))
        "--resources" (recur more (assoc opts :resources true))
        ("-q" "--quiet") (recur more (assoc opts :quiet true))
        "--prefix" (recur (rest more) (assoc opts :prefix (first more)))
        ("--src" "-I") (recur (rest more) (update opts :source-paths (fnil conj []) (first more)))
        "--deps" (recur (rest more) (assoc opts :deps-file (first more)))
        "--no-deps" (recur more (assoc opts :no-deps true))
        (if (and (str/starts-with? a "-A:") (> (count a) 3))
          (recur more (update opts :aliases (fnil into [])
                              (map keyword (remove empty? (str/split (subs a 3) #":")))))
          (recur more (update opts :positional conj a))))
      opts)))

(defn- base-name [path]
  (let [n (.getName (io/file path))]
    (str/replace n #"\.clj[cs]?$" "")))

(defn- report-error [^Throwable e file]
  (let [d (ex-data e)
        file (or (:file d) file)]
    (binding [*out* *err*]
      (if (:cclojure/error d)
        (println (str (or file "cclj") (when-let [l (:line d)] (str ":" l)) ": error: " (.getMessage e)
                      (when-let [f (:form d)]
                        (str "\n  in: " (let [s (pr-str f)] (if (> (count s) 200) (str (subs s 0 200) "...") s))))))
        (do (println (str file ": " (.getMessage e)))
            (when (System/getenv "CCLJ_DEBUG") (.printStackTrace e)))))
    1))

(defn- compile-to
  "Compiles `file`, writing the entry module to `c-path` and the modules of
  required namespaces next to it. Returns {:c-paths [...] :native {...}}."
  [file c-path opts]
  (let [program (c/compile-program file opts)]
    (assoc (select-keys program [:native :libs]) :c-paths (c/write-program program c-path))))

(defn- note-native
  "After `compile`, tells what else building the C needs (from cclojure.c)."
  [{:keys [sources cflags ldflags]}]
  (when (or (seq sources) (seq cflags) (seq ldflags))
    (binding [*out* *err*]
      (println "note: the program uses C interop; also pass to cc:"
               (str/join " " (concat cflags sources ldflags))))))

(defn- test-program
  "Source of a program that runs the tests of `nss`: its exit status is 1
  if any fails."
  [nss]
  (str/join "\n"
            (map pr-str
                 [(list 'ns 'user-tests (list* :require 'clojure.test nss))
                  (list 'defn '-main '[& _]
                        (list 'let ['summary (list* 'clojure.test/run-tests (map #(list 'quote %) nss))]
                              '(flush)
                              '(System/exit (if (clojure.test/successful? summary) 0 1))))])))

(defn- temp-dir []
  (.toFile (java.nio.file.Files/createTempDirectory "cclj" (make-array java.nio.file.attribute.FileAttribute 0))))

(defn- delete-tree [dir]
  (doseq [f (reverse (file-seq dir))] (io/delete-file f true)))

(defn- run-program
  "Runs the executable, the classpath's resources where it finds them after
  those of a CCLJ_RESOURCE_PATH there is. Returns its exit status."
  [exe args copts]
  (let [pb (doto (ProcessBuilder. ^java.util.List (into [(.getAbsolutePath (io/file exe))] args)) (.inheritIO))
        env (.environment pb)
        dirs (concat (remove empty? [(get env "CCLJ_RESOURCE_PATH")])
                     (map str (deps/resource-dirs (binding [p/*mode* nil] (c/dep-roots copts)))))]
    (when (seq dirs) (.put env "CCLJ_RESOURCE_PATH" (str/join ":" dirs)))
    (.waitFor (.start pb))))

(defn- run-tests
  "Builds the test program, as `out` if given, and runs it. Returns its exit status."
  [paths {:keys [only out]} copts build-opts]
  (let [{:keys [nss roots]} (c/test-namespaces (or (seq paths) ["test"]) only)
        dir (temp-dir)
        file (io/file dir "src" "user_tests.clj")
        exe (or out (str (io/file dir "tests")))]
    (try
      (io/make-parents file)
      (spit file (test-program nss))
      (let [program (c/compile-program (str file) (update copts :source-paths #(into (vec %) roots)))]
        (c/build-c (c/write-program program (str (io/file dir "c" "user_tests.c"))) exe (build-opts program)))
      (p/done (when out (str "built " out)))
      (run-program exe [] copts)
      (finally (delete-tree dir)))))

(defn -main [& argv]
  (let [[cmd & args] argv
        {:keys [positional out cc keep-c prefix debug release sanitize resources quiet] :as opts} (parse-opts args)
        tty (= "1" (System/getenv "CCLJ_TTY"))
        file (first positional)
        ;; the C, if it stays, is what a debugger shows
        debug (when debug (if (or keep-c (= cmd "compile")) :c :clj))
        copts (cond-> (select-keys opts [:source-paths :deps-file :aliases :no-deps]) debug (assoc :debug debug))
        build-opts (fn [program] (cond-> (select-keys program [:native :libs]) cc (assoc :cc cc) debug (assoc :debug debug)
                                   release (assoc :release true) sanitize (assoc :sanitize true)))
        status
        (binding [p/*mode* (cond quiet nil tty :tty (= cmd "run") nil :else :lines)]
        (p/start!)
        (try
          (when (and release debug)
            (throw (ex-info "--release and --debug do not go together" {:cclojure/error true})))
          (when (and sanitize (or debug release))
            (throw (ex-info "--sanitize goes with neither --debug nor --release" {:cclojure/error true})))
          (when (and sanitize (= cmd "lib"))
            (throw (ex-info "--sanitize is for programs (build, run, test), not lib: the host would need the sanitizers' runtime too" {:cclojure/error true})))
          (when (and release (= cmd "lib"))
            (throw (ex-info "--release is for programs (build, run, test), not lib: a library's objects would be LLVM bitcode" {:cclojure/error true})))
          (case cmd
            "compile"
            (let [out (or out (str (base-name file) ".c"))]
              (let [{:keys [native]} (compile-to file out copts)]
                (p/done (str "wrote " out))
                (note-native native))
              0)
            "build"
            (let [exe (or out (base-name file))
                  program (c/compile-program file copts)]
              (if keep-c
                (c/build-c (c/write-program program (str exe ".c")) exe (build-opts program))
                (let [dir (java.nio.file.Files/createTempDirectory "cclj" (make-array java.nio.file.attribute.FileAttribute 0))]
                  (try
                    (c/build-c (c/write-program program (str dir "/" (base-name file) ".c"))
                               exe (build-opts program))
                    (finally
                      (doseq [f (reverse (file-seq (.toFile dir)))] (io/delete-file f true))))))
              (when resources
                (let [roots (c/dep-roots copts)]
                  (p/stage "copying resources")
                  (deps/copy-resources! roots (io/file (.getParentFile (.getAbsoluteFile (io/file exe))) "resources"))))
              (p/done (str "built " exe))
              0)
            "run"
            (let [dir (java.nio.file.Files/createTempDirectory "cclj" (make-array java.nio.file.attribute.FileAttribute 0))
                  exe (str dir "/" (base-name file))]
              (let [{:keys [c-paths] :as program} (compile-to file (str exe ".c") copts)]
                (c/build-c c-paths exe (build-opts program)))
              (p/done)
              (run-program exe (rest positional) copts))
            "test"
            (run-tests positional opts copts build-opts)
            "lib"
            (let [out (or out (str "lib" (c/default-prefix (base-name file)) ".a"))
                  {:keys [lib header pc host-ldflags]} (c/build-lib positional out
                                                       (cond-> (assoc copts :keep-c keep-c)
                                                         cc (assoc :cc cc)
                                                         prefix (assoc :prefix prefix)))]
              (p/done)
              (println (str "wrote " lib ", " header " and " pc))
              (when (seq host-ldflags)
                (println "note: programs linking" lib "also need:" (str/join " " host-ldflags)
                         "(pkg-config --libs gives them too)"))
              0)
            "runtime"
            (do (c/write-runtime file debug) 0)
            (do (usage) 2))
          (catch Exception e (p/done) (report-error e file))))]
    (shutdown-agents)
    (System/exit status)))
