(ns cclojure.main
  "Command line interface.

    cclj compile in.clj [-o out.c]     translate to C (required namespaces
                                       go next to out.c, one .c/.h each)
    cclj build   in.clj [-o program]   translate and compile to an executable
    cclj run     in.clj [args...]      build into a temp dir and run
    cclj lib     in.clj... -o libx.a   build a static (.a) or shared (.so,
                                       .dylib) C library and its header x.h
    cclj runtime DIR                   copy the C runtime sources into DIR

  Required namespaces are looked up like Clojure does (app.my-util in
  app/my_util.clj) under the source root implied by in.clj's ns form, the
  directory of in.clj, and any --src DIR (also -I DIR)."
  (:require [cclojure.compiler :as c]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:gen-class))

(defn- usage []
  (println "usage: cclj compile <file.clj> [-o out.c] [--src DIR]...")
  (println "       cclj build   <file.clj> [-o program] [--src DIR]... [--cc CC] [--keep-c]")
  (println "       cclj run     <file.clj> [--src DIR]... [args...]")
  (println "       cclj lib     <file.clj>... [-o libname.a|.so|.dylib] [--prefix name] [--src DIR]... [--cc CC] [--keep-c]")
  (println "       cclj runtime <dir>"))

(defn- parse-opts [args]
  (loop [args args opts {:positional []}]
    (if-let [[a & more] (seq args)]
      (case a
        "-o" (recur (rest more) (assoc opts :out (first more)))
        "--cc" (recur (rest more) (assoc opts :cc (first more)))
        "--keep-c" (recur more (assoc opts :keep-c true))
        "--prefix" (recur (rest more) (assoc opts :prefix (first more)))
        ("--src" "-I") (recur (rest more) (update opts :source-paths (fnil conj []) (first more)))
        (recur more (update opts :positional conj a)))
      opts)))

(defn- base-name [path]
  (let [n (.getName (io/file path))]
    (str/replace n #"\.clj[cs]?$" "")))

(defn- report-error [^Throwable e file]
  (let [d (ex-data e)
        file (or (:file d) file)]
    (binding [*out* *err*]
      (if (:cclojure/error d)
        (println (str file (when-let [l (:line d)] (str ":" l)) ": error: " (.getMessage e)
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
    {:c-paths (c/write-program program c-path) :native (:native program)}))

(defn- note-native
  "After `compile`, tells what else building the C needs (from cclojure.c)."
  [{:keys [sources cflags ldflags]}]
  (when (or (seq sources) (seq cflags) (seq ldflags))
    (binding [*out* *err*]
      (println "note: the program uses C interop; also pass to cc:"
               (str/join " " (concat cflags sources ldflags))))))

(defn -main [& argv]
  (let [[cmd & args] argv
        {:keys [positional out cc keep-c source-paths prefix]} (parse-opts args)
        file (first positional)
        copts {:source-paths source-paths}
        status
        (try
          (case cmd
            "compile"
            (let [out (or out (str (base-name file) ".c"))]
              (note-native (:native (compile-to file out copts)))
              0)
            "build"
            (let [exe (or out (base-name file))
                  program (c/compile-program file copts)]
              (if keep-c
                (c/build-c (c/write-program program (str exe ".c")) exe
                           (cond-> {:native (:native program)} cc (assoc :cc cc)))
                (let [dir (java.nio.file.Files/createTempDirectory "cclj" (make-array java.nio.file.attribute.FileAttribute 0))]
                  (try
                    (c/build-c (c/write-program program (str dir "/" (base-name file) ".c"))
                               exe (cond-> {:native (:native program)} cc (assoc :cc cc)))
                    (finally
                      (doseq [f (reverse (file-seq (.toFile dir)))] (io/delete-file f true))))))
              0)
            "run"
            (let [dir (java.nio.file.Files/createTempDirectory "cclj" (make-array java.nio.file.attribute.FileAttribute 0))
                  exe (str dir "/" (base-name file))]
              (let [{:keys [c-paths native]} (compile-to file (str exe ".c") copts)]
                (c/build-c c-paths exe (cond-> {:native native} cc (assoc :cc cc))))
              (let [pb (doto (ProcessBuilder. ^java.util.List (into [exe] (rest positional)))
                         (.inheritIO))]
                (.waitFor (.start pb))))
            "lib"
            (let [out (or out (str "lib" (c/default-prefix (base-name file)) ".a"))
                  {:keys [lib header host-ldflags]} (c/build-lib positional out
                                                    (cond-> {:source-paths source-paths :keep-c keep-c}
                                                      cc (assoc :cc cc)
                                                      prefix (assoc :prefix prefix)))]
              (println "wrote" lib "and" header)
              (when (seq host-ldflags)
                (println "note: programs linking" lib "also need:" (str/join " " host-ldflags)))
              0)
            "runtime"
            (do (c/write-runtime file) 0)
            (do (usage) 2))
          (catch Exception e (report-error e file)))]
    (shutdown-agents)
    (System/exit status)))
