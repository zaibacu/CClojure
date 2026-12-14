(ns cclojure.main
  "Command line interface.

    cclj compile in.clj [-o out.c]     translate to C
    cclj build   in.clj [-o program]   translate and compile to an executable
    cclj run     in.clj [args...]      build into a temp dir and run
    cclj runtime DIR                   copy the C runtime sources into DIR"
  (:require [cclojure.compiler :as c]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:gen-class))

(defn- usage []
  (println "usage: cclj compile <file.clj> [-o out.c]")
  (println "       cclj build   <file.clj> [-o program] [--cc CC] [--keep-c]")
  (println "       cclj run     <file.clj> [args...]")
  (println "       cclj runtime <dir>"))

(defn- parse-opts [args]
  (loop [args args opts {:positional []}]
    (if-let [[a & more] (seq args)]
      (case a
        "-o" (recur (rest more) (assoc opts :out (first more)))
        "--cc" (recur (rest more) (assoc opts :cc (first more)))
        "--keep-c" (recur more (assoc opts :keep-c true))
        (recur more (update opts :positional conj a)))
      opts)))

(defn- base-name [path]
  (let [n (.getName (io/file path))]
    (str/replace n #"\.clj[cs]?$" "")))

(defn- report-error [^Throwable e file]
  (let [d (ex-data e)]
    (binding [*out* *err*]
      (if (:cclojure/error d)
        (println (str file (when-let [l (:line d)] (str ":" l)) ": error: " (.getMessage e)
                      (when-let [f (:form d)]
                        (str "\n  in: " (let [s (pr-str f)] (if (> (count s) 200) (str (subs s 0 200) "...") s))))))
        (do (println (str file ": " (.getMessage e)))
            (when (System/getenv "CCLJ_DEBUG") (.printStackTrace e)))))
    1))

(defn- compile-file [file]
  (c/compile-string (slurp file)))

(defn -main [& argv]
  (let [[cmd & args] argv
        {:keys [positional out cc keep-c]} (parse-opts args)
        file (first positional)
        status
        (try
          (case cmd
            "compile"
            (let [out (or out (str (base-name file) ".c"))]
              (spit out (compile-file file))
              0)
            "build"
            (let [exe (or out (base-name file))
                  c-path (str exe ".c")]
              (spit c-path (compile-file file))
              (c/build-c c-path exe (cond-> {} cc (assoc :cc cc)))
              (when-not keep-c (io/delete-file c-path true))
              0)
            "run"
            (let [dir (java.nio.file.Files/createTempDirectory "cclj" (make-array java.nio.file.attribute.FileAttribute 0))
                  exe (str dir "/" (base-name file))
                  c-path (str exe ".c")]
              (spit c-path (compile-file file))
              (c/build-c c-path exe (cond-> {} cc (assoc :cc cc)))
              (let [pb (doto (ProcessBuilder. ^java.util.List (into [exe] (rest positional)))
                         (.inheritIO))]
                (.waitFor (.start pb))))
            "runtime"
            (do (c/write-runtime file) 0)
            (do (usage) 2))
          (catch Exception e (report-error e file)))]
    (shutdown-agents)
    (System/exit status)))
