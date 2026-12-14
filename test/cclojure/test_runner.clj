(ns cclojure.test-runner
  "Compiles every program in tests/programs with cclojure, runs it, and
  compares its stdout with tests/expected/<name>.out, which holds the output
  of the same program on the JVM (see tests/jvm-run.clj).

    clojure -M:test            run all tests
    clojure -M:test 03 seqs    run tests whose name contains any argument
    clojure -M:test --regen    regenerate expected output with JVM Clojure"
  (:require [cclojure.compiler :as c]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]))

(defn- programs [filters]
  (->> (.listFiles (io/file "tests/programs"))
       (filter #(str/ends-with? (.getName %) ".clj"))
       (filter (fn [f] (or (empty? filters) (some #(str/includes? (.getName f) %) filters))))
       (sort-by #(.getName %))))

(defn- base [f] (str/replace (.getName f) #"\.clj$" ""))

(defn- first-diff [expected actual]
  (let [e (str/split-lines expected) a (str/split-lines actual)
        i (or (first (keep-indexed (fn [i [x y]] (when (not= x y) i)) (map vector e a)))
              (min (count e) (count a)))]
    (str "  line " (inc i) "\n"
         "    expected: " (get e i "<end of output>") "\n"
         "    actual:   " (get a i "<end of output>"))))

(defn- run-test [f tmp]
  (let [name (base f)
        expected (slurp (io/file "tests/expected" (str name ".out")))
        exe (str tmp "/" name)
        c-path (str exe ".c")
        t0 (System/nanoTime)]
    (try
      (spit c-path (c/compile-string (slurp f)))
      (c/build-c c-path exe {})
      (let [{:keys [exit out err]} (sh/sh exe)
            ms (quot (- (System/nanoTime) t0) 1000000)]
        (cond
          (not (zero? exit)) {:name name :ok false :msg (str "  exit " exit "\n" err)}
          (not= out expected) {:name name :ok false :msg (first-diff expected out)}
          :else {:name name :ok true :ms ms}))
      (catch Exception e
        {:name name :ok false :msg (str "  " (.getMessage e))}))))

(defn- regen [files]
  (doseq [f files]
    (let [{:keys [out err exit]} (sh/sh "clojure" "-M" "tests/jvm-run.clj" (.getPath f))]
      (when-not (zero? exit) (println "JVM failed on" (.getName f) "\n" err))
      (spit (io/file "tests/expected" (str (base f) ".out")) out)
      (println "regenerated" (base f)))))

(defn -main [& args]
  (let [regen? (some #{"--regen"} args)
        files (programs (remove #{"--regen"} args))]
    (if regen?
      (regen files)
      (let [tmp (str (java.nio.file.Files/createTempDirectory "cclj-test" (make-array java.nio.file.attribute.FileAttribute 0)))
            results (doall (for [f files]
                             (let [r (run-test f tmp)]
                               (println (if (:ok r) "PASS" "FAIL") (:name r) (if (:ok r) (str "(" (:ms r) " ms)") ""))
                               (when-not (:ok r) (println (:msg r)))
                               (flush)
                               r)))
            failed (remove :ok results)]
        (println (str "\n" (- (count results) (count failed)) "/" (count results) " passed"))
        (shutdown-agents)
        (System/exit (if (seq failed) 1 0))))))
