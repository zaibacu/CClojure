(ns cclojure.bench-runner
  "Benchmarks of the compiled code, to run with every change.

  Each file in bench/programs defines `benchmarks`, a seq of [name thunk].
  The runner appends bench/harness.clj (which times each thunk and prints
  its median) to it, builds it with bin/cclj, runs the binary --runs times
  and reports, per benchmark, the median over the runs and their range,
  and per program its build time, the collector's pauses and peak memory.

    clojure -M:bench                      all programs
    clojure -M:bench numbers seqs         programs whose name contains any
    clojure -M:bench --against main       also build with the compiler at
                                          that git revision, run both in
                                          turn, and compare
    clojure -M:bench --jvm                also run on JVM Clojure, compare,
                                          and check that results agree
    clojure -M:bench --save base.edn      write the results to a file
    clojure -M:bench --baseline base.edn  compare with results saved before
    clojure -M:bench --check              exit 1 if anything got slower
    clojure -M:bench --quick              one short run, for a smoke test

  Options: --runs N (default 3), --threshold PCT (default 5): a change is
  reported only when the medians differ by more than that and the ranges of
  the runs do not overlap. --only TEXT runs the benchmarks whose name
  contains it."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.pprint :as pp]
            [clojure.string :as str]))

(def ^:private root (.getCanonicalPath (io/file ".")))

;; ------------------------------------------------------------- options

(defn- parse-args [args]
  (loop [opts {:runs 3 :threshold 5.0 :filters []} [a & more :as args] args]
    (cond
      (empty? args) opts
      (= a "--against") (recur (assoc opts :against (first more)) (rest more))
      (= a "--baseline") (recur (assoc opts :baseline (first more)) (rest more))
      (= a "--save") (recur (assoc opts :save (first more)) (rest more))
      (= a "--runs") (recur (assoc opts :runs (Long/parseLong (first more))) (rest more))
      (= a "--threshold") (recur (assoc opts :threshold (Double/parseDouble (first more))) (rest more))
      (= a "--only") (recur (assoc opts :only (first more)) (rest more))
      (= a "--jvm") (recur (assoc opts :jvm true) more)
      (= a "--check") (recur (assoc opts :check true) more)
      (= a "--quick") (recur (assoc opts :quick true :runs 1) more)
      (str/starts-with? a "--") (throw (ex-info (str "Unknown option " a) {}))
      :else (recur (update opts :filters conj a) more))))

;; ------------------------------------------------------------- running

(defn- env [extra] (merge (into {} (System/getenv)) extra))

(defn- sh-in [dir extra-env & cmd]
  (apply sh/sh (concat cmd [:dir dir :env (env extra-env)])))

(defn- programs [filters]
  (->> (.listFiles (io/file root "bench/programs"))
       (filter #(str/ends-with? (.getName %) ".clj"))
       (filter (fn [f] (or (empty? filters) (some #(str/includes? (.getName f) %) filters))))
       (sort-by #(.getName %))))

(defn- prog-name [f] (str/replace (.getName f) #"\.clj$" ""))

(defn- generate
  "The program with the harness appended, in dir, under the program's name"
  [f dir]
  (let [out (io/file dir (.getName f))]
    (spit out (str (slurp f) "\n\n" (slurp (io/file root "bench/harness.clj"))))
    out))

(defn- build
  "Builds src with the compiler checked out at checkout; the binary path."
  [checkout src exe]
  (let [t0 (System/nanoTime)
        r (sh-in checkout {} (str checkout "/bin/cclj") "build" (str src) "-o" (str exe))
        ms (/ (- (System/nanoTime) t0) 1e6)]
    (when-not (zero? (:exit r))
      (throw (ex-info (str "Build failed: " src " with " checkout "\n" (:out r) (:err r)) {})))
    {:exe (str exe) :build-ms ms}))

(def ^:private mac? (str/includes? (str/lower-case (System/getProperty "os.name")) "mac"))
(def ^:private time-cmd
  (when (.canExecute (io/file "/usr/bin/time")) (if mac? ["/usr/bin/time" "-l"] ["/usr/bin/time" "-v"])))

(defn- peak-rss-mb [err]
  (if mac?
    (when-let [[_ b] (re-find #"(\d+)\s+maximum resident set size" err)] (/ (Long/parseLong b) 1048576.0))
    (when-let [[_ k] (re-find #"Maximum resident set size \(kbytes\): (\d+)" err)] (/ (Long/parseLong k) 1024.0))))

(defn- parse-bench-lines [out]
  (for [l (str/split-lines out) :when (str/starts-with? l "BENCH\t")]
    (let [[_ nm median mn calls h shown] (str/split l #"\t" 7)]
      {:name nm :median (Double/parseDouble median) :min (Double/parseDouble mn)
       :calls (Long/parseLong calls) :hash h :shown shown})))

(defn- parse-gc [err]
  (let [pauses (for [[_ ms] (re-seq #"(?m)^\[gc #\d+\] ([0-9.]+)ms" err)] (Double/parseDouble ms))]
    {:gcs (count pauses) :gc-ms (reduce + 0.0 pauses) :gc-max-ms (reduce max 0.0 pauses)}))

(defn- bench-env [opts]
  (cond-> {}
    (:quick opts) (assoc "BENCH_QUICK" "1")
    (:only opts) (assoc "BENCH_ONLY" (:only opts))))

(defn- run-native
  "One run of a binary: its benchmark lines, collections and peak memory"
  [exe opts]
  (let [r (apply sh-in root (merge (bench-env opts) {"CCLJ_GC_VERBOSE" "1"}) (concat time-cmd [exe]))]
    (when-not (zero? (:exit r))
      (throw (ex-info (str exe " failed (exit " (:exit r) ")\n" (:out r) (:err r)) {})))
    (merge {:benches (parse-bench-lines (:out r)) :rss-mb (peak-rss-mb (:err r))}
           (parse-gc (:err r)))))

(defn- run-jvm [src opts]
  ;; the JIT needs a longer warm-up than the native code
  (let [r (sh-in (str (.getParentFile (io/file src))) (merge {"BENCH_WARMUP_MS" (if (:quick opts) "300" "3000")}
                                                             (bench-env opts))
                 "clojure" "-M" (str root "/test/jvm-run.clj") (str src))]
    (when-not (zero? (:exit r))
      (throw (ex-info (str "JVM run failed: " src "\n" (:out r) (:err r)) {})))
    {:benches (parse-bench-lines (:out r))}))

;; ---------------------------------------------------------- summarizing

(defn- median [xs] (let [s (vec (sort xs))] (when (seq s) (nth s (quot (count s) 2)))))

(defn- summarize
  "Runs of one side for one program: per benchmark the median of the runs'
  medians, and their range; per program the median build, gc and memory"
  [runs build-ms]
  {:benchmarks (into {}
                     (for [[nm bs] (group-by :name (mapcat :benches runs))]
                       [nm {:median (median (map :median bs)) :lo (apply min (map :median bs))
                            :hi (apply max (map :median bs)) :hash (:hash (first bs)) :shown (:shown (first bs))
                            :order (.indexOf ^java.util.List (mapv :name (:benches (first runs))) nm)}]))
   :program {:build-ms build-ms
             :gcs (median (keep :gcs runs)) :gc-ms (median (keep :gc-ms runs))
             :gc-max-ms (median (keep :gc-max-ms runs)) :rss-mb (median (keep :rss-mb runs))}})

(defn- change
  "The change from base to cur, and whether it is beyond noise"
  [cur base threshold]
  (when (and cur base (pos? (:median base)))
    (let [pct (* 100.0 (/ (- (:median cur) (:median base)) (:median base)))
          apart (or (> (:lo cur) (:hi base)) (< (:hi cur) (:lo base)))]
      {:pct pct :significant (and apart (> (Math/abs pct) threshold))})))

(defn- fmt-ms [x] (cond (nil? x) "-" (< x 10) (format "%.2f" x) (< x 100) (format "%.1f" x) :else (format "%.0f" x)))

(defn- fmt-change [{:keys [pct significant]}]
  (cond (nil? pct) ""
        (not significant) (format "%+.0f%%" pct)
        (pos? pct) (format "%+.0f%% SLOWER" pct)
        :else (format "%+.0f%% faster" pct)))

(defn- git [& args] (str/trim (:out (apply sh/sh "git" (concat args [:dir root])))))

;; ---------------------------------------------------------------- main

(defn- report [progs results opts]
  (let [base-label (or (:against opts) (some-> (:baseline-data opts) :rev) "base")
        failed (for [p progs :when (get-in results [(prog-name p) :error])] (prog-name p))
        rows (for [p progs
                   :when (get-in results [(prog-name p) :cur])
                   :let [nm (prog-name p) cur (get-in results [nm :cur])
                         base (or (get-in results [nm :base]) (get-in opts [:baseline-data :programs nm]))
                         jvm (get-in results [nm :jvm])]]
               [nm cur base jvm])
        regressions (atom [])
        ratios-base (atom [])
        ratios-jvm (atom [])
        mismatches (atom [])]
    (doseq [[nm cur base jvm] rows]
      (println)
      (let [{:keys [build-ms gcs gc-ms gc-max-ms rss-mb]} (:program cur)
            bp (:program base)]
        (println (str nm "  (build " (format "%.1fs" (/ build-ms 1000))
                      (when bp (str " vs " (format "%.1fs" (/ (:build-ms bp) 1000))))
                      ", " gcs " collections " (fmt-ms gc-ms) " ms, longest " (fmt-ms gc-max-ms) " ms"
                      (when bp (str " vs " (:gcs bp) " / " (fmt-ms (:gc-ms bp)) " / " (fmt-ms (:gc-max-ms bp))))
                      (when rss-mb (str ", peak " (format "%.0f MB" rss-mb)
                                        (when (:rss-mb bp) (format " vs %.0f MB" (:rss-mb bp)))))
                      ")")))
      (let [table (for [[bn b] (sort-by (comp :order val) (:benchmarks cur))
                        :let [bb (get-in base [:benchmarks bn])
                              jb (get-in jvm [:benchmarks bn])
                              ch (change b bb (:threshold opts))]]
                    (do
                      (when bb (swap! ratios-base conj (/ (:median b) (:median bb))))
                      (when jb (swap! ratios-jvm conj (/ (:median b) (:median jb))))
                      (when (and (:significant ch) (pos? (:pct ch))) (swap! regressions conj (str nm " / " bn " " (fmt-change ch))))
                      (when (and jb (not= (:hash jb) (:hash b)))
                        (swap! mismatches conj (str nm " / " bn ": native " (:shown b) ", JVM " (:shown jb))))
                      (when (and bb (:hash bb) (not= (:hash bb) (:hash b)))
                        (swap! mismatches conj (str nm " / " bn ": now " (:shown b) ", " base-label " " (:shown bb))))
                      (cond-> {"benchmark" bn
                               "ms" (fmt-ms (:median b))
                               "runs" (if (= (:lo b) (:hi b)) "" (str (fmt-ms (:lo b)) "-" (fmt-ms (:hi b))))}
                        (or base (:baseline-data opts)) (assoc (str base-label " ms") (fmt-ms (:median bb)) "change" (fmt-change ch))
                        (:jvm opts) (assoc "JVM ms" (fmt-ms (:median jb))
                                           "/JVM" (if jb (format "%.2fx" (/ (:median b) (:median jb))) "-")))))]
        (pp/print-table (keys (first table)) table)))
    (let [geo (fn [xs] (Math/exp (/ (reduce + (map #(Math/log %) xs)) (count xs))))]
      (println)
      (when (seq @ratios-base)
        (println (format "Geometric mean, now / %s: %.3f (%+.1f%%)" base-label (geo @ratios-base) (* 100 (dec (geo @ratios-base))))))
      (when (seq @ratios-jvm)
        (println (format "Geometric mean, native / JVM: %.2fx" (geo @ratios-jvm))))
      (when (seq @mismatches)
        (println "\nResults that differ:")
        (doseq [m @mismatches] (println " " m)))
      (when (seq @regressions)
        (println "\nSlower beyond noise:")
        (doseq [r @regressions] (println " " r)))
      (when (seq failed)
        (println "\nFailed:" (str/join ", " failed))))
    {:regressions (concat @regressions failed) :mismatches @mismatches}))

(defn -main [& args]
  (let [opts (parse-args args)
        opts (cond-> opts (:baseline opts) (assoc :baseline-data (edn/read-string (slurp (:baseline opts)))))
        progs (programs (:filters opts))
        tmp (.toFile (java.nio.file.Files/createTempDirectory "cclj-bench" (make-array java.nio.file.attribute.FileAttribute 0)))
        against-dir (when (:against opts) (str tmp "/against"))
        rev (str (git "rev-parse" "--short" "HEAD") (when (seq (git "status" "--porcelain" "--" "src" "resources")) "+changes"))]
    (when against-dir
      (let [r (sh/sh "git" "worktree" "add" "--detach" against-dir (:against opts) :dir root)]
        (when-not (zero? (:exit r)) (throw (ex-info (str "git worktree: " (:err r)) {})))))
    (let [failed?
    (try
      (println (str "cclojure at " rev (when against-dir (str ", against " (:against opts) " (" (git "rev-parse" "--short" (:against opts)) ")"))
                    "; " (:runs opts) " run(s) each" (when (:quick opts) ", quick")))
      (let [results
            (into {}
                  (for [p progs]
                    (try
                    (let [nm (prog-name p)
                          src (generate p tmp)
                          _ (do (print (str "  " nm ": building")) (flush))
                          cur-b (build root src (io/file tmp (str nm "-cur")))
                          base-b (when against-dir (build against-dir src (io/file tmp (str nm "-base"))))
                          _ (do (print ", running") (flush))
                          ;; the two in turn, so that both see the same machine
                          runs (doall (for [_ (range (:runs opts))]
                                        {:cur (run-native (:exe cur-b) opts)
                                         :base (when base-b (run-native (:exe base-b) opts))}))
                          jvm (when (:jvm opts) (print ", on the JVM") (flush) (summarize [(run-jvm src opts)] nil))]
                      (println)
                      [nm (cond-> {:cur (summarize (map :cur runs) (:build-ms cur-b))}
                            base-b (assoc :base (summarize (map :base runs) (:build-ms base-b)))
                            jvm (assoc :jvm jvm))])
                    (catch Exception e
                      (println (str "\n  " (prog-name p) " FAILED: " (first (str/split-lines (str (.getMessage e))))))
                      (let [lines (str/split-lines (str (.getMessage e)))]
                        (doseq [l (take 3 (filter #(re-find #"Exception|rror" %) (rest lines)))] (println "   " l)))
                      [(prog-name p) {:error (.getMessage e)}]))))
            {:keys [regressions mismatches]} (report progs results opts)]
        (when-let [f (:save opts)]
          (spit f (with-out-str
                    (pp/pprint {:rev rev :date (str (java.time.LocalDateTime/now))
                                :machine (str (System/getProperty "os.name") " " (System/getProperty "os.arch")
                                              ", " (.availableProcessors (Runtime/getRuntime)) " cpus")
                                :programs (into (sorted-map) (for [[nm r] results :when (:cur r)] [nm (:cur r)]))})))
          (println "\nSaved to" f))
        (and (:check opts) (boolean (or (seq regressions) (seq mismatches)))))
      (finally
        (when against-dir (sh/sh "git" "worktree" "remove" "--force" against-dir :dir root))))]
      (shutdown-agents)
      (System/exit (if failed? 1 0)))))
