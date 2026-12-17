;; The timing harness: bench/runner appends this to a benchmark program
;; (which defines `benchmarks`, a seq of [name thunk]), in the program's own
;; namespace, so that the same file runs natively and on the JVM.
;;
;; For each benchmark: warm-up calls until at least BENCH_WARMUP_MS (300)
;; have passed (and 3 calls), then timed calls until BENCH_MEASURE_MS (1000)
;; (and 5 calls, at most 1000). Prints one line per benchmark:
;;   BENCH <tab> name <tab> median ms <tab> min ms <tab> calls <tab> result hash <tab> result
;; BENCH_QUICK=1 shortens both phases, for a smoke run.

(defn- bench-env-ms [k default]
  (let [quick (System/getenv "BENCH_QUICK")
        v (System/getenv k)]
    (cond v (Long/parseLong v)
          (and quick (not= quick "")) (quot default 10)
          :else default)))

(defn- bench-now-ms [] (/ (double (System/nanoTime)) 1e6))

(defn- bench-shown [r]
  (let [s (pr-str r)]
    (if (> (count s) 60) (str (subs s 0 57) "...") s)))

(defn- bench-one [nm f warmup-ms measure-ms]
  (let [t0 (bench-now-ms)
        r (loop [i 0 r nil]
            (if (and (>= i 3) (>= (- (bench-now-ms) t0) warmup-ms))
              r
              (recur (inc i) (f))))
        t1 (bench-now-ms)
        times (loop [ts []]
                (if (and (>= (count ts) 5)
                         (or (>= (- (bench-now-ms) t1) measure-ms) (>= (count ts) 1000)))
                  ts
                  (let [s (bench-now-ms)]
                    (f)
                    (recur (conj ts (- (bench-now-ms) s))))))
        sorted (vec (sort times))
        median (nth sorted (quot (count sorted) 2))]
    (println (str "BENCH\t" nm "\t" (format "%.3f" median) "\t" (format "%.3f" (first sorted)) "\t"
                  (count sorted) "\t" (hash r) "\t" (bench-shown r)))
    (flush)))

(defn -main [& _]
  (let [warmup-ms (bench-env-ms "BENCH_WARMUP_MS" 300)
        measure-ms (bench-env-ms "BENCH_MEASURE_MS" 1000)
        only (System/getenv "BENCH_ONLY")]
    (doseq [[nm f] (benchmarks)
            :when (or (nil? only) (= only "") (.contains ^String nm only))]
      (bench-one nm f warmup-ms measure-ms))))
