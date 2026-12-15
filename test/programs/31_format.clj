(doseq [f ["%.1f" "%.0f" "%.2f" "%f" "%e" "%.2e" "%.0e" "%g" "%.3g" "%(,.2f" "%(.1e" "%08.2f" "%+.1f" "% .1f" "%,.3f" "%E" "%-10.1f|" "%(12.1f" "%(012.1f" "%,015.1f" "%+,08.0f" "%#.0f"]]
  (println f (mapv #(try (format f %) (catch Throwable e (.getMessage e))) [2.25 2.5 0.125 -1234.5 1.005 0.05 1e15 123456789.125 0.0 -0.0 1e-5 9.995 0.00012345 ##NaN ##Inf ##-Inf 1.7976931348623157E308])))
(println (mapv #(try (format % -1234567) (catch Throwable e (.getMessage e))) ["%d" "%(d" "%,(d" "%(12d" "%(012d" "%+d" "%,015d" "%-12d|" "%x" "%o"]))
(println (format "%-6s|%6s|%.2s|%S|%5c|%6b|%B|%s|%d|%.3f|%5d|%c|%.1s" "žė" "žė" "žėž" "straße ž" \ž true nil nil nil nil nil nil nil))
(println (mapv #(format "%.0f %.1f %.3f %.17f %.20f %.1g %.10g %12.3g|%-12.3g|%#x %#o" % % % % % % % % % 255 8) [0.5 1.5 0.4999 0.95 0.00049999 999.96 1.0E-10 123456.789 4.9E-324]))
(prn (double 2/3) (double -2/3) (double 1/49) (double 1/1024) (double 1/9223372036854775807) (+ 0.0 2/3))
(println (format "%2$s %1$s %<s %s %3$,d" 1 2 1234567) (str (Exception. "x")) (str (ex-info "boom" {:a 1})))
(println (map decimal? [1 1.5 nil]))
(let [d (java.io.File. "test/programs/..")]
  (println (some? (some (fn [f] (= "31_format.clj" (.getName f))) (file-seq d))) (= d (first (file-seq d)))
           (count (file-seq (java.io.File. "no-such-dir")))))
(println (mapv (fn [args] (try (apply format args) (catch IllegalArgumentException e (.getMessage e)))) [["%d" 1.5] ["%d"] ["%f" 1]]))
(println (map (fn [x] (= (rationalize x) (rationalize x))) [1 0.1]) (rationalize 0.1) (rationalize -1.25) (rationalize 1/3) (rationalize 7) (rationalize 1.5E-7) (long (rationalize 1.0E10)))
