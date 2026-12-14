;; java.io in cclojure: files, readers and writers, line-seq, with-open, binding *out*,
;; with-out-str, slurp and spit, java.io.File.
(require '[clojure.java.io :as io])
(def d "/tmp/cclj-test-24-io")
(println (str (io/file d "a//b/")) (str (io/file "/" "x")) (str (io/file "" "x")) (str (io/file "a/" "b" "c"))
         (= (io/file "a") (io/file "a/")))
(spit (str d ".txt") "line one\r\nline two\rline três\n\nlast")
(with-open [r (io/reader (str d ".txt"))]
  (println (vec (line-seq r))))
(spit (str d ".txt") "more\n" :append true)
(println (pr-str (slurp (str d ".txt"))))
(println (pr-str (slurp (io/file (str d ".txt")))))
(let [s (with-out-str (print "a" 1) (println [1 "x"]) (binding [*out* *err*] (print "")) (print \z))]
  (println (pr-str s)))
(with-open [w (io/writer (str d "2.txt"))]
  (binding [*out* w] (println "to file" 42) (print "é")))
(println (pr-str (slurp (str d "2.txt"))))
(with-open [o (io/output-stream (str d "3.bin"))]
  (.write o (.getBytes "abc")))
(println (slurp (io/input-stream (str d "3.bin"))))
(println (try (slurp "/nonexistent/x") (catch java.io.FileNotFoundException e (ex-message e))))
(println (try (io/reader "/tmp") (catch java.io.FileNotFoundException e (ex-message e))))
(let [sw (java.io.StringWriter.)] (binding [*out* sw] (prn {:a "b"})) (println (pr-str (str sw))))
(with-open [r (io/reader (io/input-stream (.getBytes "x\ny")))] (println (line-seq r)))
