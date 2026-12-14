;; Runs a test program on the JVM the way cclojure runs it: load the file,
;; then call -main (if the program defines one) with no arguments.
(let [file (first *command-line-args*)
      first-form (with-open [r (java.io.PushbackReader. (clojure.java.io/reader file))] (read r))
      ns-sym (if (and (seq? first-form) (= 'ns (first first-form))) (second first-form) 'user)]
  (load-file file)
  (when-let [m (ns-resolve (the-ns ns-sym) '-main)]
    (m))
  (flush))
