(ns dynamic)

(def ^:dynamic *level* 0)
(defn show [] (str "level " *level*))
(println (show))
(binding [*level* 1]
  (println (show))
  (binding [*level* 2] (println (show)))
  (println (show)))
(println (show))
(try (binding [*level* 9] (throw (ex-info "x" {}))) (catch Exception _ nil))
(println (show) "after throw")

(def counter 0)
(alter-var-root #'counter + 5)
(println counter)

(defn fetch [] :real)
(defn caller [] (fetch))
(with-redefs [fetch (fn [] :mocked)] (println (caller)))
(println (caller))

(def ^:dynamic *out-prefix* ">")
(defn log [& xs] (println (apply str *out-prefix* " " xs)))
(binding [*out-prefix* ">>"] (log "nested " 1))
(log "plain")
(println (with-out-str (binding [*level* 3] (print (show)))))
(printf "%s=%d%n" "x" 42)
