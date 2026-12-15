(ns app.main
  "One namespace in several files (load), a namespace reached only through
  requiring-resolve (which requires this one back), and vars as objects."
  (:require [clojure.string :as str]))

(def ^:dynamic *depth* 0)

(defn- shout [s] (str/upper-case s))

(load "main_parts/helpers")

(defn twice [x] (* 2 x))

(defrecord Point [x y])

(defn -main []
  ;; the part sees this namespace's privates and aliases, and defines its own
  (println (helper "part") (part-value) (shout "ok"))
  ;; requiring-resolve: the namespace is loaded on first use; it requires us
  (let [greet (requiring-resolve 'app.late/greet)]
    (println (greet "you") (greet "again")))
  (println ((requiring-resolve 'app.late/counted)))
  (println ((requiring-resolve 'app.late/counted)))
  (println (some? (requiring-resolve 'app.late/missing)))
  ;; a symbol known only at run time
  (let [sym (symbol "app.late" (str "gr" "eet"))]
    (println ((requiring-resolve sym) "dynamic")))
  (println (try (requiring-resolve (symbol "greet")) (catch IllegalArgumentException e (.getMessage e))))
  ;; vars
  (let [v #'twice]
    (println (var? v) (var? twice) (fn? v) (v 21) (@v 4) (= (deref v) twice) (= v #'twice) (= v #'shout))
    (println (pr-str v) (str v) (pr-str #'*depth*))
    (println (:name (meta v)) (apply v [5]) (map v [1 2 3])))
  (binding [*depth* 3] (println (deref #'*depth*) @#'*depth*))
  (println (= (var-get #'twice) twice))
  (println (:tag (alter-meta! #'twice assoc :tag :x)) (reset-meta! #'twice {:a 1}))
  ;; small things
  (println (map (juxt ident? simple-ident? qualified-ident? simple-symbol? qualified-symbol?
                      simple-keyword? qualified-keyword?)
                [:a :a/b 'c 'c/d "e" nil]))
  (println (volatile? (volatile! 1)) (volatile? (atom 1)))
  (println (map->Point {:x 1 :y 2})))
