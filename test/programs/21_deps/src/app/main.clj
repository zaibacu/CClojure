(ns app.main
  "A program whose libraries come from deps.edn."
  (:require [checksum.core :as ck]
            [clojure.tools.greet :refer [greet]]
            [strutil.core :as su])
  (:import [org.example Counter Doubler]))

(println (greet "deps"))
(println (su/slug "Hello, Native World!"))
(binding [su/*separator* "_"]
  (println (su/slug "Dynamic Vars From Libraries")))
(println "crc32:" (ck/crc32 "hello"))
(println "adler32:" (ck/adler32 "Wikipedia"))
(println "tagged:" (ck/tagged "Some Title") (ck/tagged ""))
(let [c (Counter.)] (println "class from the index:" (.add c 2) (.add c 3)))
(println "in a do:" (.twice (Doubler.) 21))
