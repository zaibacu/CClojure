(ns main
  (:require [app.err :as err]))

(println (err/loud "hi"))
(println (err/try (throw (java.io.FileNotFoundException. "nope"))
           (catch :io e (str "io: " (ex-message e)))))
(println (err/try (Long/parseLong "x")
           (catch :arg _ "number format is an illegal argument")))
(println (err/clauses (a) b (c d)))
