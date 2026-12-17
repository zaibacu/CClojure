(ns app.main
  (:require [app.ffi :as ffi :refer [sqrt]]
            [cclojure.c :as c]))

(c/include "<limits.h>")

(defn -main [& _]
  (println "sqrt" (sqrt 16.0) (sqrt 2) "pow" (ffi/pow 2 10) "hypot" (ffi/hypot 3 4))
  (println "abs" (ffi/c-abs -42) "strlen" (ffi/strlen "hello") (ffi/strlen "") "atol" (ffi/atol "  123xyz"))
  (println "toupper" (char (ffi/toupper (int \q))))
  (println "first-class" (map sqrt [1 4 9]) (map ffi/c-abs [-1 2 -3]) (ffi/longest 6 8))
  (println "constants" ffi/int-max (> ffi/pi 3.14159) ffi/double-size (c/sizeof "int32_t"))
  (println "expr" (c/expr long "INT_MAX - 1") (c/expr boolean "1 > 2"))
  (println "getenv" (ffi/getenv "CCLJ_SURELY_NOT_SET"))
  (println "fmt" (ffi/fmt 3.14159265))
  (let [xs [1.5 2.5 3.5 4.5]
        p (ffi/doubles->c xs)]
    (println "mean" (ffi/mean p (count xs)) "peek" (c/peek :double p 8)
             "offset" (c/peek :double (c/offset p 16)))
    (c/free p))
  (println "describe" (ffi/describe [10 20 30]))
  (dotimes [_ 3] (ffi/count-call!))
  (println "calls" (ffi/calls))
  (println "sum-list" (ffi/sum-list (range 101)) (ffi/sum-list []))
  (let [p (c/malloc 16)]
    (c/poke! :int32 p 0 -7)
    (c/poke! :uint8 p 4 255)
    (c/poke! :int64 p 8 1234567890123)
    (println "memory" (c/peek :int32 p 0) (c/peek :uint8 p 4) (c/peek :int64 p 8)
             (c/pointer? p) (c/null? p) (c/null? nil) (= p (c/offset p 0)) (= p (c/offset p 1)))
    (c/free p))
  (println "errors")
  (doseq [f [#(ffi/c-abs 5000000000)
             #(ffi/strlen 42)
             #(ffi/sqrt "x")
             #(c/peek :int nil)
             #(c/peek :quad (c/malloc 1))
             #(c/poke! :uint8 (c/malloc 1) 0 256)]]
    (println " " (try (f) (catch Exception e (str (.getName (class e)) ": " (ex-message e)))))))
