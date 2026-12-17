(ns app.ffi
  "C functions, constants and memory helpers used by app.main."
  (:require [cclojure.c :as c]))

(c/include "<math.h>" "<string.h>" "<stdlib.h>" "<stdio.h>" "<ctype.h>" "<limits.h>"
           "../native/stats.h")
(c/source "../native/stats.c")
(c/link "m")

;; libc
(c/defn ^double sqrt [^double x])
(c/defn ^double pow [^double x ^double y])
(c/defn ^double hypot [^double x ^double y])
;; as a value in the namespace that declares it
(def longest (if (< 1 2) hypot pow))
(c/defn ^int c-abs "abs" [^int n])
(c/defn ^size_t strlen [^String s])
(c/defn ^long atol [^String s])
(c/defn ^int toupper [^int ch])                       ; may be a macro
(c/defn ^int format-double "snprintf" [^pointer buf ^size_t n ^String fmt ^double x])
(c/defn ^String getenv [^String name])

;; constants and expressions
(c/def ^long int-max "INT_MAX")
(c/def ^double pi "M_PI")
(c/def ^long double-size "sizeof(double)")

;; our own C
(c/defn ^double mean "stats_mean" [^pointer xs ^size_t n])
(c/defn ^pointer describe* "stats_describe" [^pointer xs ^size_t n])
(c/defn ^void count-call! "stats_count_call" [])
(c/defn ^int calls "stats_calls" [])
(c/defn ^value sum-list "stats_sum_list" [^value coll])

(defn doubles->c
  "Copies numbers into a new C array of doubles; free it with c/free."
  [xs]
  (let [p (c/malloc (* (c/sizeof "double") (count xs)))]
    (doseq [[i x] (map-indexed vector xs)]
      (c/poke! :double p (* i double-size) x))
    p))

(defn describe [xs]
  (let [p (doubles->c xs)
        s (describe* p (count xs))]
    (try (c/string s)
         (finally (c/free s) (c/free p)))))

(defn fmt [x]
  (let [buf (c/malloc 32)
        n (format-double buf 32 "%.3f" x)]
    (try (c/string buf n) (finally (c/free buf)))))
