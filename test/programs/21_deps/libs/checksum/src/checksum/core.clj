(ns checksum.core
  "A library with its own C code (outside src/) and a system library (zlib)."
  (:require [cclojure.c :as c]
            [strutil.core :as su]))

(c/include "<zlib.h>" "../../native/adler.h")
(c/source "../../native/adler.c")
(c/link "z")

(c/defn ^long adler32-of "adler32_of" [^String s])
(c/defn ^long zlib-crc32 "crc32" [^long crc ^String buf ^unsigned len])

(defn crc32 [^String s] (zlib-crc32 0 s (count s)))

(defn adler32 [s] (adler32-of s))

(defn tagged [s]
  (su/unless (empty? s)
    (str (su/slug s) "#" (crc32 s))))
