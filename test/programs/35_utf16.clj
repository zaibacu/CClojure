;; surrogate pairs, and the charsets
(ns utf16
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.io ByteArrayInputStream ByteArrayOutputStream OutputStreamWriter StringWriter]))

(def hi (char 0xD83D))
(def lo (char 0xDE00))

(defn hex [bs] (str/join " " (map #(format "%02x" (bit-and % 0xff)) bs)))
(defn units [s] (hex (.getBytes s "UTF-16BE")))
(defn bytes-of [& xs] (byte-array (map unchecked-byte xs)))

(defn -main [& _]
  ;; two halves are one character, however they meet
  (println (str hi lo) (= "😀" (str hi lo)) (apply str [\a hi lo \b]) (str "x" hi (str lo "y")) (str/join [hi lo hi lo]))
  (println (= (hash "a😀") (hash (str \a hi lo))) (get {"😀" 1} (str hi lo)) (keyword (str hi lo)) (format "%s%s" hi lo))
  (let [sb (StringBuilder.)]
    (doseq [c [\a hi lo hi lo \b]] (.append sb c))
    (.append sb (str "z" hi)) (.append sb (str lo "w"))
    (println (str sb) (= "a😀😀bz😀w" (str sb))))
  (let [w (StringWriter.)]
    (doseq [c [hi lo]] (.write w (str c)))
    (println (str w)))
  (println (with-out-str (print hi) (print lo)))
  (println "😀" (pr-str (str hi lo)))
  (let [xs ["" "a" "c" "abc" "abd" "ab" "é" "日本" "日" "\uFFFD" "😀" "😁" "😀a" "🀀" "z\u0000"]]
    (doseq [x xs] (println (pr-str x) (mapv #(compare x %) xs)))
    (println (sort xs) (compare :a/b :a/d) (compare 'b 'a/b) (compare \a \d) (compare \z \a)))
  ;; halves alone, out of order
  (doseq [s [(str hi) (str lo) (str lo hi) (str hi hi lo lo) (str \a hi \b) "한국어 é€😀"]]
    (println (hex (.getBytes s "UTF-8")) "|" (hex (.getBytes s "ISO-8859-1")) "|" (hex (.getBytes s "US-ASCII")) "|" (units s) "|"
             (hex (.getBytes s "UTF-16LE")) "|" (hex (.getBytes s "UTF-16"))))
  (println (hex (.getBytes "" "UTF-16")) (hex (.getBytes "hi" "utf-16")))
  ;; decoding
  (doseq [cs ["UTF-16" "UTF-16BE" "UTF-16LE" "utf-16le"]
          bs [[] [0 104 0 105] [104 0 105 0] [0xFE 0xFF 0 104] [0xFF 0xFE 104 0] [0xD8 0x3D 0xDE 0x00] [0x3D 0xD8 0x00 0xDE]
              [0] [0 104 0] [0xD8 0x3D] [0xD8 0x3D 0xDE] [0xD8 0x3D 0 104 0 105] [0xDE 0 0 104] [0 104 0xFE 0xFF 0 105] [0 104 0xFF 0xFE 0 105]
              [0xFF 0xFE] [0x3D 0xD8 104 0 105 0] [0xAC 0x00 0x20 0xAC]]]
    (println cs bs (units (String. (apply bytes-of bs) cs))))
  ;; files and streams
  (let [f (io/file "/tmp" (str "cclj-utf16-" (System/nanoTime) ".txt")) text "line é\nsecond 😀\r\nthird €"]
    (doseq [cs ["UTF-16" "UTF-16LE" "UTF-8" "ISO-8859-1"]]
      (spit f text :encoding cs)
      (println cs (.length f) (= text (slurp f :encoding cs))
               (with-open [r (io/reader f :encoding cs)] (mapv units (line-seq r))))
      (spit f "+" :encoding cs :append true)
      (println (hex (take-last 4 (with-open [in (io/input-stream f)] (.readAllBytes in))))))
    (io/delete-file f))
  (doseq [cs ["UTF-8" "UTF-16" "UTF-16LE" "US-ASCII"]
          parts [[hi lo] ["a" hi lo "b" hi] [hi \x] [lo hi]]]
    (let [out (ByteArrayOutputStream.)]
      (with-open [w (OutputStreamWriter. out cs)] (doseq [p parts] (.write w (str p))))
      (println cs (hex (.toByteArray out))))))
