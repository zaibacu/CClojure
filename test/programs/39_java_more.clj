;; Base64, UUIDs, java.util's maps, java.nio.file.Files, RandomAccessFile,
;; resources, programs, throwables as data
(ns java-more
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str])
  (:import [java.io File RandomAccessFile]
           [java.nio.file CopyOption Files OpenOption StandardCopyOption StandardOpenOption]
           [java.util Base64 HashMap UUID]
           [java.util.concurrent ConcurrentHashMap ConcurrentSkipListMap]))

(defmacro show [& forms]
  `(do ~@(for [f forms] `(println '~f "=>" (try (pr-str ~f) (catch Exception e# (str (.getName (class e#)) ": " (ex-message e#))))))))

(defn -main [& _]
  ;; Base64
  (let [e (Base64/getEncoder) u (java.util.Base64/getUrlEncoder) d (Base64/getDecoder)]
    (doseq [bs [[] [0] [-1 -2] [1 2 3] [-5 -17 -66 127]]]
      (let [b (byte-array bs)]
        (println bs (.encodeToString e b) (.encodeToString u b) (.encodeToString (.withoutPadding e) b) (vec (.encode e b))
                 (vec (.decode d (.encodeToString e b))) (vec (.decode d (.encode e b))) (vec (.decode (Base64/getUrlDecoder) (.encodeToString (.withoutPadding u) b))))))
    (doseq [s ["a" "ab" "abc" "ab=" "ab==" "abc=" "abcd=" "a===" "ab?d" "abéd" "abé" "=" "====" "-_-_" "abcde" "abc=x" "ab==x"]]
      (println s (try (vec (.decode d s)) (catch IllegalArgumentException e (ex-message e))))))
  ;; UUIDs
  (let [u (UUID/fromString "f81d4fae-7dec-11d0-a765-00a0c91e6bf6")]
    (show (.version u) (.variant u) (.version (random-uuid)) (.variant (random-uuid)) (.variant (UUID. 0 0)) (.variant (UUID. 0 -1)) (.variant (UUID. 0 0x4000000000000000))))
  ;; maps
  (doseq [m [(HashMap.) (ConcurrentHashMap.) (ConcurrentSkipListMap.) (HashMap. {:z 0}) (java.util.HashMap. 16)]]
    (println (.put m :a 1) (.put m :a 2) (.putIfAbsent m :a 3) (.putIfAbsent m :b 4) (.get m :a) (get m :b) (:b m) (get m :q :no) (.getOrDefault m :q 5)
             (.size m) (count m) (sort (.keySet m)) (sort (.values m)) (.containsKey m :a) (.containsKey m :c) (.isEmpty m) (into (sorted-map) m) (sort (map key m))
             (.remove m :a) (.remove m :a) (.size m) (.clear m) (count m) (seq m) (.isEmpty m)))
  (let [m (ConcurrentSkipListMap.)]
    (doseq [i [5 3 9 1]] (.put m i (str i)))
    (println (vec (.values m)) (vec (.keySet m)) (str m) (instance? ConcurrentSkipListMap m) (instance? HashMap m)))
  (let [m (ConcurrentHashMap.)]
    (run! deref (mapv #(future (dotimes [j 100] (.put m [% j] j))) (range 8)))
    (println (.size m)))
  ;; files
  (let [f (File/createTempFile "cclj39" ".bin") g (File. (str f ".copy")) no (into-array CopyOption [])]
    (Files/write (.toPath f) (.getBytes "hello") (make-array OpenOption 0))
    (Files/copy (.toPath f) (.toPath g) no)
    (println (slurp g) (try (Files/copy (.toPath f) (.toPath g) no) (catch java.nio.file.FileAlreadyExistsException e (= (ex-message e) (str g)))))
    (Files/write (.toPath f) (.getBytes " there") (into-array OpenOption [StandardOpenOption/APPEND]))
    (Files/copy (.toPath f) (.toPath g) (into-array CopyOption [StandardCopyOption/REPLACE_EXISTING]))
    (println (slurp g))
    (with-open [r (RandomAccessFile. g "rw")]
      (.seek r 4)
      (.write r (int \0))
      (println (.getFilePointer r) (.read r) (.length r))
      (.setLength r 7)
      (println (.getFilePointer r) (.length r))
      (.setLength r 5)
      (println (.getFilePointer r) (.length r) (.read r))
      (.write r (.getBytes "!!")))
    (println (slurp g))
    (with-open [r (RandomAccessFile. (str g) "r")] (println (.read r) (try (.write r 1) (catch java.io.IOException _ :read-only))))
    (show (RandomAccessFile. "/no/such/file" "r") (RandomAccessFile. "/tmp" "x"))
    (.delete f) (.delete g))
  ;; programs
  (show (sh/sh "echo" "hi") (sh/sh "cat" :in "héllo\n") (:exit (sh/sh "sh" "-c" "echo oops >&2; exit 3")) (:err (sh/sh "sh" "-c" "echo oops >&2"))
        (:out (sh/sh "sh" "-c" "echo $A-$B" :env {"A" "1" :B 2})) (str/trim (:out (sh/sh "pwd" :dir "/"))) (vec (:out (sh/sh "printf" "a" :out-enc :bytes)))
        (count (:out (sh/sh "cat" :in (apply str (repeat 300000 "x"))))) (:exit (sh/sh "true" :in (apply str (repeat 300000 "x")))))
  (println (try (sh/sh "no-such-program-39") (catch java.io.IOException e (ex-message e))))
  (println (try (sh/sh "ls" :dir "/no/such") (catch java.io.IOException e (str/replace (ex-message e) #" \(in" " (in"))))
  (show (io/resource "no/such/resource"))
  ;; throwables
  (let [e (ex-info "outer" {:a 1} (IllegalArgumentException. "inner"))]
    (println (mapv #(dissoc % :at) (:via (Throwable->map e))) (:cause (Throwable->map e)) (:data (Throwable->map (ex-info "x" {:b 2}))) (contains? (Throwable->map e) :data)))
  (show (read-string "{:a [1 2.5 \"x\"] :b #{c}} more") (read-string "") (vec (into-array Long/TYPE [1 2])))
  (shutdown-agents))
