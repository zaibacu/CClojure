;; java.io.File, temporary files, system properties
(ns files
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defprotocol Kind (kind [x]))
(extend-protocol Kind
  File (kind [_] :file)
  java.io.InputStream (kind [_] :in)
  java.io.Reader (kind [_] :reader)
  java.io.Writer (kind [_] :writer)
  Object (kind [_] :object))

(defmacro show [& forms]
  `(do ~@(for [f forms] `(println '~f "=>" (try (pr-str ~f) (catch Exception e# (str (.getName (class e#)) ": " (ex-message e#))))))))

(defn text [x] (if (instance? File x) (str "<" x ">") x))

(defn -main [& _]
  (doseq [p ["a/b/c.txt" "/a/b" "/a" "/" "" "a" "a//b/" "./a/../b" "/a/./b/../../c" ".." "/.." "a/.."]]
    (let [f (File. p) cwd (System/getProperty "user.dir") rel #(str/replace (str %) cwd "CWD")]
      (println (pr-str p) (.getPath f) (pr-str (.getName f)) (pr-str (.getParent f)) (pr-str (text (.getParentFile f))) (.isAbsolute f)
               (rel (.getAbsolutePath f)) (rel (.getAbsoluteFile f)))))
  (let [dir (.toFile (Files/createTempDirectory "cclj-test" (make-array FileAttribute 0)))
        root (.getCanonicalPath dir)
        at (fn [& ps] (apply io/file dir ps))
        rel #(str/replace (str %) root "DIR")
        f (at "x" "y" "file.txt")]
    (show (.isDirectory dir) (.isFile dir) (.exists f) (.isFile f) (.length f) (.lastModified f) (.delete f) (.list f) (.listFiles f))
    (show (.mkdir (at "x" "y")) (.mkdirs (at "x" "y")) (.mkdirs (at "x" "y")) (.createNewFile f) (.createNewFile f) (.isFile f))
    (spit f "héllo")
    (show (.length f) (count (seq (Files/readAllBytes (.toPath f)))) (< 1600000000000 (.lastModified f)) (.canRead f) (.canWrite f) (.canExecute f) (.length (slurp f)))
    (show (sort (seq (.list (at "x")))) (map (memfn getName) (.listFiles (at "x"))) (alength (.listFiles (at "x" "y"))) (seq (.list (doto (at "empty") .mkdir))))
    (show (.delete (at "x")) (.renameTo f (at "moved")) (.exists f) (slurp (at "moved")) (.renameTo f (at "again")))
    (println (map #(rel (.getCanonicalPath %)) [(at "x" ".." "moved") (at "nope" "more" ".." "z") (at "x" "y" ".." "nope" "." "..") (File. (str root "/./x//y"))]))
    (show (io/make-parents (at "p" "q" "r.txt")) (.isDirectory (at "p" "q")) (io/make-parents (at "p" "q" "r.txt")) (.exists (at "p" "q" "r.txt")))
    (show (io/delete-file (at "moved")) (io/delete-file (at "moved") true))
    (println (try (io/delete-file (at "moved")) (catch java.io.IOException e (str/replace (ex-message e) (str dir) "D"))))
    (let [t (File/createTempFile "abc" ".x" dir) u (File/createTempFile "abc" nil) v (java.io.File/createTempFile "abc" "")]
      (println (boolean (re-matches #"abc\d+\.x" (.getName t))) (= (str dir) (.getParent t)) (.length t)
               (str/ends-with? (str u) ".tmp") (= (.getParentFile u) (File. (System/getProperty "java.io.tmpdir"))) (.exists v))
      (.deleteOnExit u)
      (.delete v))
    (show (File/createTempFile "ab" ".x"))
    (println (sort (map rel (map #(.getCanonicalPath %) (remove #(re-find #"abc" (.getName %)) (file-seq dir))))))
    (doseq [x (reverse (file-seq dir))] (.delete x))
    (show (.exists dir)))
  (println (map vec [(make-array String 2) (make-array Long/TYPE 2) (make-array Boolean/TYPE 1) (make-array Double/TYPE 1)])
           (let [a (make-array Integer/TYPE 2 3)] (aset (aget a 1) 2 (int 5)) (mapv vec a)))
  (let [xs [(File. "a") (io/input-stream (.getBytes "x")) (java.io.ByteArrayInputStream. (.getBytes "x")) (java.io.StringReader. "x")
            (io/reader (.getBytes "x")) (java.io.StringWriter.) (java.io.ByteArrayOutputStream.) *out* "s"]]
    (println (map kind xs))
    (println (mapv (fn [x] [(instance? File x) (instance? java.io.InputStream x) (instance? java.io.Reader x) (instance? java.io.Writer x)
                            (instance? java.io.OutputStream x) (instance? java.io.Closeable x) (instance? java.io.StringWriter x)]) xs))
    (println (class (File. "a")) (= File (class (File. "a"))) (compare (File. "a") (File. "c")) (map str (sort [(File. "b") (File. "a")]))))
  (show File/separator File/pathSeparator (System/getProperty "file.separator") (System/getProperty "line.separator") (System/getProperty "no.such") (System/getProperty "no.such" "d")
        (System/getProperty ""))
  (doseq [p ["user.home" "user.name" "os.name" "os.arch" "java.io.tmpdir" "user.dir"]] (println p (string? (System/getProperty p)))))
