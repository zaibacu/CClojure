(ns cclojure.deps
  "Dependencies of a program, as its deps.edn declares them.

  The Clojure CLI resolves deps.edn (local directories and jars, git repos,
  Maven artifacts) into a classpath; its basis file tells which entries are
  the project's own :paths and which belong to libraries. Project paths are
  program source roots. Library entries are source roots too, but each
  library is compiled once and its objects are cached under a key computed
  from its content and its dependencies' keys (see cclojure.compiler).

  A source root is {:dir File} or, for a jar, {:jar File}; :lib names the
  library it belongs to (nil for program sources). A jar is extracted into
  the cache the first time a namespace is found in it."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str])
  (:import [java.security MessageDigest]
           [java.util.zip ZipFile]))

(defn sha1
  "First 16 hex digits of the SHA-1 of `s` (a string or byte array)."
  [s]
  (let [bytes (if (string? s) (.getBytes ^String s "UTF-8") s)
        d (.digest (MessageDigest/getInstance "SHA-1") bytes)]
    (apply str (map #(format "%02x" (bit-and % 0xff)) (take 8 d)))))

(defn cache-root
  "Where compiled runtimes, libraries and extracted jars are kept."
  []
  (or (System/getenv "CCLJ_CACHE")
      (str (System/getProperty "user.home") "/.cache/cclojure")))

(defn- error [msg]
  (throw (ex-info msg {:cclojure/error true})))

;; ------------------------------------------------------------- resolving

(defn- basis-file
  "Runs the Clojure CLI in the directory of `deps-file`; returns the basis
  file it wrote (it is cached by the CLI between runs)."
  [^java.io.File deps-file aliases]
  (let [dir (.getParentFile (.getCanonicalFile deps-file))
        args (concat ["clojure" "-Spath" "-Sverbose"]
                     (when (seq aliases) [(str "-A" (str/join aliases))])
                     [:dir (str dir)])
        {:keys [exit out err]} (try (apply sh/sh args)
                                    (catch java.io.IOException _
                                      (error "Resolving deps.edn needs the Clojure CLI (clojure) on PATH")))]
    (when-not (zero? exit)
      ;; stdout holds -Sverbose's settings; the error is on stderr
      (error (str "Resolving " deps-file " failed:\n"
                  (str/trim (str/replace (if (str/blank? err) out err) #"(?m)^Refreshing classpath\n" "")))))
    (let [cp-file (some #(second (re-matches #"cp_file\s*=\s*(.+)" %)) (str/split-lines out))
          basis (when cp-file (io/file dir (str/replace cp-file #"\.cp$" ".basis")))]
      (when-not (and basis (.isFile basis))
        (error (str "Could not find the basis the Clojure CLI wrote for " deps-file)))
      basis)))

(def ^:private skipped-libs
  "Libraries whose namespaces the compiler provides itself."
  '#{org.clojure/clojure org.clojure/spec.alpha org.clojure/core.specs.alpha})

(defn- content-key
  "Identifies the content of one classpath entry: a jar by its path, size and
  modification time (released jars don't change), a git checkout by its path
  (which includes the commit), a directory by everything in it."
  [^java.io.File f]
  (cond
    (.isFile f) (sha1 (str (.getCanonicalPath f) " " (.length f) " " (.lastModified f)))
    (str/includes? (.getCanonicalPath f) "/.gitlibs/") (sha1 (.getCanonicalPath f))
    :else (let [files (->> (file-seq f)
                           (filter #(.isFile ^java.io.File %))
                           (remove #(str/includes? (.getPath ^java.io.File %) "/."))
                           (sort-by #(.getPath ^java.io.File %)))
                out (java.io.ByteArrayOutputStream.)]
            (doseq [^java.io.File x files]
              (.write out (.getBytes (str (.getPath x) "\n") "UTF-8"))
              (io/copy x out))
            (sha1 (.toByteArray out)))))

(defn- lib-keys
  "{lib-name key}: a key changes when the library or any library it depends
  on changes."
  [libs]
  (let [;; the basis records only the shortest path to each library, so a
        ;; library's own deps.edn is the better source when it has one
        declared (fn [lib]
                   (when-let [r (get-in libs [lib :deps/root])]
                     (let [f (io/file r "deps.edn")]
                       (when (.isFile f)
                         (keys (:deps (edn/read-string (slurp f))))))))
        deps-of (fn [lib] (distinct
                           (concat (filter libs (declared lib))
                                   (for [[l info] libs
                                         :when (some #(= lib (peek %)) (:parents info))]
                                     l))))
        memo (atom {})]
    (letfn [(key-of [lib seen]
              (or (@memo lib)
                  (let [info (libs lib)
                        ;; the whole checkout or directory of a local or git
                        ;; library (its C files may sit outside :paths)
                        own (map #(content-key (io/file %))
                                 (if-let [r (:deps/root info)] [r] (:paths info)))
                        deps (sort (for [d (deps-of lib) :when (not (seen d))]
                                     (key-of d (conj seen d))))
                        k (sha1 (str lib "\n" (str/join "\n" own) "\n" (str/join "\n" deps)))]
                    (swap! memo assoc lib k)
                    k)))]
      (into {} (for [lib (keys libs)] [lib (key-of lib #{lib})])))))

(defn resolve-deps
  "Source roots of the project whose deps.edn is `deps-file`, with `aliases`
  (keywords) applied: the project's :paths first, then libraries'.
  Returns [{:dir File | :jar File, :lib {:name sym :key str} | nil}]."
  [deps-file aliases]
  (let [deps-file (io/file deps-file)
        _ (when-not (.isFile deps-file) (error (str "No such deps file: " deps-file)))
        dir (.getParentFile (.getCanonicalFile deps-file))
        basis (edn/read-string (slurp (basis-file deps-file aliases)))
        libs (apply dissoc (:libs basis) skipped-libs)
        keys (lib-keys libs)
        root (fn [path lib]
               (let [f (io/file path)
                     f (if (.isAbsolute f) f (io/file dir path))]
                 (when (.exists f)
                   (cond-> (if (.isFile f) {:jar f} {:dir f})
                     lib (assoc :lib {:name lib :key (keys lib)})))))
        entries (:classpath basis)
        order (:classpath-roots basis)]
    (vec (keep identity
               (concat
                (for [p order :let [e (get entries p)] :when (:path-key e)] (root p nil))
                (for [p order
                      :let [lib (:lib-name (get entries p))]
                      :when (and lib (contains? libs lib))]
                  (root p lib)))))))

(defn default-deps-file
  "deps.edn in the working directory, as the Clojure CLI uses, if any."
  []
  (let [f (io/file "deps.edn")]
    (when (.isFile f) f)))

;; ------------------------------------------------------------------ jars

(defn- extract-jar
  "Directory holding the contents of `jar`, extracted into the cache once."
  [^java.io.File jar]
  (let [dir (io/file (cache-root) "jars" (str (str/replace (.getName jar) #"\.jar$" "")
                                              "-" (content-key jar)))]
    (when-not (.isDirectory dir)
      (let [tmp (io/file (str dir ".tmp" (System/nanoTime)))]
        (with-open [z (ZipFile. jar)]
          (doseq [e (enumeration-seq (.entries z))
                  :when (not (.isDirectory ^java.util.zip.ZipEntry e))
                  :let [f (io/file tmp (.getName ^java.util.zip.ZipEntry e))]
                  :when (.startsWith (.getCanonicalPath f) (.getCanonicalPath tmp))]
            (.mkdirs (.getParentFile f))
            (with-open [in (.getInputStream z e)] (io/copy in f))))
        (when-not (.renameTo tmp dir)
          (doseq [x (reverse (file-seq tmp))] (io/delete-file x true)))))
    dir))

(defn find-in-root
  "File for relative path `rel` (e.g. app/util.clj) in source root `root`, or
  nil. A jar is extracted when it holds the file."
  [{:keys [dir jar]} rel]
  (cond
    dir (let [f (io/file dir rel)] (when (.isFile f) f))
    jar (when (with-open [z (ZipFile. ^java.io.File jar)] (.getEntry z rel))
          (io/file (extract-jar jar) rel))))

;; ------------------------------------------------------------- resources

(defn- resource?
  "Whether the file at `path` of a source root is for the program to read,
  not for a compiler or a JVM."
  [path]
  (not (or (re-find #"\.(clj|cljc|cljs|cljr|java|class|c|h|cc|cpp|hpp|a|so|dylib|jnilib|dll)$" path)
           (re-find #"^(META-INF|cclojure)/" path)
           (re-find #"(^|/)\." path)
           (= path "module-info.class"))))

(defn- root-files
  "The paths of the resources in a source root, relative to it."
  [{:keys [^java.io.File dir jar]}]
  (filter resource?
          (if dir
            (let [base (.toPath dir)]
              (for [^java.io.File f (file-seq dir) :when (.isFile f)] (str (.relativize base (.toPath f)))))
            (with-open [z (ZipFile. ^java.io.File jar)]
              (mapv #(.getName ^java.util.zip.ZipEntry %)
                    (remove #(.isDirectory ^java.util.zip.ZipEntry %) (enumeration-seq (.entries z))))))))

(defn resource-dirs
  "The directories among the source roots that have resources, jars extracted."
  [roots]
  (vec (for [{:keys [dir jar] :as r} roots :when (seq (root-files r))] (or dir (extract-jar jar)))))

(defn copy-resources!
  "Copies the resources of the source roots into directory `to`; of those of
  one name, the first root's."
  [roots to]
  (doseq [{:keys [dir jar] :as r} (reverse roots)
          path (root-files r)
          :let [from (io/file (or dir (extract-jar jar)) path)
                f (io/file to path)]]
    (io/make-parents f)
    (io/copy from f)))
