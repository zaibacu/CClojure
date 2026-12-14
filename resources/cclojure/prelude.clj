;; prelude.clj - the part of clojure.core implemented in Clojure itself.
;;
;; Compiled together with every program; definitions the program never
;; reaches are dropped. Functions implemented in C are listed in
;; cclojure.prims. Definitions are processed in order, so a function must be
;; defined (or declared) before it is used.

(defn identity [x] x)
(defn constantly [x] (fn [& _] x))
(defn boolean [x] (if x true false))

(defn reduce
  ([f coll] (reduce2* f coll))
  ([f init coll] (reduce3* f init coll)))

(defn list*
  ([args] (seq args))
  ([a args] (cons a args))
  ([a b args] (cons a (cons b args)))
  ([a b c args] (cons a (cons b (cons c args))))
  ([a b c d & more]
   (cons a (cons b (cons c (cons d (let [s (seq more)]
                                     (loop [acc (list) s s]
                                       (if (next s)
                                         (recur (conj acc (first s)) (next s))
                                         (reduce (fn [r x] (cons x r)) (seq (first s)) acc))))))))))

(defn complement [f]
  (fn
    ([] (not (f)))
    ([x] (not (f x)))
    ([x y] (not (f x y)))
    ([x y & zs] (not (apply f x y zs)))))

(defn comp
  ([] identity)
  ([f] f)
  ([f g]
   (fn
     ([] (f (g)))
     ([x] (f (g x)))
     ([x y] (f (g x y)))
     ([x y & z] (f (apply g x y z)))))
  ([f g & fs] (reduce comp (list* f g fs))))

(defn concat
  ([] (lazy-seq nil))
  ([x] (lazy-seq x))
  ([x y]
   (lazy-seq
    (let [s (seq x)]
      (if s
        (cons (first s) (concat (rest s) y))
        y))))
  ([x y & zs]
   (let [cat (fn cat [xys zs]
               (lazy-seq
                (let [xys (seq xys)]
                  (if xys
                    (cons (first xys) (cat (rest xys) zs))
                    (when zs (cat (first zs) (next zs)))))))]
     (cat (concat x y) zs))))

(defn partial
  ([f] f)
  ([f a] (fn [& args] (apply f a args)))
  ([f a b] (fn [& args] (apply f a b args)))
  ([f a b c] (fn [& args] (apply f a b c args)))
  ([f a b c & more] (fn [& args] (apply f a b c (concat more args)))))

(defn every? [pred coll]
  (loop [s (seq coll)]
    (cond (nil? s) true
          (pred (first s)) (recur (next s))
          :else false)))

(defn not-every? [pred coll] (not (every? pred coll)))

(defn some [pred coll]
  (loop [s (seq coll)]
    (when s
      (or (pred (first s)) (recur (next s))))))

(defn not-any? [pred coll] (not (some pred coll)))

;; --------------------------------------------------------------- transducers

(defn completing
  ([f] (completing f identity))
  ([f cf] (fn ([] (f)) ([x] (cf x)) ([x y] (f x y)))))

(defn transduce
  ([xform f coll] (transduce xform f (f) coll))
  ([xform f init coll]
   (let [rf (xform f)
         ret (reduce rf init coll)]
     (rf ret))))

(defn into
  ([] [])
  ([to] to)
  ([to from] (reduce conj to from))
  ([to xform from] (transduce xform conj to from)))

(defn sequence
  ([coll] (or (seq coll) (list)))
  ([xform coll] (or (seq (into [] xform coll)) (list))))

(defn cat [rf]
  (fn
    ([] (rf))
    ([result] (rf result))
    ([result input] (reduce rf result input))))

;; ---------------------------------------------------------------- sequences

(defn map
  ([f]
   (fn [rf]
     (fn
       ([] (rf))
       ([result] (rf result))
       ([result input] (rf result (f input)))
       ([result input & inputs] (rf result (apply f input inputs))))))
  ([f coll]
   (lazy-seq
    (let [s (seq coll)]
      (when s
        (cons (f (first s)) (map f (rest s)))))))
  ([f c1 c2]
   (lazy-seq
    (let [s1 (seq c1) s2 (seq c2)]
      (when (and s1 s2)
        (cons (f (first s1) (first s2))
              (map f (rest s1) (rest s2)))))))
  ([f c1 c2 c3]
   (lazy-seq
    (let [s1 (seq c1) s2 (seq c2) s3 (seq c3)]
      (when (and s1 s2 s3)
        (cons (f (first s1) (first s2) (first s3))
              (map f (rest s1) (rest s2) (rest s3)))))))
  ([f c1 c2 c3 & colls]
   (let [step (fn step [cs]
                (lazy-seq
                 (let [ss (map seq cs)]
                   (when (every? identity ss)
                     (cons (map first ss) (step (map rest ss)))))))]
     (map (fn [args] (apply f args)) (step (list* c1 c2 c3 colls))))))

(defn mapv
  ([f coll] (reduce (fn [v x] (conj v (f x))) [] coll))
  ([f c1 c2] (into [] (map f c1 c2)))
  ([f c1 c2 c3] (into [] (map f c1 c2 c3)))
  ([f c1 c2 c3 & colls] (into [] (apply map f c1 c2 c3 colls))))

(defn filter
  ([pred]
   (fn [rf]
     (fn
       ([] (rf))
       ([result] (rf result))
       ([result input] (if (pred input) (rf result input) result)))))
  ([pred coll]
   (lazy-seq
    (loop [s (seq coll)]
      (when s
        (let [x (first s)]
          (if (pred x)
            (cons x (filter pred (rest s)))
            (recur (next s)))))))))

(defn filterv [pred coll]
  (reduce (fn [v x] (if (pred x) (conj v x) v)) [] coll))

(defn remove
  ([pred] (filter (complement pred)))
  ([pred coll] (filter (complement pred) coll)))

(defn keep
  ([f]
   (fn [rf]
     (fn
       ([] (rf))
       ([result] (rf result))
       ([result input]
        (let [v (f input)]
          (if (nil? v) result (rf result v)))))))
  ([f coll]
   (lazy-seq
    (loop [s (seq coll)]
      (when s
        (let [v (f (first s))]
          (if (nil? v)
            (recur (next s))
            (cons v (keep f (rest s))))))))))

(defn map-indexed
  ([f]
   (fn [rf]
     (let [i (volatile! -1)]
       (fn
         ([] (rf))
         ([result] (rf result))
         ([result input] (rf result (f (vreset! i (inc @i)) input)))))))
  ([f coll]
   (let [step (fn step [i s]
                (lazy-seq
                 (let [s (seq s)]
                   (when s
                     (cons (f i (first s)) (step (inc i) (rest s)))))))]
     (step 0 coll))))

(defn keep-indexed [f coll]
  (let [step (fn step [i s]
               (lazy-seq
                (loop [i i s (seq s)]
                  (when s
                    (let [v (f i (first s))]
                      (if (nil? v)
                        (recur (inc i) (next s))
                        (cons v (step (inc i) (rest s)))))))))]
    (step 0 coll)))

(defn- lazy-cat-seqs [colls]
  (lazy-seq
   (let [s (seq colls)]
     (when s
       (concat (first s) (lazy-cat-seqs (rest s)))))))

(defn mapcat
  ([f] (comp (map f) cat))
  ([f coll] (lazy-cat-seqs (map f coll)))
  ([f c1 c2] (lazy-cat-seqs (map f c1 c2)))
  ([f c1 c2 & colls] (lazy-cat-seqs (apply map f c1 c2 colls))))

(defn take
  ([n]
   (fn [rf]
     (let [nv (volatile! n)]
       (fn
         ([] (rf))
         ([result] (rf result))
         ([result input]
          (let [n @nv
                nn (vreset! nv (dec n))
                result (if (pos? n) (rf result input) result)]
            (if (not (pos? nn))
              (ensure-reduced result)
              result)))))))
  ([n coll]
   (lazy-seq
    (when (pos? n)
      (let [s (seq coll)]
        (when s
          (cons (first s) (take (dec n) (rest s)))))))))

(defn take-while
  ([pred]
   (fn [rf]
     (fn
       ([] (rf))
       ([result] (rf result))
       ([result input] (if (pred input) (rf result input) (reduced result))))))
  ([pred coll]
   (lazy-seq
    (let [s (seq coll)]
      (when (and s (pred (first s)))
        (cons (first s) (take-while pred (rest s))))))))

(defn drop
  ([n]
   (fn [rf]
     (let [nv (volatile! n)]
       (fn
         ([] (rf))
         ([result] (rf result))
         ([result input]
          (let [n @nv]
            (vreset! nv (dec n))
            (if (pos? n) result (rf result input))))))))
  ([n coll]
   (lazy-seq
    (loop [n n s (seq coll)]
      (if (and (pos? n) s)
        (recur (dec n) (next s))
        s)))))

(defn drop-while
  ([pred]
   (fn [rf]
     (let [dv (volatile! true)]
       (fn
         ([] (rf))
         ([result] (rf result))
         ([result input]
          (if (and @dv (pred input))
            result
            (do (vreset! dv nil) (rf result input))))))))
  ([pred coll]
   (lazy-seq
    (loop [s (seq coll)]
      (if (and s (pred (first s)))
        (recur (next s))
        s)))))

(defn nthnext [coll n]
  (loop [n n xs (seq coll)]
    (if (and xs (pos? n))
      (recur (dec n) (next xs))
      xs)))

(defn nthrest [coll n]
  (loop [n n xs coll]
    (if (and (pos? n) (seq xs))
      (recur (dec n) (rest xs))
      xs)))

(defn last [s]
  (loop [s (seq s)]
    (if (next s) (recur (next s)) (first s))))

(defn butlast [s]
  (loop [ret [] s (seq s)]
    (if (next s)
      (recur (conj ret (first s)) (next s))
      (seq ret))))

(defn drop-last
  ([coll] (drop-last 1 coll))
  ([n coll] (map (fn [x _] x) coll (drop n coll))))

(defn take-last [n coll]
  (loop [s (seq coll) lead (seq (drop n coll))]
    (if lead
      (recur (next s) (next lead))
      s)))

(defn take-nth [n coll]
  (lazy-seq
   (let [s (seq coll)]
     (when s
       (cons (first s) (take-nth n (drop n s)))))))

(defn split-at [n coll] [(take n coll) (drop n coll)])
(defn split-with [pred coll] [(take-while pred coll) (drop-while pred coll)])

(defn iterate [f x]
  (lazy-seq (cons x (iterate f (f x)))))

(defn repeat
  ([x] (lazy-seq (cons x (repeat x))))
  ([n x] (take n (repeat x))))

(defn repeatedly
  ([f] (lazy-seq (cons (f) (repeatedly f))))
  ([n f] (take n (repeatedly f))))

(defn cycle [coll]
  (lazy-seq
   (when (seq coll)
     (concat coll (cycle coll)))))

(defn range
  ([] (iterate inc 0))
  ([end] (range 0 end 1))
  ([start end] (range start end 1))
  ([start end step]
   (lazy-seq
    (when (if (pos? step) (< start end) (if (neg? step) (> start end) (not= start end)))
      (cons start (range (+ start step) end step))))))

(defn reverse [coll] (reduce conj (list) coll))

(defn doall
  ([coll] (loop [s (seq coll)] (when s (recur (next s)))) coll)
  ([n coll] (loop [n n s (seq coll)] (when (and s (pos? n)) (recur (dec n) (next s)))) coll))

(defn dorun
  ([coll] (loop [s (seq coll)] (when s (recur (next s)))) nil)
  ([n coll] (doall n coll) nil))

(defn run! [proc coll]
  (reduce (fn [_ x] (proc x) nil) nil coll)
  nil)

(defn interleave
  ([] (list))
  ([c1] (lazy-seq c1))
  ([c1 c2]
   (lazy-seq
    (let [s1 (seq c1) s2 (seq c2)]
      (when (and s1 s2)
        (cons (first s1) (cons (first s2) (interleave (rest s1) (rest s2))))))))
  ([c1 c2 & colls]
   (lazy-seq
    (let [ss (map seq (list* c1 c2 colls))]
      (when (every? identity ss)
        (concat (map first ss) (apply interleave (map rest ss))))))))

(defn interpose [sep coll]
  (drop 1 (interleave (repeat sep) coll)))

(defn partition
  ([n coll] (partition n n coll))
  ([n step coll]
   (lazy-seq
    (let [s (seq coll)]
      (when s
        (let [p (doall (take n s))]
          (when (= n (count p))
            (cons p (partition n step (nthrest s step)))))))))
  ([n step pad coll]
   (lazy-seq
    (let [s (seq coll)]
      (when s
        (let [p (doall (take n s))]
          (if (= n (count p))
            (cons p (partition n step pad (nthrest s step)))
            (list (take n (concat p pad))))))))))

(defn partition-all
  ([n coll] (partition-all n n coll))
  ([n step coll]
   (lazy-seq
    (let [s (seq coll)]
      (when s
        (let [seg (doall (take n s))]
          (cons seg (partition-all n step (nthrest s step)))))))))

(defn partition-by [f coll]
  (lazy-seq
   (let [s (seq coll)]
     (when s
       (let [fst (first s)
             fv (f fst)
             run (cons fst (take-while (fn [x] (= fv (f x))) (next s)))]
         (cons run (partition-by f (lazy-seq (drop (count run) s)))))))))

(defn distinct
  ([]
   (fn [rf]
     (let [seen (volatile! #{})]
       (fn
         ([] (rf))
         ([result] (rf result))
         ([result input]
          (if (contains? @seen input)
            result
            (do (vreset! seen (conj @seen input))
                (rf result input))))))))
  ([coll]
   (let [step (fn step [xs seen]
                (lazy-seq
                 (loop [s (seq xs)]
                   (when s
                     (let [f (first s)]
                       (if (contains? seen f)
                         (recur (next s))
                         (cons f (step (rest s) (conj seen f)))))))))]
     (step coll #{}))))

(defn distinct? [& xs] (= (count xs) (count (set xs))))

(defn dedupe
  ([]
   (fn [rf]
     (let [pv (volatile! ::none)]
       (fn
         ([] (rf))
         ([result] (rf result))
         ([result input]
          (let [prior @pv]
            (vreset! pv input)
            (if (= prior input) result (rf result input))))))))
  ([coll] (map first (partition-by identity coll))))

(defn tree-seq [branch? children root]
  (let [walk (fn walk [node]
               (lazy-seq
                (cons node
                      (when (branch? node)
                        (mapcat walk (children node))))))]
    (walk root)))

(defn flatten [x]
  (filter (complement sequential?) (rest (tree-seq sequential? seq x))))

(defn reductions
  ([f coll]
   (lazy-seq
    (let [s (seq coll)]
      (if s
        (reductions f (first s) (rest s))
        (list (f))))))
  ([f init coll]
   (if (reduced? init)
     (list @init)
     (cons init
           (lazy-seq
            (let [s (seq coll)]
              (when s
                (reductions f (f init (first s)) (rest s)))))))))

(defn rand-nth [coll] (nth coll (rand-int (count coll))))

;; ------------------------------------------------------------------- maps

(defn get-in
  ([m ks] (reduce get m ks))
  ([m ks not-found]
   (loop [m m ks (seq ks)]
     (if ks
       (let [m (get m (first ks) ::none)]
         (if (= m ::none) not-found (recur m (next ks))))
       m))))

(defn assoc-in [m [k & ks] v]
  (if ks
    (assoc m k (assoc-in (get m k) ks v))
    (assoc m k v)))

(defn update
  ([m k f] (assoc m k (f (get m k))))
  ([m k f x] (assoc m k (f (get m k) x)))
  ([m k f x y] (assoc m k (f (get m k) x y)))
  ([m k f x y & more] (assoc m k (apply f (get m k) x y more))))

(defn update-in [m ks f & args]
  (let [up (fn up [m ks]
             (let [k (first ks) ks (next ks)]
               (if ks
                 (assoc m k (up (get m k) ks))
                 (assoc m k (apply f (get m k) args)))))]
    (up m ks)))

(defn merge [& maps]
  (when (some identity maps)
    (reduce (fn [a b] (conj (or a {}) b)) maps)))

(defn merge-with [f & maps]
  (when (some identity maps)
    (let [merge-entry (fn [m e]
                        (let [k (key e) v (val e)]
                          (if (contains? m k)
                            (assoc m k (f (get m k) v))
                            (assoc m k v))))
          merge2 (fn [m1 m2] (reduce merge-entry (or m1 {}) (seq m2)))]
      (reduce merge2 maps))))

(defn select-keys [m ks]
  (loop [ret {} ks (seq ks)]
    (if ks
      (let [k (first ks)]
        (recur (if (contains? m k) (assoc ret k (get m k)) ret) (next ks)))
      ret)))

(defn zipmap [ks vs]
  (loop [m {} ks (seq ks) vs (seq vs)]
    (if (and ks vs)
      (recur (assoc m (first ks) (first vs)) (next ks) (next vs))
      m)))

(defn frequencies [coll]
  (reduce (fn [counts x] (assoc counts x (inc (get counts x 0)))) {} coll))

(defn group-by [f coll]
  (reduce (fn [ret x]
            (let [k (f x)]
              (assoc ret k (conj (get ret k []) x))))
          {} coll))

(defn update-vals [m f]
  (reduce-kv (fn [acc k v] (assoc acc k (f v))) {} m))

(defn update-keys [m f]
  (reduce-kv (fn [acc k v] (assoc acc (f k) v)) {} m))

(defn sort-by
  ([keyfn coll] (sort-by keyfn compare coll))
  ([keyfn comp coll]
   (sort (fn [x y]
           (let [r (comp (keyfn x) (keyfn y))]
             (if (boolean? r)
               (if r -1 (if (comp (keyfn y) (keyfn x)) 1 0))
               r)))
         coll)))

(defn max-key
  ([k x] x)
  ([k x y] (if (> (k x) (k y)) x y))
  ([k x y & more]
   (reduce (fn [a b] (if (>= (k b) (k a)) b a)) (max-key k x y) more)))

(defn min-key
  ([k x] x)
  ([k x y] (if (< (k x) (k y)) x y))
  ([k x y & more]
   (reduce (fn [a b] (if (<= (k b) (k a)) b a)) (min-key k x y) more)))

;; ------------------------------------------------------- higher order fns

(defn juxt [& fs]
  (fn [& args] (reduce (fn [v f] (conj v (apply f args))) [] fs)))

(defn fnil
  ([f x] (fn [a & args] (apply f (if (nil? a) x a) args)))
  ([f x y] (fn [a b & args] (apply f (if (nil? a) x a) (if (nil? b) y b) args)))
  ([f x y z] (fn [a b c & args] (apply f (if (nil? a) x a) (if (nil? b) y b) (if (nil? c) z c) args))))

(defn every-pred [& ps]
  (fn [& args] (every? (fn [p] (every? p args)) ps)))

(defn some-fn [& ps]
  (fn [& args] (some (fn [p] (some p args)) ps)))

(defn memoize [f]
  (let [mem (atom {})]
    (fn [& args]
      (let [e (find @mem args)]
        (if e
          (val e)
          (let [ret (apply f args)]
            (swap! mem assoc args ret)
            ret))))))

(defn trampoline
  ([f] (let [ret (f)] (if (fn? ret) (recur ret) ret)))
  ([f & args] (trampoline (fn [] (apply f args)))))

(defn printf [fmt & args] (print (apply format fmt args)))

;; ------------------------------------------------- metadata / transients

(defn meta [x] nil)
(defn with-meta [x m] x)
(defn vary-meta [x f & args] x)
(defn transient [coll] coll)
(defn persistent! [coll] coll)
(defn conj! ([coll] coll) ([coll x] (conj coll x)))
(defn assoc! [coll k v & kvs] (apply assoc coll k v kvs))
(defn dissoc! [coll & ks] (apply dissoc coll ks))
(defn disj! [coll & ks] (apply disj coll ks))
(defn pop! [coll] (pop coll))

;; ---------------------------------------------------------- multimethods

(def ^:private multi-tables (atom {}))

(defn make-multi [mname dispatch-fn default-val]
  (let [methods (atom {})
        f (fn [& args]
            (let [dv (apply dispatch-fn args)
                  ms @methods
                  m (or (get ms dv) (get ms default-val))]
              (if m
                (apply m args)
                (throw (IllegalArgumentException.
                        (str "No method in multimethod '" mname "' for dispatch value: " (pr-str dv)))))))]
    (swap! multi-tables assoc f methods)
    f))

(defn add-method [multi dispatch-val f]
  (swap! (get @multi-tables multi) assoc dispatch-val f)
  multi)

(defn methods [multi] @(get @multi-tables multi))

(defn remove-method [multi dispatch-val]
  (swap! (get @multi-tables multi) dissoc dispatch-val)
  multi)

;; ------------------------------------------------------------------ misc

(defn line-seq
  "The lines of a reader, read lazily."
  [rdr]
  (when-let [line (read-line* rdr)]
    (cons line (lazy-seq (line-seq rdr)))))

;; ------------------------------------------------------- clojure.java.io

(defn- file-normalize
  "java.io.File's normal form of a path: runs of / as one, no / at the end
  (but the root's)."
  [p]
  (let [s (clojure.string/replace p #"/+" "/")]
    (if (and (> (count s) 1) (clojure.string/ends-with? s "/")) (subs s 0 (dec (count s))) s)))

(defn- file-resolve [parent child]
  (cond (= "" child) parent
        (clojure.string/starts-with? child "/") (if (= parent "/") child (str parent child))
        (= parent "/") (str parent child)
        :else (str parent "/" child)))

(defn clojure.java.io/as-file [x]
  (cond (nil? x) nil
        (file?* x) x
        (string? x) (file* (file-normalize x))
        :else (throw (IllegalArgumentException. (str "Cannot coerce " (pr-str x) " to a file")))))

(defn file-of*
  "new File(parent, child): parent a string, a file or nil."
  [parent child]
  (let [c (file-normalize (str child))
        p (if (file?* parent) (file-path* parent) parent)]
    (file* (cond (nil? p) c
                 (= "" p) (file-resolve "/" c)
                 :else (file-resolve (file-normalize p) c)))))

(defn clojure.java.io/as-relative-path [x]
  (let [f (clojure.java.io/as-file x)]
    (if (clojure.string/starts-with? (file-path* f) "/")
      (throw (IllegalArgumentException. (str f " is not a relative path")))
      (file-path* f))))

(defn clojure.java.io/file
  ([x] (clojure.java.io/as-file x))
  ([parent child]
   (let [c (clojure.java.io/as-relative-path child)
         p (clojure.java.io/as-file parent)]
     (file* (cond (nil? p) c
                  (= "" (file-path* p)) (file-resolve "/" c)
                  :else (file-resolve (file-path* p) c)))))
  ([parent child & more]
   (reduce clojure.java.io/file (clojure.java.io/file parent child) more)))

(defn- io-opt [opts k] (get (apply hash-map opts) k))

(defn- cannot-open [x what]
  (throw (IllegalArgumentException. (str "Cannot open <" (pr-str x) "> as an " what "."))))

(defn clojure.java.io/input-stream [x & opts]
  (let [k (stream-kind* x)]
    (cond (= k :input-stream) (buffered-stream* x)
          k (cannot-open x "InputStream")
          (bytes? x) (bytes-input-stream* x 0 (alength x))
          (or (string? x) (file?* x)) (buffered-stream* (open-file* x 0))
          :else (cannot-open x "InputStream"))))

(defn clojure.java.io/output-stream [x & opts]
  (let [k (stream-kind* x)]
    (cond (= k :output-stream) (buffered-stream* x)
          k (cannot-open x "OutputStream")
          (or (string? x) (file?* x)) (buffered-stream* (open-file* x (if (io-opt opts :append) 2 1)))
          :else (cannot-open x "OutputStream"))))

(defn clojure.java.io/reader [x & opts]
  (if (= :reader (stream-kind* x))
    x
    (reader* (apply clojure.java.io/input-stream x opts) (io-opt opts :encoding))))

(defn clojure.java.io/writer [x & opts]
  (if (= :writer (stream-kind* x))
    x
    (writer* (apply clojure.java.io/output-stream x opts) (io-opt opts :encoding))))

(defn clojure.java.io/copy [in out & opts]
  (let [buf (byte-array 8192)
        in (if (stream-kind* in) in (clojure.java.io/input-stream in))]
    (if (= :writer (stream-kind* out))
      (write-str* out (slurp in))
      (loop []
        (let [n (read-bytes* in buf 0 8192)]
          (when (pos? n)
            (write-bytes* out buf 0 n)
            (recur)))))
    nil))

(defn string-split* [s re] (clojure.string/split s (re-pattern re)))

;; Java methods whose name more than one class has
(defn method-split*
  ([x s] (if (pattern?* x) (re-split* x s 0) (string-split* x s)))
  ([x s limit] (if (pattern?* x) (re-split* x s limit) (re-split* (re-pattern s) x limit))))
(defn method-matches*
  ([m] (matcher-matches* m))
  ([s re] (matcher-matches* (re-matcher (re-pattern re) s))))
(defn method-pattern* [x] (if (matcher?* x) (matcher-pattern* x) (str x)))
(defn method-replace-all* [s re repl] (re-replace-all* (re-pattern re) s repl))
(defn method-replace-first* [s re repl] (re-replace-first* (re-pattern re) s repl))
(defn method-start*
  ([x] (if (matcher?* x) (matcher-start* x) (thread-start* x)))
  ([m g] (matcher-start* m g)))
(defn method-reset*
  ([m] (matcher-reset* m))
  ([x v] (if (matcher?* x) (matcher-reset* x v) (reset! x v))))

;; clojure.set
(defn clojure.set/union
  ([] #{})
  ([s] s)
  ([s1 s2] (reduce conj (or s1 #{}) s2))
  ([s1 s2 & sets] (reduce clojure.set/union (clojure.set/union s1 s2) sets)))

(defn clojure.set/intersection
  ([s] s)
  ([s1 s2] (reduce (fn [r x] (if (contains? s2 x) r (disj r x))) s1 s1))
  ([s1 s2 & sets] (reduce clojure.set/intersection (clojure.set/intersection s1 s2) sets)))

(defn clojure.set/difference
  ([s] s)
  ([s1 s2] (reduce disj s1 s2))
  ([s1 s2 & sets] (reduce clojure.set/difference (clojure.set/difference s1 s2) sets)))

(defn clojure.set/subset? [s1 s2] (every? (fn [x] (contains? s2 x)) s1))
(defn clojure.set/superset? [s1 s2] (every? (fn [x] (contains? s1 x)) s2))
(defn clojure.set/select [pred s] (reduce (fn [r x] (if (pred x) r (disj r x))) s s))
(defn clojure.set/map-invert [m] (reduce-kv (fn [acc k v] (assoc acc v k)) {} m))
(defn clojure.set/rename-keys [m kmap]
  (reduce-kv (fn [acc old new]
               (if (contains? m old)
                 (assoc acc new (get m old))
                 acc))
             (apply dissoc m (keys kmap))
             kmap))

;; clojure.walk
(defn clojure.walk/walk [inner outer form]
  (cond
    (list? form) (outer (apply list (map inner form)))
    (map? form) (outer (into {} (map (fn [e] (inner e)) form)))
    (vector? form) (outer (mapv inner form))
    (set? form) (outer (into #{} (map inner form)))
    (seq? form) (outer (doall (map inner form)))
    :else (outer form)))

(defn clojure.walk/postwalk [f form]
  (clojure.walk/walk (fn [x] (clojure.walk/postwalk f x)) f form))

(defn clojure.walk/prewalk [f form]
  (clojure.walk/walk (fn [x] (clojure.walk/prewalk f x)) identity (f form)))

(defn clojure.walk/keywordize-keys [m]
  (clojure.walk/postwalk
   (fn [x]
     (if (map? x)
       (into {} (map (fn [[k v]] [(if (string? k) (keyword k) k) v]) x))
       x))
   m))

(defn clojure.walk/stringify-keys [m]
  (clojure.walk/postwalk
   (fn [x]
     (if (map? x)
       (into {} (map (fn [[k v]] [(if (keyword? k) (name k) k) v]) x))
       x))
   m))

;; ------------------------------------------------------------ concurrency

(defn with-bindings*
  "Calls (apply f args) with the bindings in binding-map (as returned by
  get-thread-bindings) pushed onto this thread's bindings."
  [binding-map f & args]
  (push-thread-bindings binding-map)
  (try (apply f args) (finally (pop-thread-bindings))))

(defn bound-fn*
  "A function that calls f with the dynamic bindings of this thread, on
  whatever thread it runs."
  [f]
  (let [bindings (get-thread-bindings)]
    (fn [& args] (apply with-bindings* bindings f args))))

(defn await-for
  "Like await; the timeout is not supported, so it waits and returns true."
  [timeout-ms & agents]
  (apply await agents)
  true)

(defn pmap
  "Like map, but f runs in parallel on futures, a few elements ahead of the
  consumer."
  ([f coll]
   (let [n (+ 2 (available-processors* nil))
         rets (map (fn [x] (future (f x))) coll)
         step (fn step [vs fs]
                (lazy-seq
                 (if-let [s (seq fs)]
                   (cons (deref (first vs)) (step (rest vs) (rest s)))
                   (map deref vs))))]
     (step rets (drop n rets))))
  ([f coll & colls]
   (let [step (fn step [cs]
                (lazy-seq
                 (let [ss (map seq cs)]
                   (when (every? identity ss)
                     (cons (map first ss) (step (map rest ss)))))))]
     (pmap (fn [args] (apply f args)) (step (cons coll colls))))))

(defn pcalls
  "Calls the functions in parallel; a lazy sequence of their values."
  [& fns]
  (pmap (fn [f] (f)) fns))

;; clojure.core/Inst: a host object whose class registers :inst-ms
(defn inst? [x] (boolean (some-> (host-class* x) (host-class-opt* :inst-ms))))
(defn inst-ms [x]
  (if-let [f (some-> (host-class* x) (host-class-opt* :inst-ms))]
    (f x)
    (throw (IllegalArgumentException.
            (str "No implementation of method: :inst-ms* of protocol: #'clojure.core/Inst found for class: "
                 (if (nil? x) "nil" (type x)))))))

(defn infinite? [num] (let [d (double num)] (or (== d ##Inf) (== d ##-Inf))))
