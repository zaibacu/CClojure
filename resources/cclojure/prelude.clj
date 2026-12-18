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
  ;; fixed arities, as Clojure's for two fns, and for three
  ([] identity)
  ([f] f)
  ([f g]
   (fn
     ([] (f (g)))
     ([x] (f (g x)))
     ([x y] (f (g x y)))
     ([x y z] (f (g x y z)))
     ([x y z & args] (f (apply g x y z args)))))
  ([f g h]
   (fn
     ([] (f (g (h))))
     ([x] (f (g (h x))))
     ([x y] (f (g (h x y))))
     ([x y z] (f (g (h x y z))))
     ([x y z & args] (f (g (apply h x y z args))))))
  ;; more: nested comps of three, half the calls of Clojure's comps of two
  ([f g h & fs] (apply comp (comp f g h) fs)))

(defn concat
  ([] (lazy-seq nil))
  ([x] (lazy-seq x))
  ([x y]
   (lazy-seq
    (let [s (seq x)]
      (if s
        (if (chunked-seq? s)
          (chunk-cons (chunk-first s) (concat (chunk-rest s) y))
          (cons (first s) (concat (rest s) y)))
        y))))
  ([x y & zs]
   (let [cat (fn cat [xys zs]
               (lazy-seq
                (loop [xys (seq xys) zs zs]
                  (if xys
                    (if (chunked-seq? xys)
                      (chunk-cons (chunk-first xys) (cat (chunk-rest xys) zs))
                      (cons (first xys) (cat (rest xys) zs)))
                    (when zs (recur (seq (first zs)) (next zs)))))))]
     (cat (concat x y) zs))))

(defn partial
  ;; as Clojure's: fixed arities, so a call of up to 3 more args makes no
  ;; list and no apply
  ([f] f)
  ([f a]
   (fn
     ([] (f a))
     ([x] (f a x))
     ([x y] (f a x y))
     ([x y z] (f a x y z))
     ([x y z & args] (apply f a x y z args))))
  ([f a b]
   (fn
     ([] (f a b))
     ([x] (f a b x))
     ([x y] (f a b x y))
     ([x y z] (f a b x y z))
     ([x y z & args] (apply f a b x y z args))))
  ([f a b c]
   (fn
     ([] (f a b c))
     ([x] (f a b c x))
     ([x y] (f a b c x y))
     ([x y z] (f a b c x y z))
     ([x y z & args] (apply f a b c x y z args))))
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
  ;; as Clojure's: a transient where the target can be one
  ([to from]
   (if (editable?* to)
     (with-meta (persistent! (reduce conj! (transient to) from)) (meta to))
     (reduce conj to from)))
  ([to xform from]
   (if (editable?* to)
     (let [tm (meta to)
           rf (fn
                ([coll] (with-meta (persistent! coll) tm))
                ([coll v] (conj! coll v)))]
       (transduce xform rf (transient to) from))
     (transduce xform conj to from))))

(defn sequence
  ([coll] (or (seq coll) (list)))
  ([xform coll]
   ;; what the steps pass on, whatever the completion returns (halt-when's)
   (let [acc (volatile! [])
         rf (xform (fn ([] nil) ([r] r) ([r x] (vswap! acc conj x) r)))]
     (rf (reduce rf nil coll))
     (or (seq @acc) (list)))))

(defn halt-when
  ([pred] (halt-when pred nil))
  ([pred retf]
   (fn [rf]
     (fn
       ([] (rf))
       ([result]
        (if (and (map? result) (contains? result ::halt))
          (::halt result)
          (rf result)))
       ([result input]
        (if (pred input)
          (reduced {::halt (if retf (retf (rf result) input) input)})
          (rf result input)))))))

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
        (if (chunked-seq? s)
          (let [c (chunk-first s)
                n (count c)
                b (chunk-buffer n)]
            (loop [i 0] (when (< i n) (chunk-append b (f (chunk-nth* c i))) (recur (inc i))))
            (chunk-cons (chunk b) (map f (chunk-rest s))))
          (cons (f (first s)) (map f (rest s))))))))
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
  ([f coll] (persistent! (reduce (fn [v x] (conj! v (f x))) (transient []) coll)))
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
   ;; rejected items and empty chunks are skipped in a loop, not by nesting
   ;; lazy seqs
   (lazy-seq
    (loop [s (seq coll)]
      (when s
        (if (chunked-seq? s)
          (let [c (chunk-first s)
                n (count c)
                b (chunk-buffer n)]
            (loop [i 0] (when (< i n) (let [x (chunk-nth* c i)] (when (pred x) (chunk-append b x))) (recur (inc i))))
            (if (zero? (count b))
              (recur (chunk-next s))
              (chunk-cons (chunk b) (filter pred (chunk-rest s)))))
          (let [x (first s)]
            (if (pred x)
              (cons x (filter pred (rest s)))
              (recur (next s))))))))))

(defn filterv [pred coll]
  (persistent! (reduce (fn [v x] (if (pred x) (conj! v x) v)) (transient []) coll)))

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
        (if (chunked-seq? s)
          (let [c (chunk-first s)
                n (count c)
                b (chunk-buffer n)]
            (loop [i 0] (when (< i n) (let [v (f (chunk-nth* c i))] (when-not (nil? v) (chunk-append b v))) (recur (inc i))))
            (if (zero? (count b))
              (recur (chunk-next s))
              (chunk-cons (chunk b) (keep f (chunk-rest s)))))
          (let [v (f (first s))]
            (if (nil? v)
              (recur (next s))
              (cons v (keep f (rest s)))))))))))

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

(defn keep-indexed
  ([f]
   (fn [rf]
     (let [iv (volatile! -1)]
       (fn
         ([] (rf))
         ([result] (rf result))
         ([result input]
          (let [v (f (vreset! iv (inc @iv)) input)]
            (if (nil? v) result (rf result v))))))))
  ([f coll]
  (let [step (fn step [i s]
               (lazy-seq
                (loop [i i s (seq s)]
                  (when s
                    (let [v (f i (first s))]
                      (if (nil? v)
                        (recur (inc i) (next s))
                        (cons v (step (inc i) (rest s)))))))))]
    (step 0 coll))))

(defn- lazy-cat-seqs [colls]
  ;; empty colls are skipped in a loop, not by nesting lazy seqs
  (lazy-seq
   (loop [s (seq colls)]
     (when s
       (let [x (seq (first s))]
         (if x
           (concat x (lazy-cat-seqs (rest s)))
           (recur (next s))))))))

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

(defn take-nth
  ([n]
   (fn [rf]
     (let [iv (volatile! -1)]
       (fn
         ([] (rf))
         ([result] (rf result))
         ([result input]
          (let [i (vreset! iv (inc @iv))]
            (if (zero? (rem i n)) (rf result input) result)))))))
  ([n coll]
   (lazy-seq
    (let [s (seq coll)]
      (when s
        (cons (first s) (take-nth n (drop n s))))))))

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
   ;; chunks of 32, as Clojure's LongRange and Range
   (lazy-seq
    (let [b (range-chunk* start end step)
          n (count b)]
      (when (pos? n)
        ;; +': past Long/MAX_VALUE, a BigInt the next chunk ends at
        (chunk-cons b (range (+' (nth b (dec n)) step) end step)))))))

(defn reverse [coll] (reduce conj (list) coll))

(defn doall
  ([coll] (loop [s (seq coll)] (when s (recur (if (chunked-seq? s) (chunk-next s) (next s))))) coll)
  ([n coll] (loop [n n s (seq coll)] (when (and s (pos? n)) (recur (dec n) (next s)))) coll))

(defn dorun
  ([coll] (loop [s (seq coll)] (when s (recur (if (chunked-seq? s) (chunk-next s) (next s))))) nil)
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

(defn interpose
  ([sep]
   (fn [rf]
     (let [started (volatile! false)]
       (fn
         ([] (rf))
         ([result] (rf result))
         ([result input]
          (if @started
            (let [sepr (rf result sep)]
              (if (reduced? sepr) sepr (rf sepr input)))
            (do (vreset! started true) (rf result input))))))))
  ([sep coll]
   (drop 1 (interleave (repeat sep) coll))))

(defn replace
  ([smap] (map #(if-let [e (find smap %)] (val e) %)))
  ([smap coll]
   (if (vector? coll)
     (reduce (fn [v i] (if-let [e (find smap (nth v i))] (assoc v i (val e)) v))
             coll (range (count coll)))
     (map #(if-let [e (find smap %)] (val e) %) coll))))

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
  ([n]
   (fn [rf]
     (let [buf (volatile! [])]
       (fn
         ([] (rf))
         ([result]
          (let [b @buf
                result (if (empty? b) result (do (vreset! buf []) (unreduced (rf result b))))]
            (rf result)))
         ([result input]
          (let [b (vswap! buf conj input)]
            (if (= n (count b))
              (do (vreset! buf []) (rf result b))
              result)))))))
  ([n coll] (partition-all n n coll))
  ([n step coll]
   (lazy-seq
    (let [s (seq coll)]
      (when s
        (let [seg (doall (take n s))]
          (cons seg (partition-all n step (nthrest s step)))))))))

(defn partition-by
  ([f]
   (fn [rf]
     (let [buf (volatile! []) pv (volatile! ::none)]
       (fn
         ([] (rf))
         ([result]
          (let [b @buf
                result (if (empty? b) result (do (vreset! buf []) (unreduced (rf result b))))]
            (rf result)))
         ([result input]
          (let [pval @pv val (f input)]
            (vreset! pv val)
            (if (or (identical? pval ::none) (= val pval))
              (do (vswap! buf conj input) result)
              (let [b @buf]
                (vreset! buf [input])
                (rf result b)))))))))
  ([f coll]
   (lazy-seq
    (let [s (seq coll)]
      (when s
        (let [fst (first s)
              fv (f fst)
              run (cons fst (take-while (fn [x] (= fv (f x))) (next s)))]
          (cons run (partition-by f (lazy-seq (drop (count run) s))))))))))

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

(defn file-seq [dir]
  ((fn walk [f] (lazy-seq (cons f (mapcat walk (list-files* f))))) dir))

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
      (with-meta ret (meta m)))))

(defn zipmap [ks vs]
  (loop [m (transient {}) ks (seq ks) vs (seq vs)]
    (if (and ks vs)
      (recur (assoc! m (first ks) (first vs)) (next ks) (next vs))
      (persistent! m))))

(defn frequencies [coll]
  (persistent! (reduce (fn [counts x] (assoc! counts x (inc (get counts x 0)))) (transient {}) coll)))

(defn group-by [f coll]
  (persistent!
   (reduce (fn [ret x]
             (let [k (f x)]
               (assoc! ret k (conj (get ret k []) x))))
           (transient {}) coll)))

(defn update-vals [m f]
  (with-meta (persistent! (reduce-kv (fn [acc k v] (assoc! acc k (f v))) (transient {}) m)) (meta m)))

(defn update-keys [m f]
  (with-meta (persistent! (reduce-kv (fn [acc k v] (assoc! acc (f k) v)) (transient {}) m)) (meta m)))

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

;; ------------------------------------------------------------- metadata

(defn vary-meta [x f & args] (with-meta x (apply f (meta x) args)))

;; ----------------------------------------------------------- hierarchies

(defn make-hierarchy
  "Creates a hierarchy object for use with derive, isa? etc."
  [] {:parents {} :descendants {} :ancestors {}})

(def ^:private global-hierarchy (make-hierarchy))

(defn isa?
  "Returns true if (= child parent), or child is directly or indirectly derived
  from parent through a relationship established via derive, or (for vectors)
  each element of child isa? the one of parent. Classes are isa? only by
  derive and equality here."
  ([child parent] (isa? global-hierarchy child parent))
  ([h child parent]
   (or (= child parent)
       (contains? ((:ancestors h) child) parent)
       (and (vector? parent) (vector? child)
            (= (count parent) (count child))
            (loop [ret true i 0]
              (if (or (not ret) (= i (count parent)))
                ret
                (recur (isa? h (child i) (parent i)) (inc i))))))))

(defn parents
  "The immediate parents of tag, through derive."
  ([tag] (parents global-hierarchy tag))
  ([h tag] (not-empty (get (:parents h) tag))))

(defn ancestors
  "The immediate and indirect parents of tag, through derive."
  ([tag] (ancestors global-hierarchy tag))
  ([h tag] (not-empty (get (:ancestors h) tag))))

(defn descendants
  "The immediate and indirect children of tag, through derive."
  ([tag] (descendants global-hierarchy tag))
  ([h tag] (if (class? tag)
             (throw (UnsupportedOperationException. "Can't get descendants of classes"))
             (not-empty (get (:descendants h) tag)))))

(defn derive
  "Establishes a parent/child relationship between parent and tag. With no h,
  in the global hierarchy, and then both are namespace-qualified."
  ([tag parent]
   (assert (namespace parent))
   (assert (or (class? tag) (and (or (keyword? tag) (symbol? tag)) (namespace tag))))
   (alter-var-root #'global-hierarchy derive tag parent) nil)
  ([h tag parent]
   (assert (not= tag parent))
   (assert (or (class? tag) (keyword? tag) (symbol? tag)))
   (assert (or (keyword? parent) (symbol? parent)))
   (let [tp (:parents h) td (:descendants h) ta (:ancestors h)
         tf (fn [m source sources target targets]
              (reduce (fn [ret k]
                        (assoc ret k (reduce conj (get targets k #{}) (cons target (targets target)))))
                      m (cons source (sources source))))]
     (or (when-not (contains? (tp tag) parent)
           (when (contains? (ta tag) parent)
             (throw (Exception. (print-str tag "already has" parent "as ancestor"))))
           (when (contains? (ta parent) tag)
             (throw (Exception. (print-str "Cyclic derivation:" parent "has" tag "as ancestor"))))
           {:parents (assoc (:parents h) tag (conj (get tp tag #{}) parent))
            :ancestors (tf (:ancestors h) tag td parent ta)
            :descendants (tf (:descendants h) parent ta tag td)})
         h))))

(defn underive
  "Removes a parent/child relationship between parent and tag."
  ([tag parent] (alter-var-root #'global-hierarchy underive tag parent) nil)
  ([h tag parent]
   (let [parent-map (:parents h)
         childs-parents (if (parent-map tag) (disj (parent-map tag) parent) #{})
         new-parents (if (not-empty childs-parents)
                       (assoc parent-map tag childs-parents)
                       (dissoc parent-map tag))
         deriv-seq (flatten (map #(cons (key %) (interpose (key %) (val %))) (seq new-parents)))]
     (if (contains? (parent-map tag) parent)
       (reduce #(apply derive %1 %2) (make-hierarchy) (partition 2 deriv-seq))
       h))))

;; ---------------------------------------------------------- multimethods

;; {multi-fn {:name :methods (atom {dv f}) :prefers (atom {dv #{dv}}) :default :hierarchy :cache (atom)}}
(def ^:private multi-tables (atom {}))

(defn- multi-prefers? [pt h x y]
  (or (contains? (get pt x) y)
      (some #(multi-prefers? pt h x %) (parents h y))
      (some #(multi-prefers? pt h % y) (parents h x))
      false))

(defn- multi-find
  "The method for dispatch value dv, as clojure.lang.MultiFn finds it: its
  own, else the most specific that dv isa? (prefer-method decides between
  two), else the default's; nil if none. Found ones are cached until the
  methods, preferences or hierarchy change."
  [{mname :name :keys [methods prefers default hierarchy cache]} dv]
  (let [ms @methods]
    (or (get ms dv)
        (let [h (if hierarchy @hierarchy global-hierarchy)
              pt @prefers
              c @cache
              c (if (and c (identical? (:ms c) ms) (identical? (:pt c) pt) (identical? (:h c) h))
                  c
                  (reset! cache {:ms ms :pt pt :h h :found {}}))
              found (:found c)]
          (if (contains? found dv)
            (get found dv)
            (let [dominates? (fn [x y] (or (multi-prefers? pt h x y) (isa? h x y)))
                  best (reduce (fn [best [k f :as e]]
                                 (if (isa? h dv k)
                                   (let [best (if (or (nil? best) (dominates? k (key best))) e best)]
                                     (when-not (dominates? (key best) k)
                                       (throw (IllegalArgumentException.
                                               (str "Multiple methods in multimethod '" mname
                                                    "' match dispatch value: " (pr-str dv) " -> " (pr-str k)
                                                    " and " (pr-str (key best)) ", and neither is preferred"))))
                                     best)
                                   best))
                               nil ms)
                  f (if best (val best) (get ms default))]
              (swap! cache (fn [c] (if (identical? (:ms c) ms) (assoc-in c [:found dv] f) c)))
              f))))))

(defn make-multi
  ([mname dispatch-fn default-val] (make-multi mname dispatch-fn default-val nil))
  ([mname dispatch-fn default-val hierarchy]
   (let [table {:name mname :methods (atom {}) :prefers (atom {}) :default default-val
                :hierarchy hierarchy :cache (atom nil)}
         f (fn [& args]
             (let [dv (apply dispatch-fn args)
                   m (multi-find table dv)]
               (if m
                 (apply m args)
                 (throw (IllegalArgumentException.
                         (str "No method in multimethod '" mname "' for dispatch value: " (pr-str dv)))))))]
     (swap! multi-tables assoc f table)
     f)))

(defn- multi-table [multi]
  (or (get @multi-tables multi)
      (throw (ClassCastException. (str "class " (class multi) " cannot be cast to class clojure.lang.MultiFn")))))

(defn add-method [multi dispatch-val f]
  (swap! (:methods (multi-table multi)) assoc dispatch-val f)
  multi)

;; The printer (str.c) looks here for the methods a program adds, and prints
;; what has none itself.
(def print-method
  (let [methods (atom {})
        f (fn [x w] (print-method* x w))]
    (swap! multi-tables assoc f {:name 'print-method :methods methods :prefers (atom {}) :default :default
                                 :cache (atom nil)})
    (print-table* methods)
    f))
;; for code that adds methods to it: *print-dup* is ignored
(def print-dup (make-multi 'print-dup (fn [x w] (class x)) :default))

(defn multi?* [f] (contains? @multi-tables f))
(defn methods
  "Given a multimethod, returns a map of dispatch values -> dispatch fns"
  [multi] @(:methods (multi-table multi)))

(defn get-method
  "Given a multimethod and a dispatch value, returns the dispatch fn that
  would apply to that value, or nil if none apply and there is no default"
  [multi dispatch-val]
  (or (multi-find (multi-table multi) dispatch-val)
      ;; the printer's own
      (when (= multi print-method) (fn [x w] (print-builtin* x w)))))

(defn remove-method
  "Removes the method of multimethod associated with dispatch-value."
  [multi dispatch-val]
  (swap! (:methods (multi-table multi)) dissoc dispatch-val)
  multi)

(defn remove-all-methods
  "Removes all of the methods of multimethod."
  [multi]
  (reset! (:methods (multi-table multi)) {})
  multi)

(defn prefer-method
  "Causes the multimethod to prefer matches of dispatch-val-x over dispatch-val-y
  when there is a conflict"
  [multi dispatch-val-x dispatch-val-y]
  (let [{:keys [prefers hierarchy name]} (multi-table multi)
        h (if hierarchy @hierarchy global-hierarchy)]
    (when (multi-prefers? @prefers h dispatch-val-y dispatch-val-x)
      (throw (IllegalStateException.
              (str "Preference conflict in multimethod '" name "': " (pr-str dispatch-val-y)
                   " is already preferred to " (pr-str dispatch-val-x)))))
    (swap! prefers update dispatch-val-x (fnil conj #{}) dispatch-val-y)
    multi))

(defn prefers
  "Given a multimethod, returns a map of preferred value -> set of other values"
  [multi] @(:prefers (multi-table multi)))

;; clojure.lang.MultiFn, for code that makes or calls one as a Java object
(defn- multi-fn-new [mname dispatch-fn default-val hierarchy]
  (make-multi (symbol (str mname)) dispatch-fn default-val hierarchy))
(defn- multi-fn-reset [multi]
  (let [{:keys [methods prefers]} (multi-table multi)]
    (reset! methods {}) (reset! prefers {}) multi))
(java-class* clojure.lang.MultiFn
  {:new multi-fn-new :instance multi?*
   :methods {addMethod add-method getMethod get-method removeMethod remove-method preferMethod prefer-method
             getMethodTable methods getPreferTable prefers reset multi-fn-reset}})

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

;; java.io.File's methods
(defn file-exists?* [f] (file-stat* 0 f))
(defn file-file?* [f] (file-stat* 1 f))
(defn file-directory?* [f] (file-stat* 2 f))
(defn file-modified* [f] (file-stat* 4 f))
(defn file-readable?* [f] (file-stat* 5 f))
(defn file-writable?* [f] (file-stat* 6 f))
(defn file-executable?* [f] (file-stat* 7 f))
(defn file-absolute?* [f] (clojure.string/starts-with? (file-path* f) "/"))
(defn file-delete* [f] (file-change* 0 f))
(defn file-mkdir* [f] (file-change* 1 f))
(defn file-create* [f] (file-change* 2 f))
(defn file-parent* [f]
  (let [p (file-path* f) i (last-index-of-2* p "/")]
    (cond (nil? i) nil
          (pos? i) (subs p 0 i)
          (> (count p) 1) "/")))
(defn file-parent-file* [f] (when-let [p (file-parent* f)] (file* p)))
(defn file-absolute-path* [f]
  (let [p (file-path* f)]
    (cond (file-absolute?* f) p
          (= "" p) (system-property* "user.dir")
          :else (file-resolve (system-property* "user.dir") p))))
(defn file-absolute* [f] (file* (file-absolute-path* f)))
(defn file-canonical-path* [f]
  ;; links are resolved in as much of the path as exists
  (loop [f (file-absolute* f) more ()]
    (if-let [real (file-real* (file-path* f))]
      (loop [done (filterv seq (clojure.string/split real #"/")) more more]
        (if-let [[part & more] (seq more)]
          (recur (case part "." done ".." (if (seq done) (pop done) done) (conj done part)) more)
          (str "/" (clojure.string/join "/" done))))
      (if-let [parent (file-parent-file* f)]
        (recur parent (cons (name f) more))
        (file-path* f)))))
(defn file-canonical* [f] (file* (file-canonical-path* f)))
(defn file-mkdirs* [f]
  (if (file-exists?* f)
    false
    (or (file-mkdir* f)
        (let [parent (file-parent-file* (file-canonical* f))]
          (boolean (and parent (or (file-mkdirs* parent) (file-exists?* parent)) (file-mkdir* f)))))))
(defn file-children* [f] (when-let [fs (list-files* f)] (object-array fs)))
(defn file-names* [f] (when-let [fs (list-files* f)] (object-array (map name fs))))

(defn get-property*
  ([k] (cond (nil? k) (throw (NullPointerException. "key can't be null"))
             (= "" k) (throw (IllegalArgumentException. "key can't be empty"))
             :else (system-property* k)))
  ([k default] (or (get-property* k) default)))

(defn create-temp-file*
  ([prefix suffix] (create-temp-file* prefix suffix nil))
  ([prefix suffix dir]
   (when (< (count prefix) 3)
     (throw (IllegalArgumentException. (str "Prefix string \"" prefix "\" too short: length must be at least 3"))))
   (file* (file-temp* (if dir (file-path* dir) (file-normalize (system-property* "java.io.tmpdir")))
                      prefix (or suffix ".tmp") false))))

;; a java.nio.file.Path is the File
(defn create-temp-dir*
  ([prefix _attributes] (create-temp-dir* (system-property* "java.io.tmpdir") prefix nil))
  ([dir prefix _attributes] (file* (file-temp* (file-normalize (str dir)) (or prefix "") nil true))))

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
  (throw (IllegalArgumentException. (str "Cannot open <" (pr-str x) "> as " (if (#{"InputStream" "OutputStream"} what) "an " "a ") what "."))))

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

;; in UTF-8 unless :encoding says otherwise
(defn slurp
  ([f] (if (or (nil? f) (number? f) (keyword? f)) (cannot-open f "Reader") (slurp* f)))
  ([f & opts]
   (if (io-opt opts :encoding)
     (with-open [r (apply clojure.java.io/reader f opts)] (slurp* r))
     (slurp* f))))

(defn spit
  ([f content] (spit* f content))
  ([f content & opts]
   (cond (io-opt opts :encoding)
         (with-open [w (apply clojure.java.io/writer f opts)] (write-str* w (str content)))
         (io-opt opts :append) (spit-append* f content)
         :else (spit* f content))))

(defn read-file-bytes* [f]
  (with-open [in (open-file* f 0)] (read-all-bytes* in)))

(defn clojure.java.io/delete-file [f & [silently]]
  (or (file-delete* (clojure.java.io/file f))
      silently
      (throw (java.io.IOException. (str "Couldn't delete " f)))))

(defn clojure.java.io/make-parents [f & more]
  (when-let [parent (file-parent-file* (apply clojure.java.io/file f more))]
    (file-mkdirs* parent)))

(defn clojure.java.io/copy
  "Copies input (a stream, a reader, a File, bytes or a String's text) to
  output (a stream, a writer, or a File, opened and closed around it)."
  [in out & opts]
  (if-not (stream-kind* out)
    (with-open [o (clojure.java.io/output-stream out)]
      (apply clojure.java.io/copy in o opts))
    (let [buf (byte-array 8192)]
      (cond
        (string? in)
        (if (= :writer (stream-kind* out))
          (write-str* out in)
          (let [b (string-bytes* in (or (:encoding (apply hash-map opts)) "UTF-8"))]
            (write-bytes* out b 0 (count b))))
        :else
        (let [opened? (not (stream-kind* in))
              in (if opened? (clojure.java.io/input-stream in) in)]
          (try
            (if (= :writer (stream-kind* out))
              (write-str* out (slurp in))
              (loop []
                (let [n (read-bytes* in buf 0 8192)]
                  (when (pos? n)
                    (write-bytes* out buf 0 n)
                    (recur)))))
            (finally (when opened? (.close in))))))
      nil)))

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
;; String.indexOf takes a string or a character (or its code), List.indexOf
;; an element; -1 for none
(defn- needle* [x] (if (integer? x) (char x) x))
(defn method-index-of*
  ([x y] (if (string? x)
           (or (clojure.string/index-of x (needle* y)) -1)
           (loop [i 0 s (seq x)]
             (cond (nil? s) -1 (= y (first s)) i :else (recur (inc i) (next s))))))
  ([x y from] (or (clojure.string/index-of x (needle* y) from) -1)))
(defn method-last-index-of*
  ([x y] (if (string? x)
           (or (last-index-of-2* x (needle* y)) -1)
           (loop [i 0 s (seq x) found -1]
             (if s (recur (inc i) (next s) (if (= y (first s)) i found)) found))))
  ([x y from] (if (neg? from)
                -1
                (method-last-index-of* (subs x 0 (min (count x) (+ from (count (str (needle* y)))))) y))))
(defn method-size* [x] (if (stream-kind* x) (sink-size* x) (count x)))
(defn method-start*
  ([x] (if (matcher?* x) (matcher-start* x) (thread-start* x)))
  ([m g] (matcher-start* m g)))
(defn method-reset*
  ([m] (matcher-reset* m))
  ([x v] (if (matcher?* x) (matcher-reset* x v) (reset! x v))))

(defn random-sample
  ([prob] (filter (fn [_] (< (rand) prob))))
  ([prob coll] (filter (fn [_] (< (rand) prob)) coll)))

;; instance? of a class that is a value: what (class x) gives
(defn instance-of-value* [c x]
  (cond (symbol? c) (class-instance?* c x)
        (nil? c) (throw (NullPointerException.))
        :else (instance-of* c x)))

;; a namespace is its name, at run time
(defn the-ns [x] (if (symbol? x) x (throw (IllegalArgumentException. (str "No namespace: " x " found")))))
(defn ns-name [ns] (the-ns ns))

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

(defn clojure.set/project
  "Returns a rel of the elements of xrel with only the keys in ks"
  [xrel ks]
  (with-meta (set (map #(select-keys % ks) xrel)) (meta xrel)))

(defn clojure.set/rename
  "Returns a rel of the maps in xrel with the keys in kmap renamed to the vals in kmap"
  [xrel kmap]
  (with-meta (set (map #(clojure.set/rename-keys % kmap) xrel)) (meta xrel)))

(defn clojure.set/index
  "Returns a map of the distinct values of ks in the xrel mapped to a
  set of the maps in xrel with the corresponding values of ks."
  [xrel ks]
  (reduce
   (fn [m x]
     (let [ik (select-keys x ks)]
       (assoc m ik (conj (get m ik #{}) x))))
   {} xrel))

(defn clojure.set/join
  "When passed 2 rels, returns the rel corresponding to the natural
  join. When passed an additional keymap, joins on the corresponding
  keys."
  ([xrel yrel]
   (if (and (seq xrel) (seq yrel))
     (let [ks (clojure.set/intersection (set (keys (first xrel))) (set (keys (first yrel))))
           [r s] (if (<= (count xrel) (count yrel)) [xrel yrel] [yrel xrel])
           idx (clojure.set/index r ks)]
       (reduce (fn [ret x]
                 (if-let [found (idx (select-keys x ks))]
                   (reduce #(conj %1 (merge %2 x)) ret found)
                   ret))
               #{} s))
     #{}))
  ([xrel yrel km]
   (let [[r s k] (if (<= (count xrel) (count yrel))
                   [xrel yrel (clojure.set/map-invert km)]
                   [yrel xrel km])
         idx (clojure.set/index r (vals k))]
     (reduce (fn [ret x]
               (if-let [found (idx (clojure.set/rename-keys (select-keys x (keys k)) k))]
                 (reduce #(conj %1 (merge %2 x)) ret found)
                 ret))
             #{} s))))

;; clojure.walk
(defn clojure.walk/walk [inner outer form]
  (cond
    (list? form) (outer (with-meta (apply list (map inner form)) (meta form)))
    (map-entry? form) (outer (map-entry (inner (key form)) (inner (val form))))
    (seq? form) (outer (with-meta (doall (map inner form)) (meta form)))
    (record? form) (outer (reduce (fn [r x] (conj r (inner x))) form form))
    (coll? form) (outer (into (empty form) (map inner form)))
    :else (outer form)))

(defn clojure.walk/postwalk [f form]
  (clojure.walk/walk (fn [x] (clojure.walk/postwalk f x)) f form))

(defn clojure.walk/prewalk [f form]
  (clojure.walk/walk (fn [x] (clojure.walk/prewalk f x)) identity (f form)))

(defn clojure.walk/postwalk-replace
  "Recursively transforms form by replacing keys in smap with their values.
  Does replacement at the leaves of the tree first."
  [smap form]
  (clojure.walk/postwalk (fn [x] (if (contains? smap x) (smap x) x)) form))

(defn clojure.walk/prewalk-replace
  "Recursively transforms form by replacing keys in smap with their values.
  Does replacement at the root of the tree first."
  [smap form]
  (clojure.walk/prewalk (fn [x] (if (contains? smap x) (smap x) x)) form))

(defn clojure.walk/postwalk-demo
  "Demonstrates the behavior of postwalk by printing each form as it is
  walked. Returns form."
  [form]
  (clojure.walk/postwalk (fn [x] (print "Walked: ") (prn x) x) form))

(defn clojure.walk/prewalk-demo
  "Demonstrates the behavior of prewalk by printing each form as it is
  walked. Returns form."
  [form]
  (clojure.walk/prewalk (fn [x] (print "Walked: ") (prn x) x) form))

(defn clojure.walk/macroexpand-all
  "Recursively performs all possible macroexpansions in form: a compiled
  program has no macros at run time, so form."
  [form] form)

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

;; clojure.core/Inst: a host object whose class registers :inst-ms, or a
;; type extending the protocol
(defprotocol Inst (inst-ms* [inst]))
(defn- host-inst-ms [x] (some-> (host-class* x) (host-class-opt* :inst-ms)))
(defn inst? [x] (boolean (or (host-inst-ms x) (and (some? x) (satisfies? Inst x)))))
(defn inst-ms [x]
  (if-let [f (host-inst-ms x)]
    (f x)
    (if (and (some? x) (satisfies? Inst x))
      (inst-ms* x)
      (throw (IllegalArgumentException.
              (str "No implementation of method: :inst-ms* of protocol: #'clojure.core/Inst found for class: "
                   (if (nil? x) "nil" (type x))))))))

(defn infinite? [num] (let [d (double num)] (or (== d ##Inf) (== d ##-Inf))))

;; ------------------------------------------------------------ small ones

(defn bit-set [x n] (bit-or x (bit-shift-left 1 n)))
(defn bit-clear [x n] (bit-and x (bit-not (bit-shift-left 1 n))))
(defn bit-flip [x n] (bit-xor x (bit-shift-left 1 n)))
(defn bit-and-not [x y] (bit-and x (bit-not y)))
(defn vector-of [t & xs] (vec xs))   ; no primitive vectors: a plain one
(defn clojure-version [] "1.12.0")
(def ^:dynamic *clojure-version* {:major 1 :minor 12 :incremental 0 :qualifier nil})
(def ^:dynamic *unchecked-math* false)
(def ^:dynamic *flush-on-newline* true)
(defn any? "Returns true given any argument." [_x] true)
(def ^:private system-newline "\n")
(defn- print-simple [o w] (.write w (str o)))

(defn special-symbol?
  "Returns true if s names a special form"
  [s]
  (contains? '#{& monitor-exit case* try reify* finally loop* do letfn* if clojure.core/import* new
                deftype* let* fn* recur set! . var quote catch throw monitor-enter def}
             s))

(def ^:private munge-chars
  [["-" "_"] [":" "_COLON_"] ["+" "_PLUS_"] [">" "_GT_"] ["<" "_LT_"] ["=" "_EQ_"] ["~" "_TILDE_"]
   ["!" "_BANG_"] ["@" "_CIRCA_"] ["#" "_SHARP_"] ["'" "_SINGLEQUOTE_"] ["\"" "_DOUBLEQUOTE_"]
   ["%" "_PERCENT_"] ["^" "_CARET_"] ["&" "_AMPERSAND_"] ["*" "_STAR_"] ["|" "_BAR_"] ["{" "_LBRACE_"]
   ["}" "_RBRACE_"] ["[" "_LBRACK_"] ["]" "_RBRACK_"] ["/" "_SLASH_"] ["\\" "_BSLASH_"] ["?" "_QMARK_"]])
(def ^:private munge-map (into {} (map (fn [[c s]] [(first c) s]) munge-chars)))
(def ^:private demunge-map (into {} (map (fn [[c s]] [s c]) munge-chars)))
(def ^:private demunge-pattern
  (re-pattern (clojure.string/join "|" (map #(java.util.regex.Pattern/quote %)
                                            (sort-by count > (keys demunge-map))))))

(defn- compiler-munge [s]
  (apply str (map (fn [c] (get munge-map c c)) (str s))))
(defn munge [s] ((if (symbol? s) symbol str) (compiler-munge s)))
(defn- compiler-demunge [s]
  (clojure.string/replace (str s) demunge-pattern (fn [m] (get demunge-map m))))
(java-class* clojure.lang.Compiler {:static {munge compiler-munge demunge compiler-demunge}})

(defn thread-bound?
  "Returns true if all of the vars provided as arguments have thread-local bindings."
  [& vars] (every? var-thread-bound?* vars))

(defn alter-var-root*
  "(alter-var-root v f args...) of a var that is a value"
  [v f & args]
  (locking v (var-set-root* v (apply f (deref v) args))))
(defn alter-var-root
  "Atomically alters the root binding of var v by applying f to its current
  value plus any args (as a function: (alter-var-root #'x f) is a macro)"
  [v f & args] (apply alter-var-root* v f args))
(defn resolve-at-runtime*
  ([sym] (find-var* sym))
  ([_env sym] (find-var* sym)))
(defn resolve
  "The var a qualified symbol names among the program's public globals, or nil."
  ([sym] (find-var* sym))
  ([_env sym] (find-var* sym)))
(defn find-var
  "Returns the global var named by the namespace-qualified symbol, or nil."
  [sym] (find-var* sym))

;; Namespaces at run time: a namespace is its name, and what it holds is
;; what the program compiled into it, its public globals
(defn all-ns
  "The program's namespaces (those with public globals), as symbols."
  [] (seq (all-ns*)))
(defn find-ns
  "The namespace named by the symbol, if the program has it, else nil."
  [sym] (when (contains? (all-ns*) sym) sym))
(defn ns-publics "{name var} of the public globals of namespace ns." [ns] (ns-publics* (the-ns ns)))
(defn ns-interns "As ns-publics: private globals are not kept for run time." [ns] (ns-publics ns))
(defn ns-map "As ns-publics: what a namespace refers is resolved at compile time." [ns] (ns-publics ns))
(defn ns-aliases "Aliases are resolved at compile time: none are left at run time." [_ns] {})
(defn ns-resolve
  ([ns sym] (ns-resolve ns nil sym))
  ([ns _env sym]
   (if (namespace sym) (find-var* sym) (find-var* (symbol (str (the-ns ns)) (name sym))))))
(defn create-ns
  "A namespace is its name: code cannot be added to one at run time."
  [sym] sym)
(defn remove-ns [_sym] nil)
(defn eval
  "A compiled program has no compiler at run time: an UnsupportedOperationException."
  [_form]
  (throw (UnsupportedOperationException. "eval is not supported in a compiled program")))
(defn var-set
  "Sets the value of a var (here, of with-local-vars and anonymous vars) to val."
  [v val] (var-set-root* v val))
;; printing never truncates; bound by programs that ask it not to
(def ^:dynamic *print-length* nil)
(def ^:dynamic *print-level* nil)
(def ^:dynamic *print-meta* false)
(def ^:dynamic *print-namespace-maps* false)
(def ^:dynamic *print-dup* false)
(def ^:dynamic *print-readably* true)

;; what with-precision binds: [precision rounding-mode]
(def ^:dynamic *math-context* nil)

;; ----------------------------------------------------- java.util.Date

;; what #inst reads as: a host object holding its milliseconds
(register-host-class!* "java.util.Date"
                       {:str inst-str* :print inst-pr* :inst-ms host-payload* :compare
                        (fn [a b] (compare (host-payload* a) (host-payload* b)))})
(defn date?* [x] (= "java.util.Date" (host-class* x)))

;; --------------------------------------------------------- clojure.edn

(deftype TaggedLiteral [tag form]
  clojure.lang.ILookup
  (valAt [_ k] (case k :tag tag :form form nil))
  (valAt [_ k nf] (case k :tag tag :form form nf))
  Object
  (equals [_ o] (and (instance? TaggedLiteral o) (= tag (:tag o)) (= form (:form o))))
  (hashCode [_] (+ (* 31 (java-hash* tag)) (if (nil? form) 0 (java-hash* form)))))
(defn tagged-literal [tag form] (TaggedLiteral. tag form))
(defn tagged-literal? [x] (instance? TaggedLiteral x))
(defmethod print-method TaggedLiteral [x w]
  (.write w "#") (.write w (str (:tag x))) (.write w " ") (print-method (:form x) w))

(deftype ReaderConditional [form splicing?]
  clojure.lang.ILookup
  (valAt [_ k] (case k :form form :splicing? splicing? nil))
  (valAt [_ k nf] (case k :form form :splicing? splicing? nf))
  Object
  (equals [_ o] (and (instance? ReaderConditional o) (= form (:form o)) (= splicing? (:splicing? o))))
  (hashCode [_] (+ (* 31 (java-hash* form)) (if splicing? 1231 1237))))
(defn reader-conditional
  "Construct a data representation of a reader conditional."
  [form splicing?] (ReaderConditional. form (boolean splicing?)))
(defn reader-conditional? [x] (instance? ReaderConditional x))
(defmethod print-method ReaderConditional [x w]
  (.write w (if (:splicing? x) "#?@" "#?")) (print-method (:form x) w))

(def default-data-readers
  "Default map of data reader functions provided by Clojure."
  {'uuid (fn [s] (java.util.UUID/fromString s))
   'inst (fn [s] (edn-read-string* {} (str "#inst " (pr-str s))))})
(def ^:dynamic *data-readers* {})
(def ^:dynamic *default-data-reader-fn* nil)

(defn clojure.edn/read-string
  "The first form of string s as data. opts: :eof, what to return at the end
  of s (without it, an error), :readers, {tag fn}, and :default, a function
  of the tag and the form for other tags."
  ([s] (clojure.edn/read-string {:eof nil} s))
  ([opts s] (when s (edn-read-string* opts s))))

(defn clojure.edn/read
  "The next form of a PushbackReader; opts as for read-string."
  ([stream] (clojure.edn/read {} stream))
  ([opts stream] (edn-read* opts stream)))

(defn read-string
  "The first form of string s, as clojure.edn reads it: data, nothing is
  evaluated, and the reader's shorthands for code ('x, #(), `x, @x) are not
  there."
  ([s] (clojure.edn/read-string {:eof ::eof} s) (read-string {} s))
  ([opts s]
   (let [x (clojure.edn/read-string (if (contains? opts :eof) opts (assoc opts :eof ::eof)) s)]
     (if (= x ::eof) (throw (RuntimeException. "EOF while reading")) x))))

(defn Throwable->map
  "A throwable as data, without stack traces: there are none."
  [e]
  (let [chain (take-while some? (iterate ex-cause e))
        root (last chain)]
    (cond-> {:via (mapv (fn [e] (cond-> {:type (symbol (str (class e)))}
                                  (ex-message e) (assoc :message (ex-message e))
                                  (ex-data e) (assoc :data (ex-data e))))
                        chain)
             :trace []}
      (ex-message root) (assoc :cause (ex-message root))
      (ex-data root) (assoc :data (ex-data root)))))

;; ------------------------------------------------- resources, programs

(defn clojure.java.io/resource
  "The file of a resource, or nil: the first there is under a directory of
  $CCLJ_RESOURCE_PATH (:-separated), then under resources/ beside the
  executable."
  ([path]
   (first (filter file-exists?*
                  (map (fn [dir] (clojure.java.io/file dir path))
                       (concat (remove empty? (clojure.string/split (or (System/getenv "CCLJ_RESOURCE_PATH") "") #":"))
                               (when-let [dir (exe-dir*)] [(str dir "/resources")]))))))
  ([path _loader] (clojure.java.io/resource path)))

(defn clojure.java.shell/sh
  "Runs a program with its arguments, strings, until it ends. Options after
  them: :in (its input: a string, a byte array, a file or a stream), :in-enc
  and :out-enc (charsets; :out-enc :bytes leaves the output a byte array),
  :env (a map, or NAME=value strings, in place of this environment), :dir.
  Returns {:exit code :out string :err string}."
  [& args]
  (let [[cmd opts] (split-with string? args)
        {:keys [in in-enc out-enc env dir]} (apply hash-map opts)
        input (cond (nil? in) nil
                    (bytes? in) in
                    (string? in) (if in-enc (string-bytes* in in-enc) (string-bytes* in))
                    :else (with-open [s (clojure.java.io/input-stream in)] (read-all-bytes* s)))
        vars (cond (nil? env) nil
                   (map? env) (mapv (fn [e] (str (if (keyword? (key e)) (name (key e)) (key e)) "=" (val e))) env)
                   :else (vec env))
        [exit out err] (sh* (vec cmd) input vars dir)]
    {:exit exit
     :out (cond (= :bytes out-enc) out out-enc (bytes->string* out out-enc) :else (bytes->string* out))
     :err (bytes->string* err)}))

;; ---------------------------------------------------- sorted collections
;;
;; A persistent AVL tree: a node is [key val left right height]. Sorted maps
;; and sets are deftypes over it, implementing the interfaces of
;; clojure.lang.PersistentTreeMap / PersistentTreeSet.

(defn- fn->comparator
  "A comparator of fn f: an int as it is, a boolean (as `<`) by asking both
  ways, as on the JVM."
  [f]
  (fn [a b]
    (let [r (f a b)]
      (cond (true? r) -1
            (or (false? r) (nil? r)) (if (f b a) 1 0)
            :else r))))

(defn- tree-balance [k v l r]
  (let [hl (tn-h* l) hr (tn-h* r)]
    (cond
      (> hl (inc hr))
      (let [ll (tn-l* l) lr (tn-r* l)]
        (if (>= (tn-h* ll) (tn-h* lr))
          (tnode* (tn-k* l) (tn-v* l) ll (tnode* k v lr r))
          (tnode* (tn-k* lr) (tn-v* lr)
                  (tnode* (tn-k* l) (tn-v* l) ll (tn-l* lr))
                  (tnode* k v (tn-r* lr) r))))
      (> hr (inc hl))
      (let [rl (tn-l* r) rr (tn-r* r)]
        (if (>= (tn-h* rr) (tn-h* rl))
          (tnode* (tn-k* r) (tn-v* r) (tnode* k v l rl) rr)
          (tnode* (tn-k* rl) (tn-v* rl)
                  (tnode* k v l (tn-l* rl))
                  (tnode* (tn-k* r) (tn-v* r) (tn-r* rl) rr))))
      :else (tnode* k v l r))))

(defn- tree-find
  "The node of key k, or nil."
  [cmp n k]
  (loop [n n]
    (when n
      (let [c (cmp k (tn-k* n))]
        (cond (neg? c) (recur (tn-l* n))
              (pos? c) (recur (tn-r* n))
              :else n)))))

(defn- tree-add
  "n with k mapped to v; sets volatile `added` when k is new. n itself when
  k already maps to v."
  [cmp n k v added]
  (if (nil? n)
    (do (vreset! added true) (tnode* k v nil nil))
    (let [c (cmp k (tn-k* n))]
      (cond (neg? c) (tree-balance (tn-k* n) (tn-v* n) (tree-add cmp (tn-l* n) k v added) (tn-r* n))
            (pos? c) (tree-balance (tn-k* n) (tn-v* n) (tn-l* n) (tree-add cmp (tn-r* n) k v added))
            (identical? v (tn-v* n)) n
            :else (tnode* (tn-k* n) v (tn-l* n) (tn-r* n))))))

(defn- tree-min [n] (loop [n n] (if-let [l (tn-l* n)] (recur l) n)))

(defn- tree-del-min [n]
  (if-let [l (tn-l* n)]
    (tree-balance (tn-k* n) (tn-v* n) (tree-del-min l) (tn-r* n))
    (tn-r* n)))

(defn- tree-del [cmp n k]
  (when n
    (let [c (cmp k (tn-k* n))]
      (cond (neg? c) (tree-balance (tn-k* n) (tn-v* n) (tree-del cmp (tn-l* n) k) (tn-r* n))
            (pos? c) (tree-balance (tn-k* n) (tn-v* n) (tn-l* n) (tree-del cmp (tn-r* n) k))
            :else (let [l (tn-l* n) r (tn-r* n)]
                    (cond (nil? l) r
                          (nil? r) l
                          :else (let [m (tree-min r)]
                                  (tree-balance (tn-k* m) (tn-v* m) l (tree-del-min r)))))))))

(defn- tree-push
  "stack with n and its nodes towards the smallest (asc?) or largest key"
  [stack n asc?]
  (loop [s stack n n]
    (if n (recur (cons n s) (if asc? (tn-l* n) (tn-r* n))) s)))

(defn- tree-items [stack asc? f]
  (lazy-seq
   (when stack
     (let [n (first stack)]
       (cons (f n) (tree-items (tree-push (next stack) (if asc? (tn-r* n) (tn-l* n)) asc?) asc? f))))))

(defn- tree-seq*
  "The items (f node) in order, or nil."
  [n asc? f]
  (when n (tree-items (tree-push nil n asc?) asc? f)))

(defn- tree-seq-from
  "The items from key k on (asc?: k and greater, else k and smaller), or nil."
  [cmp n k asc? f]
  (let [stack (loop [stack nil n n]
                (if (nil? n)
                  stack
                  (let [c (cmp k (tn-k* n))]
                    (cond (zero? c) (cons n stack)
                          asc? (if (neg? c) (recur (cons n stack) (tn-l* n)) (recur stack (tn-r* n)))
                          :else (if (pos? c) (recur (cons n stack) (tn-r* n)) (recur stack (tn-l* n)))))))]
    (when stack (tree-items stack asc? f))))

(defn- tree-entry [n] (map-entry (tn-k* n) (tn-v* n)))
(defn- tree-key [n] (tn-k* n))

(defn- tree-reduce
  "(f acc item) over the items (g node) in order; may return a reduced"
  [n f acc g]
  (if (nil? n)
    acc
    (let [acc (tree-reduce (tn-l* n) f acc g)]
      (if (reduced? acc)
        acc
        (let [acc (f acc (g n))]
          (if (reduced? acc) acc (tree-reduce (tn-r* n) f acc g)))))))

(defn- tree-kvreduce [n f acc]
  (if (nil? n)
    acc
    (let [acc (tree-kvreduce (tn-l* n) f acc)]
      (if (reduced? acc)
        acc
        (let [acc (f acc (tn-k* n) (tn-v* n))]
          (if (reduced? acc) acc (tree-kvreduce (tn-r* n) f acc)))))))

(defn- unreduced* [x] (if (reduced? x) @x x))

(deftype PersistentTreeMap [tree cnt cmp]
  java.util.Map
  clojure.lang.IObj
  clojure.lang.IPersistentMap
  (valAt [_ k] (when-let [n (tree-find cmp tree k)] (tn-v* n)))
  (valAt [_ k nf] (if-let [n (tree-find cmp tree k)] (tn-v* n) nf))
  (count [_] cnt)
  (seq [_] (tree-seq* tree true tree-entry))
  (cons [this x]
    (if (vector? x)
      (assoc this (nth x 0) (nth x 1))
      (reduce (fn [m e] (assoc m (key e) (val e))) this x)))
  (empty [_] (PersistentTreeMap. nil 0 cmp))
  (containsKey [_ k] (some? (tree-find cmp tree k)))
  (entryAt [_ k] (when-let [n (tree-find cmp tree k)] (tree-entry n)))
  (assoc [this k v]
    (let [added (volatile! false)
          t (tree-add cmp tree k v added)]
      (if (identical? t tree) this (PersistentTreeMap. t (if @added (inc cnt) cnt) cmp))))
  (assocEx [this k v]
    (if (tree-find cmp tree k)
      (throw (IllegalArgumentException. "Key already present"))
      (assoc this k v)))
  (without [this k]
    (if (tree-find cmp tree k) (PersistentTreeMap. (tree-del cmp tree k) (dec cnt) cmp) this))
  clojure.lang.MapEquivalence
  clojure.lang.IReduceInit
  (reduce [_ f init] (unreduced* (tree-reduce tree f init tree-entry)))
  clojure.lang.IKVReduce
  (kvreduce [_ f init] (unreduced* (tree-kvreduce tree f init)))
  clojure.lang.IHashEq
  (hasheq [this] (coll-hash* this))
  clojure.lang.Sorted
  (comparator [_] cmp)
  (entryKey [_ e] (nth e 0))
  (seq [_ asc?] (tree-seq* tree asc? tree-entry))
  (seqFrom [_ k asc?] (tree-seq-from cmp tree k asc? tree-entry))
  clojure.lang.Reversible
  (rseq [_] (tree-seq* tree false tree-entry))
  clojure.lang.IFn
  (invoke [_ k] (when-let [n (tree-find cmp tree k)] (tn-v* n)))
  (invoke [_ k nf] (if-let [n (tree-find cmp tree k)] (tn-v* n) nf)))

(deftype PersistentTreeSet [tree cnt cmp]
  clojure.lang.IObj
  clojure.lang.IPersistentSet
  (disjoin [this k]
    (if (tree-find cmp tree k) (PersistentTreeSet. (tree-del cmp tree k) (dec cnt) cmp) this))
  (contains [_ k] (some? (tree-find cmp tree k)))
  (get [_ k] (when-let [n (tree-find cmp tree k)] (tn-k* n)))
  (count [_] cnt)
  (seq [_] (tree-seq* tree true tree-key))
  (cons [this k]
    (let [added (volatile! false)
          t (tree-add cmp tree k k added)]
      (if @added (PersistentTreeSet. t (inc cnt) cmp) this)))
  (empty [_] (PersistentTreeSet. nil 0 cmp))
  java.util.Set
  clojure.lang.IReduceInit
  (reduce [_ f init] (unreduced* (tree-reduce tree f init tree-key)))
  clojure.lang.IHashEq
  (hasheq [this] (coll-hash* this))
  clojure.lang.Sorted
  (comparator [_] cmp)
  (entryKey [_ e] e)
  (seq [_ asc?] (tree-seq* tree asc? tree-key))
  (seqFrom [_ k asc?] (tree-seq-from cmp tree k asc? tree-key))
  clojure.lang.Reversible
  (rseq [_] (tree-seq* tree false tree-key))
  clojure.lang.IFn
  (invoke [_ k] (when-let [n (tree-find cmp tree k)] (tn-k* n)))
  (invoke [_ k nf] (if-let [n (tree-find cmp tree k)] (tn-k* n) nf)))

(defn- tree-map-of [m kvs]
  (loop [m m s (seq kvs)]
    (if s
      (if (next s)
        (recur (assoc m (first s) (second s)) (nnext s))
        (throw (IllegalArgumentException. (str "No value supplied for key: " (first s)))))
      m)))

(defn sorted-map [& kvs] (tree-map-of (PersistentTreeMap. nil 0 compare) kvs))
(defn sorted-map-by [comparator & kvs] (tree-map-of (PersistentTreeMap. nil 0 (fn->comparator comparator)) kvs))
(defn sorted-set [& ks] (reduce conj (PersistentTreeSet. nil 0 compare) ks))
(defn sorted-set-by [comparator & ks] (reduce conj (PersistentTreeSet. nil 0 (fn->comparator comparator)) ks))

(defn- mk-bound-fn [sc test key]
  (let [cmp (sorted-comparator* sc)]
    (fn [e] (test (cmp (sorted-entry-key* sc e) key) 0))))

(defn subseq
  "The entries of sorted collection sc with keys passing test (<, <=, >,
  >=) against key, ascending."
  ([sc test key]
   (let [include (mk-bound-fn sc test key)]
     (if (test 1 0)                     ; > or >=
       (when-let [[e :as s] (sorted-seq-from* sc key true)]
         (if (include e) s (next s)))
       (take-while include (sorted-seq* sc true)))))
  ([sc start-test start-key end-test end-key]
   (when-let [[e :as s] (sorted-seq-from* sc start-key true)]
     (take-while (mk-bound-fn sc end-test end-key)
                 (if ((mk-bound-fn sc start-test start-key) e) s (next s))))))

(defn rsubseq
  "As subseq, descending."
  ([sc test key]
   (let [include (mk-bound-fn sc test key)]
     (if (test -1 0)                    ; < or <=
       (when-let [[e :as s] (sorted-seq-from* sc key false)]
         (if (include e) s (next s)))
       (take-while include (sorted-seq* sc false)))))
  ([sc start-test start-key end-test end-key]
   (when-let [[e :as s] (sorted-seq-from* sc end-key false)]
     (take-while (mk-bound-fn sc start-test start-key)
                 (if ((mk-bound-fn sc end-test end-key) e) s (next s))))))

(defn iterator-seq
  "The elements a java.util.Iterator (a deftype or reify) still has, as a
  lazy seq, or nil."
  [iter]
  (when (.hasNext iter)
    (cons (.next iter) (lazy-seq (iterator-seq iter)))))

;; ----------------------------------------- java.util.concurrent, Random
;;
;; Host objects and their methods, as functions (see java-class* in the
;; analyzer).

(defn- new-latch [n]
  (when (neg? n) (throw (IllegalArgumentException. "count < 0")))
  (host-object* "java.util.concurrent.CountDownLatch" (atom (long n))))
(defn- latch-count [l] @(host-payload* l))
(defn- latch-down [l]
  (let [c (host-payload* l)]
    (locking c
      (when (and (pos? @c) (zero? (swap! c dec)))
        (monitor-notify-all* c)))
    nil))

(defn- new-unit [nm nanos] (host-object* "java.util.concurrent.TimeUnit" [nm nanos]))
(register-host-class!* "java.util.concurrent.TimeUnit"
                       {:str (fn [u] (nth (host-payload* u) 0))
                        :compare (fn [a b] (compare (nth (host-payload* a) 1) (nth (host-payload* b) 1)))})
(def ^:private unit-ns (new-unit "NANOSECONDS" 1))
(def ^:private unit-us (new-unit "MICROSECONDS" 1000))
(def ^:private unit-ms (new-unit "MILLISECONDS" 1000000))
(def ^:private unit-s (new-unit "SECONDS" 1000000000))
(def ^:private unit-min (new-unit "MINUTES" 60000000000))
(def ^:private unit-h (new-unit "HOURS" 3600000000000))
(def ^:private unit-d (new-unit "DAYS" 86400000000000))
(defn- unit-convert
  "n of unit `from` in unit `to`, toward 0, held at Long's ends."
  [to n from]
  (let [a (nth (host-payload* from) 1) b (nth (host-payload* to) 1)]
    (if (<= a b)
      (quot n (quot b a))
      (let [k (quot a b)]
        (cond (> n (quot Long/MAX_VALUE k)) Long/MAX_VALUE
              (< n (quot Long/MIN_VALUE k)) Long/MIN_VALUE
              :else (* n k))))))
(defn- unit-to-ns [u n] (unit-convert unit-ns n u))
(defn- unit-to-us [u n] (unit-convert unit-us n u))
(defn- unit-to-ms [u n] (unit-convert unit-ms n u))
(defn- unit-to-s [u n] (unit-convert unit-s n u))
(defn- unit-to-min [u n] (unit-convert unit-min n u))
(defn- unit-to-h [u n] (unit-convert unit-h n u))
(defn- unit-to-d [u n] (unit-convert unit-d n u))
(defn- unit-sleep [u n] (when (pos? n) (Thread/sleep (unit-to-ms u n))))

(defn- latch-await
  ([l]
   (let [c (host-payload* l)]
     (locking c
       (loop [] (when (pos? @c) (monitor-wait* c) (recur))))))
  ([l n unit]
   (let [c (host-payload* l)
         end (+' (nano-time*) (unit-to-ns unit n))]
     (locking c
       (loop []
         (or (zero? @c)
             (let [left (- end (nano-time*))]
               (if (pos? left)
                 (do (monitor-wait* c (max 1 (quot left 1000000))) (recur))
                 false))))))))

;; the atomics: an atom inside
(defn- new-atomic-long ([] (new-atomic-long 0)) ([n] (host-object* "java.util.concurrent.atomic.AtomicLong" (atom (long n)))))
(defn- new-atomic-int ([] (new-atomic-int 0)) ([n] (host-object* "java.util.concurrent.atomic.AtomicInteger" (atom (int n)))))
(defn- new-atomic-bool ([] (new-atomic-bool false)) ([b] (host-object* "java.util.concurrent.atomic.AtomicBoolean" (atom (boolean b)))))
(defn- new-atomic-ref ([] (new-atomic-ref nil)) ([x] (host-object* "java.util.concurrent.atomic.AtomicReference" (atom x))))
(doseq [c ["Long" "Integer" "Boolean" "Reference"]]
  (register-host-class!* (str "java.util.concurrent.atomic.Atomic" c) {:str (fn [x] (str @(host-payload* x)))}))
(defn- cell-get [x] @(host-payload* x))
(defn- cell-set [x v] (reset! (host-payload* x) v) nil)
(defn- cell-get-set [x v] (nth (reset-vals! (host-payload* x) v) 0))
(defn- cell-update [x f] (swap! (host-payload* x) f))
(defn- cell-get-update [x f] (nth (swap-vals! (host-payload* x) f) 0))
(defn- number-cas
  "Numbers are compared by value, as the fields hold primitives."
  [x old new]
  (let [a (host-payload* x)]
    (loop [] (let [v @a] (cond (not= v old) false (compare-and-set! a v new) true :else (recur))))))
(defn- ref-cas [x old new] (compare-and-set! (host-payload* x) old new))
(defn- long-inc [x] (swap! (host-payload* x) unchecked-inc))
(defn- long-dec [x] (swap! (host-payload* x) unchecked-dec))
(defn- long-add [x n] (swap! (host-payload* x) unchecked-add n))
(defn- long-get-inc [x] (nth (swap-vals! (host-payload* x) unchecked-inc) 0))
(defn- long-get-dec [x] (nth (swap-vals! (host-payload* x) unchecked-dec) 0))
(defn- long-get-add [x n] (nth (swap-vals! (host-payload* x) unchecked-add n) 0))
(defn- int-inc [x] (swap! (host-payload* x) unchecked-inc-int))
(defn- int-dec [x] (swap! (host-payload* x) unchecked-dec-int))
(defn- int-add [x n] (swap! (host-payload* x) unchecked-add-int n))
(defn- int-get-inc [x] (nth (swap-vals! (host-payload* x) unchecked-inc-int) 0))
(defn- int-get-dec [x] (nth (swap-vals! (host-payload* x) unchecked-dec-int) 0))
(defn- int-get-add [x n] (nth (swap-vals! (host-payload* x) unchecked-add-int n) 0))

;; java.util.Random: [seed, the second gaussian of a pair]; the same seed
;; draws the same numbers as on the JVM
(def ^:private random-mask 0xFFFFFFFFFFFF)
(defn- random-scramble [seed] (bit-and (bit-xor seed 0x5DEECE66D) random-mask))
(defn- new-random
  ([] (new-random (crypto-random-long*)))
  ([seed] (host-object* "java.util.Random" [(atom (random-scramble (long seed))) (atom nil)])))
(defn- random-set-seed [r seed]
  (let [[s g] (host-payload* r)] (reset! s (random-scramble (long seed))) (reset! g nil)))
(defn- random-bits [r n]
  (unchecked-int (bit-shift-right
                  (swap! (nth (host-payload* r) 0)
                         (fn [s] (bit-and (unchecked-add (unchecked-multiply s 0x5DEECE66D) 0xB) random-mask)))
                  (- 48 n))))
(defn- random-int
  ([r] (random-bits r 32))
  ([r bound]
   (when-not (pos? bound) (throw (IllegalArgumentException. "bound must be positive")))
   (let [x (random-bits r 31)]
     (if (zero? (bit-and bound (dec bound)))
       (bit-shift-right (* bound x) 31)
       (loop [u x]
         (let [v (rem u bound)]
           (if (> (+ (- u v) (dec bound)) Integer/MAX_VALUE) (recur (random-bits r 31)) v))))))
  ([r origin bound]
   (when-not (< origin bound) (throw (IllegalArgumentException. "bound must be greater than origin")))
   (let [n (- bound origin) x (random-bits r 32)]
     (cond (zero? (bit-and n (dec n))) (+ origin (bit-and x (dec n)))
           (<= n Integer/MAX_VALUE)
           (loop [u (bit-shift-right (bit-and x 0xFFFFFFFF) 1)]
             (let [v (rem u n)]
               (if (> (+ (- u v) (dec n)) Integer/MAX_VALUE)
                 (recur (bit-shift-right (bit-and (random-bits r 32) 0xFFFFFFFF) 1))
                 (+ origin v))))
           :else (loop [x x] (if (and (<= origin x) (< x bound)) x (recur (random-bits r 32))))))))
(defn- random-long [r]
  (let [high (random-bits r 32)] (unchecked-add (bit-shift-left high 32) (random-bits r 32))))
(defn- random-double [r]
  (let [high (random-bits r 26)]
    (* (double (+ (bit-shift-left high 27) (random-bits r 27))) 1.1102230246251565E-16)))
(defn- random-float [r] (/ (random-bits r 24) 16777216.0))
(defn- random-boolean [r] (not (zero? (random-bits r 1))))
(defn- random-gaussian [r]
  (let [kept (nth (host-payload* r) 1)]
    (if-let [g @kept]
      (do (reset! kept nil) g)
      (loop []
        (let [x (- (* 2.0 (random-double r)) 1.0)
              y (- (* 2.0 (random-double r)) 1.0)
              s (+ (* x x) (* y y))]
          (if (or (>= s 1.0) (zero? s))
            (recur)
            (let [m (Math/sqrt (/ (* -2.0 (StrictMath/log s)) s))]
              (reset! kept (* y m))
              (* x m))))))))
(defn- random-bytes [r b]
  (let [n (alength b)]
    (loop [i 0 x 0]
      (when (< i n)
        (let [x (if (zero? (rem i 4)) (random-bits r 32) x)]
          (aset b i (unchecked-byte x))
          (recur (inc i) (bit-shift-right x 8)))))))

;; java.util.Base64

(def ^:private base64-std "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")
(def ^:private base64-url "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_")
(defn- base64-encoder ([] (base64-encoder false true)) ([url? pad?] (host-object* "java.util.Base64$Encoder" [url? pad?])))
(defn- base64-url-encoder [] (base64-encoder true true))
(defn- base64-unpadded [e] (base64-encoder (nth (host-payload* e) 0) false))
(defn- base64-encode-str [e b]
  (let [[url? pad?] (host-payload* e)
        alphabet (if url? base64-url base64-std)
        n (alength b)
        sb (string-builder*)
        at (fn [i] (bit-and (aget b i) 0xff))
        put (fn [x] (sb-append* sb (nth alphabet (bit-and x 63))))]
    (loop [i 0]
      (when (< i n)
        (let [left (- n i)
              x (bit-or (bit-shift-left (at i) 16)
                        (if (> left 1) (bit-shift-left (at (+ i 1)) 8) 0)
                        (if (> left 2) (at (+ i 2)) 0))]
          (put (bit-shift-right x 18))
          (put (bit-shift-right x 12))
          (if (> left 1) (put (bit-shift-right x 6)) (when pad? (sb-append* sb \=)))
          (if (> left 2) (put x) (when pad? (sb-append* sb \=)))
          (recur (+ i 3)))))
    (str sb)))
(defn- base64-encode [e b] (string-bytes* (base64-encode-str e b)))
(defn- base64-table [alphabet]
  (into {(int \=) -2} (map-indexed (fn [i c] [(int c) i]) alphabet)))
(def ^:private base64-tables (delay [(base64-table base64-std) (base64-table base64-url)]))
(defn- base64-decoder [] (host-object* "java.util.Base64$Decoder" 0))
(defn- base64-url-decoder [] (host-object* "java.util.Base64$Decoder" 1))
(defn- base64-fail [& more] (throw (IllegalArgumentException. (apply str more))))
(defn- base64-decode
  "Base64.Decoder.decode0, with its messages."
  [d x]
  (let [table (nth @base64-tables (host-payload* d))
        src (if (string? x) (string-bytes* x "ISO-8859-1") x)
        sl (alength src)
        out (sink* (inc (* 3 (quot sl 4))) false)
        emit (fn [x] (write-byte* out (bit-and x 0xff)))]
    (cond
      (zero? sl) (byte-array 0)
      (< sl 2) (base64-fail "Input byte[] should at least have 2 bytes for base64 bytes")
      :else
      (let [[sp shift bits]
            (loop [sp 0 bits 0 shift 18]
              (if (>= sp sl)
                [sp shift bits]
                (let [raw (aget src sp) sp (inc sp) b (get table raw -1)]
                  (cond
                    (= b -2) (if (or (and (= shift 6) (or (= sp sl) (not= (int \=) (aget src sp)))) (= shift 18))
                               (base64-fail "Input byte array has wrong 4-byte ending unit")
                               [(if (= shift 6) (inc sp) sp) shift bits])
                    (neg? b) (base64-fail "Illegal base64 character " (if (neg? raw) "-" "") (format "%x" (abs raw)))
                    :else (let [bits (bit-or bits (bit-shift-left b shift)) shift (- shift 6)]
                            (if (neg? shift)
                              (do (emit (bit-shift-right bits 16)) (emit (bit-shift-right bits 8)) (emit bits)
                                  (recur sp 0 18))
                              (recur sp bits shift)))))))]
        (case shift
          6 (emit (bit-shift-right bits 16))
          0 (do (emit (bit-shift-right bits 16)) (emit (bit-shift-right bits 8)))
          12 (base64-fail "Last unit does not have enough valid bits")
          nil)
        (when (< sp sl) (base64-fail "Input byte array has incorrect ending byte at " sp))
        (sink-bytes* out)))))

(java-class* java.util.Base64
  {:static {getEncoder base64-encoder getUrlEncoder base64-url-encoder getDecoder base64-decoder getUrlDecoder base64-url-decoder}})
(java-class* java.util.Base64$Encoder
  {:methods {encode base64-encode encodeToString base64-encode-str withoutPadding base64-unpadded}})
(java-class* java.util.Base64$Decoder {:methods {decode base64-decode}})

;; java.util.UUID's other getters

(defn- uuid-version [u] (bit-and (bit-shift-right (uuid-msb* u) 12) 15))
(defn- uuid-variant [u]
  (let [l (uuid-lsb* u)]
    (bit-and (unsigned-bit-shift-right l (- 64 (unsigned-bit-shift-right l 62))) (bit-shift-right l 63))))
(java-class* java.util.UUID {:instance uuid? :methods {version uuid-version variant uuid-variant}})

;; java.util's mutable maps: an atom of a persistent one, sorted or not

(defn- jmap-seq [m] (seq @m))
(defn- jmap-put [m k v] (get (nth (swap-vals! m assoc k v) 0) k))
(defn- jmap-put-new [m k v]
  (let [[old] (swap-vals! m (fn [m] (if (some? (get m k)) m (assoc m k v))))] (get old k)))
(defn- jmap-remove [m k] (get (nth (swap-vals! m dissoc k) 0) k))
(defn- jmap-put-all [m other] (swap! m into (seq other)) nil)
(defn- jmap-clear [m] (swap! m empty) nil)
(deftype HashMap [m]
  clojure.lang.ILookup (valAt [_ k] (get @m k)) (valAt [_ k nf] (get @m k nf))
  clojure.lang.Counted (count [_] (count @m))
  clojure.lang.Seqable (seq [_] (jmap-seq m))
  Object (toString [_] (str "{" (clojure.string/join ", " (map (fn [e] (str (key e) "=" (val e))) @m)) "}"))
  (equals [_ o] (= @m (into {} (seq o)))) (hashCode [_] (java-hash* @m)))
(deftype ConcurrentHashMap [m]
  clojure.lang.ILookup (valAt [_ k] (get @m k)) (valAt [_ k nf] (get @m k nf))
  clojure.lang.Counted (count [_] (count @m))
  clojure.lang.Seqable (seq [_] (jmap-seq m))
  Object (toString [_] (str "{" (clojure.string/join ", " (map (fn [e] (str (key e) "=" (val e))) @m)) "}"))
  (equals [_ o] (= @m (into {} (seq o)))) (hashCode [_] (java-hash* @m)))
(deftype ConcurrentSkipListMap [m]
  clojure.lang.ILookup (valAt [_ k] (get @m k)) (valAt [_ k nf] (get @m k nf))
  clojure.lang.Counted (count [_] (count @m))
  clojure.lang.Seqable (seq [_] (jmap-seq m))
  Object (toString [_] (str "{" (clojure.string/join ", " (map (fn [e] (str (key e) "=" (val e))) @m)) "}"))
  (equals [_ o] (= @m (into {} (seq o)))) (hashCode [_] (java-hash* @m)))
(defn- new-hash-map ([] (HashMap. (atom {}))) ([x] (HashMap. (atom (if (number? x) {} (into {} (seq x)))))) ([_ _] (new-hash-map)))
(defn- new-chm ([] (ConcurrentHashMap. (atom {}))) ([x] (ConcurrentHashMap. (atom (if (number? x) {} (into {} (seq x)))))))
(defn- new-cslm
  ([] (ConcurrentSkipListMap. (atom (sorted-map))))
  ([x] (ConcurrentSkipListMap. (atom (if (fn? x) (sorted-map-by x) (into (sorted-map) (seq x)))))))
(defn- jm-put [x k v] (jmap-put (.-m x) k v))
(defn- jm-put-new [x k v] (jmap-put-new (.-m x) k v))
(defn- jm-get-or [x k d] (get x k d))
(defn- jm-remove [x k] (jmap-remove (.-m x) k))
(defn- jm-clear [x] (jmap-clear (.-m x)))
(defn- jm-put-all [x other] (jmap-put-all (.-m x) other))
(defn- jm-has [x k] (contains? @(.-m x) k))
(defn- jm-keys [x] (or (keys @(.-m x)) ()))
(defn- jm-vals [x] (or (vals @(.-m x)) ()))
(defn- jm-entries [x] (or (seq @(.-m x)) ()))
(java-class* java.util.HashMap
  {:type HashMap :new new-hash-map
   :methods {put jm-put putIfAbsent jm-put-new getOrDefault jm-get-or remove jm-remove clear jm-clear putAll jm-put-all
             containsKey jm-has keySet jm-keys values jm-vals entrySet jm-entries}})
(java-class* java.util.concurrent.ConcurrentHashMap
  {:type ConcurrentHashMap :new new-chm
   :methods {put jm-put putIfAbsent jm-put-new getOrDefault jm-get-or remove jm-remove clear jm-clear putAll jm-put-all
             containsKey jm-has keySet jm-keys values jm-vals entrySet jm-entries}})
(java-class* java.util.concurrent.ConcurrentSkipListMap
  {:type ConcurrentSkipListMap :new new-cslm
   :methods {put jm-put putIfAbsent jm-put-new getOrDefault jm-get-or remove jm-remove clear jm-clear putAll jm-put-all
             containsKey jm-has keySet jm-keys values jm-vals entrySet jm-entries}})

;; java.nio.file.Files, java.io.RandomAccessFile

(def ^:private replace-existing (symbol "REPLACE_EXISTING"))
(def ^:private copy-attributes (symbol "COPY_ATTRIBUTES"))
(def ^:private atomic-move (symbol "ATOMIC_MOVE"))
(def ^:private open-append (symbol "APPEND"))
(def ^:private open-create (symbol "CREATE"))
(def ^:private open-truncate (symbol "TRUNCATE_EXISTING"))
(def ^:private open-write (symbol "WRITE"))
(defn- files-copy [from to options]
  (cond (not (file-exists?* from)) (throw (make-exception* "java.nio.file.NoSuchFileException" (str from) nil))
        (and (file-exists?* to) (not (some #{replace-existing} options)))
        (throw (make-exception* "java.nio.file.FileAlreadyExistsException" (str to) nil))
        (file-directory?* from) (do (file-mkdir* to) to)
        :else (do (with-open [in (open-file* from 0) out (open-file* to 1)] (clojure.java.io/copy in out)) to)))
(defn- files-write [file data options]
  (with-open [out (open-file* file (if (some #{open-append} options) 2 1))]
    (write-bytes* out data 0 (alength data)))
  file)
(defn- files-exists [f _options] (file-exists?* f))
(defn- files-move
  "Files/move: a rename, which replaces the target only with
  REPLACE_EXISTING or ATOMIC_MOVE (a POSIX rename replaces it)."
  [from to options]
  (cond (not (file-exists?* from)) (throw (make-exception* "java.nio.file.NoSuchFileException" (str from) nil))
        (and (file-exists?* to) (not (some #{replace-existing atomic-move} options)))
        (throw (make-exception* "java.nio.file.FileAlreadyExistsException" (str to) nil))
        (file-rename* from to) to
        :else (throw (make-exception* "java.nio.file.FileSystemException" (str from " -> " to) nil))))
(defn- files-symlink? [f] (file-stat* 8 f))
(java-class* java.nio.file.Files {:static {copy files-copy write files-write exists files-exists move files-move
                                           isSymbolicLink files-symlink?}})
(java-class* java.nio.file.StandardCopyOption
  {:static {REPLACE_EXISTING replace-existing COPY_ATTRIBUTES copy-attributes ATOMIC_MOVE atomic-move}})
(java-class* java.nio.file.StandardOpenOption
  {:static {APPEND open-append CREATE open-create TRUNCATE_EXISTING open-truncate WRITE open-write}})
(defn- raf? [x] (= :random-access (stream-kind* x)))
(java-class* java.io.RandomAccessFile
  {:instance raf? :new raf-open* :methods {seek raf-seek* getFilePointer raf-pointer*}})

(java-class* java.util.concurrent.CountDownLatch
  {:new new-latch :methods {await latch-await countDown latch-down getCount latch-count}})
(java-class* java.util.concurrent.TimeUnit
  {:static {NANOSECONDS unit-ns MICROSECONDS unit-us MILLISECONDS unit-ms SECONDS unit-s MINUTES unit-min
            HOURS unit-h DAYS unit-d}
   :methods {toNanos unit-to-ns toMicros unit-to-us toMillis unit-to-ms toSeconds unit-to-s toMinutes unit-to-min
             toHours unit-to-h toDays unit-to-d convert unit-convert sleep unit-sleep}})
(java-class* java.util.concurrent.atomic.AtomicLong
  {:new new-atomic-long
   :methods {get cell-get set cell-set getAndSet cell-get-set compareAndSet number-cas
             incrementAndGet long-inc decrementAndGet long-dec addAndGet long-add
             getAndIncrement long-get-inc getAndDecrement long-get-dec getAndAdd long-get-add
             longValue cell-get intValue cell-get}})
(java-class* java.util.concurrent.atomic.AtomicInteger
  {:new new-atomic-int
   :methods {get cell-get set cell-set getAndSet cell-get-set compareAndSet number-cas
             incrementAndGet int-inc decrementAndGet int-dec addAndGet int-add
             getAndIncrement int-get-inc getAndDecrement int-get-dec getAndAdd int-get-add
             longValue cell-get intValue cell-get}})
(java-class* java.util.concurrent.atomic.AtomicBoolean
  {:new new-atomic-bool :methods {get cell-get set cell-set getAndSet cell-get-set compareAndSet number-cas}})
(java-class* java.util.concurrent.atomic.AtomicReference
  {:new new-atomic-ref
   :methods {get cell-get set cell-set getAndSet cell-get-set compareAndSet ref-cas
             updateAndGet cell-update getAndUpdate cell-get-update}})
(java-class* java.util.Random
  {:new new-random
   :methods {nextInt random-int nextLong random-long nextDouble random-double nextFloat random-float
             nextBoolean random-boolean nextGaussian random-gaussian nextBytes random-bytes setSeed random-set-seed}})

;; vars, atoms and namespaces keep no metadata at run time: these give what it
;; would become (privacy, docs and the like are the compiler's, from the source)
(defn alter-meta!
  "A deftype or reify with clojure.lang.IReference changes its own metadata;
  of others it is not kept (see the README)."
  [r f & args]
  (if (has-imethod?* r 'alterMeta) (.alterMeta r f args) (apply f (meta r) args)))
(defn reset-meta! [r m] (if (has-imethod?* r 'resetMeta) (.resetMeta r m) m))

(defn ident? [x] (or (keyword? x) (symbol? x)))
(defn simple-ident? [x] (and (ident? x) (nil? (namespace x))))
(defn qualified-ident? [x] (boolean (and (ident? x) (namespace x) true)))
(defn simple-symbol? [x] (and (symbol? x) (nil? (namespace x))))
(defn qualified-symbol? [x] (boolean (and (symbol? x) (namespace x) true)))
(defn simple-keyword? [x] (and (keyword? x) (nil? (namespace x))))
(defn qualified-keyword? [x] (boolean (and (keyword? x) (namespace x) true)))

(defn eduction
  "The items of coll through the transducers, as a sequence (Clojure's is a
  reducible that runs them again each time)."
  [& xforms]
  (sequence (apply comp (drop-last 1 xforms)) (last xforms)))
(defn ->Eduction [xform coll] (sequence xform coll))

;; ------------------------------------------ java.util lists, queues, locks
;;
;; ArrayList, LinkedBlockingQueue, PriorityQueue (the JDK's heap, so equal
;; elements leave in the order they do there), ReentrantLock (a monitor),
;; WeakHashMap (a HashMap that forgets everything past 4096 entries: what
;; a weak map may do anyway), Properties.

(defn- list-index! [n i]
  (when-not (< -1 i n) (throw (IndexOutOfBoundsException. (str "Index " i " out of bounds for length " n)))))
(deftype ArrayList [v]
  clojure.lang.Counted (count [_] (count @v))
  clojure.lang.Indexed (nth [_ i] (nth @v i)) (nth [_ i nf] (nth @v i nf))
  clojure.lang.Seqable (seq [_] (seq @v))
  Object (toString [_] (str "[" (clojure.string/join ", " (map str @v)) "]"))
  (equals [_ o] (and (sequential? o) (= @v (vec o)))) (hashCode [_] (java-hash* @v)))
(defn- new-array-list ([] (->ArrayList (volatile! []))) ([x] (->ArrayList (volatile! (if (number? x) [] (vec x))))))
(defn- al-add ([l x] (vswap! (.-v l) conj x) true)
  ([l i x] (let [v @(.-v l)] (when-not (<= 0 i (count v)) (list-index! (count v) i))
             (vreset! (.-v l) (into (conj (subvec v 0 i) x) (subvec v i))) nil)))
(defn- al-get [l i] (list-index! (count @(.-v l)) i) (nth @(.-v l) i))
(defn- al-set [l i x] (list-index! (count @(.-v l)) i) (let [old (nth @(.-v l) i)] (vswap! (.-v l) assoc i x) old))
(defn- al-size [l] (count @(.-v l)))
(defn- al-empty? [l] (empty? @(.-v l)))
(defn- al-clear [l] (vreset! (.-v l) []) nil)
(defn- al-add-all [l xs] (let [n (count @(.-v l))] (vswap! (.-v l) into xs) (not= n (count @(.-v l)))))
(defn- al-remove [l i] (let [v @(.-v l)] (list-index! (count v) i)
                         (vreset! (.-v l) (into (subvec v 0 i) (subvec v (inc i)))) (nth v i)))
(defn- al-contains [l x] (boolean (some #(= x %) @(.-v l))))
(defn- al-to-array [l] (object-array @(.-v l)))
(java-class* java.util.ArrayList
  {:type ArrayList :new new-array-list
   :methods {add al-add get al-get set al-set size al-size isEmpty al-empty? clear al-clear addAll al-add-all
             remove al-remove contains al-contains toArray al-to-array}})
;; a list of its own is an ArrayList here
(java-class* java.util.LinkedList {:type ArrayList :new new-array-list})

;; ------------------------------------------- statics of clojure.lang and java.util

(defn- array-map-with-check
  "PersistentArrayMap/createWithCheck: the map of an array of keys and values,
  which must all differ"
  [arr]
  (let [kvs (vec arr)]
    (loop [i 0 seen #{}]
      (when (< i (count kvs))
        (let [k (kvs i)]
          (when (contains? seen k) (throw (IllegalArgumentException. (str "Duplicate key: " k))))
          (recur (+ i 2) (conj seen k)))))
    (apply array-map kvs)))
(defn- hash-set-with-check [items]
  (loop [s (transient #{}) xs (seq items)]
    (if xs
      (let [x (first xs)]
        (when (contains? s x) (throw (IllegalArgumentException. (str "Duplicate key: " x))))
        (recur (conj! s x) (next xs)))
      (persistent! s))))
(defn- rt-map [arr] (apply hash-map (seq arr)))
(def ^:private id-counter (atom 0))
(defn- rt-next-id [] (swap! id-counter inc))
(defn- list-create [coll] (apply list coll))
(defn- reduce-bigint [b] (if (and (<= Long/MIN_VALUE b) (<= b Long/MAX_VALUE)) (long b) b))
(defn- numbers-inc [x] (inc x))
(defn- numbers-dec [x] (dec x))
(java-class* clojure.lang.PersistentArrayMap {:static {createWithCheck array-map-with-check}})
(java-class* clojure.lang.PersistentHashSet {:static {createWithCheck hash-set-with-check}})
(java-class* clojure.lang.PersistentList {:static {create list-create}})
(defn- rt-iter [coll] (.iterator (or coll [])))
(java-class* clojure.lang.RT {:static {map rt-map nextID rt-next-id iter rt-iter get get}})
(java-class* clojure.lang.Util {:static {equiv =}})
;; GraalVM's workaround for locking, as SCI calls it
(defn- lockfix-lock [lockee f] (locking lockee (f)))
(java-class* borkdude.graal.LockFix {:static {lock lockfix-lock}})

(defn- imap-cons
  "(conj m x) of a map type's own: x a map entry, a vector pair or a map"
  [m o]
  (cond (map-entry? o) (assoc m (key o) (val o))
        (vector? o) (if (= 2 (count o))
                      (assoc m (nth o 0) (nth o 1))
                      (throw (IllegalArgumentException. "Vector arg to map conj must be a pair")))
        :else (reduce (fn [m e] (assoc m (key e) (val e))) m (seq o))))

(defn bounded-count
  "If coll is counted? returns its count, else will count at most the first n
  elements of coll using its seq"
  [n coll]
  (if (counted? coll)
    (count coll)
    (loop [i 0 s (seq coll)]
      (if (and s (< i n)) (recur (inc i) (next s)) i))))

;; java.lang.Class: a class is its name here (or a type)
(defn- class-component-type [c]
  (get '{bytes byte shorts short ints int longs long floats float doubles double booleans boolean
         chars char objects java.lang.Object} c))
(defn- class-primitive? [c] (contains? '#{byte short int long float double boolean char void} c))
(defn- class-array? [c] (some? (class-component-type c)))
(defn- class-get-name [c] (if (symbol? c) (name c) (str c)))
(defn- class-simple-name [c] (let [s (class-get-name c) i (last-index-of-2* s ".")] (if i (subs s (inc i)) s)))
(defn- class-is-instance [c x] (instance? c x))
(defn- class-constructors [_c] (object-array 0))
(java-class* java.lang.Class
  {:instance class?
   :methods {getComponentType class-component-type isPrimitive class-primitive? isArray class-array?
             getName class-get-name getSimpleName class-simple-name isInstance class-is-instance
             getConstructors class-constructors}})

;; clojure.lang.Var: its namespace (a symbol here) and its name
(defn- var-ns [v] (symbol (namespace (var-sym* v))))
(defn- var-name-sym [v] (symbol (name (var-sym* v))))
(java-class* clojure.lang.Var {:instance var? :methods {ns var-ns sym var-name-sym}})

;; clojure.lang.LineNumberingPushbackReader: no reader here is one, so
;; nothing is an instance (code still names its methods)
(defn- no-line-number [_r] 1)
(defn- line-numbering-reader? [_x] false)
(java-class* clojure.lang.LineNumberingPushbackReader
  {:instance line-numbering-reader? :methods {getLineNumber no-line-number getColumnNumber no-line-number}})
(java-class* clojure.lang.BigInt {:static {fromBigInteger bigint}})
(defn- numbers-unchecked-inc [x] (unchecked-inc x))
(defn- numbers-unchecked-dec [x] (unchecked-dec x))
(defn- numbers-neg? [x] (neg? x))
(defn- numbers-pos? [x] (pos? x))
(defn- numbers-zero? [x] (zero? x))
(java-class* clojure.lang.Numbers {:static {reduceBigInt reduce-bigint inc numbers-inc dec numbers-dec
                                            isNeg numbers-neg? isPos numbers-pos? isZero numbers-zero?
                                            add + minus - multiply * remainder rem equiv ==
                                            lt < lte <= gt > gte >=
                                            unchecked_add unchecked-add unchecked_minus unchecked-subtract
                                            unchecked_multiply unchecked-multiply
                                            unchecked_inc numbers-unchecked-inc unchecked_dec numbers-unchecked-dec}})
;; a map is as safe to share as its own synchronization makes it: the
;; JDK's maps here are their prelude types, which lock
(defn- synchronized-map [m] m)
(java-class* java.util.Collections {:static {synchronizedMap synchronized-map}})

(defn clojure.string/last-index-of
  "Return last index of value (string or char) in s, optionally searching
  backward from from-index. Return nil if value not found."
  ([s value] (last-index-of-2* s value))
  ([s value from-index]
   (let [r (method-last-index-of* (str s) (if (char? value) value (str value)) from-index)]
     (when-not (neg? r) r))))

(defn make-array
  "An array of the primitive type (Integer/TYPE, ...) or of objects; with more
  dimensions, of arrays (as a function: a call of make-array is a macro)"
  ([type n]
   (case type
     byte (byte-array n) short (short-array n) int (int-array n) long (long-array n)
     float (float-array n) double (double-array n) boolean (boolean-array n) char (char-array n)
     (object-array n)))
  ([type n & dims] (object-array (mapv (fn [_] (apply make-array type dims)) (range n)))))

(defn long-to-string*
  "Long/toString, Integer/toString: in a radix of 2 to 36, digits in lower case"
  ([n] (str n))
  ([n radix]
   (let [radix (if (<= 2 radix 36) radix 10)]
     (if (zero? n)
       "0"
       (loop [x (if (neg? n) (- (bigint n)) n) acc ()]
         (if (zero? x)
           (apply str (if (neg? n) (cons \- acc) acc))
           (recur (quot x radix) (cons (nth "0123456789abcdefghijklmnopqrstuvwxyz" (int (rem x radix))) acc))))))))

;; no java.io.Console here: code reading a password falls back to *in*
(defn system-console* [] nil)
(defn writer-println*
  ([w] (.write w "\n") nil)
  ([w x] (.write w (str x)) (.write w "\n") nil))

(defn- hash-map-with-check [arr]
  (let [kvs (vec arr)]
    (loop [i 0 seen #{}]
      (when (< i (count kvs))
        (let [k (kvs i)]
          (when (contains? seen k) (throw (IllegalArgumentException. (str "Duplicate key: " k))))
          (recur (+ i 2) (conj seen k)))))
    (apply hash-map kvs)))
(java-class* clojure.lang.PersistentHashMap {:static {createWithCheck hash-map-with-check}})
;; APersistentMap's statics, for maps a type keeps inside: hasheq, Java's
;; hashCode (key ^ value of each entry), and Java's equals
(defn- map-hasheq [m] (hash-unordered-coll m))
(defn- map-hash [m] (reduce-kv (fn [h k v] (unchecked-add-int h (bit-xor (java-hash* k) (java-hash* v)))) 0 m))
(defn- map-equals [m o]
  (and (map? o) (= (count m) (count o))
       (every? (fn [[k v]] (and (contains? o k) (= v (get o k)))) m)))
(java-class* clojure.lang.APersistentMap {:static {mapHasheq map-hasheq mapHash map-hash mapEquals map-equals}})

(defn sb-delete-char-at* [sb i]
  (let [s (str sb)]
    (when-not (< -1 i (count s))
      (throw (StringIndexOutOfBoundsException. (str "index " i ",length " (count s)))))
    (.setLength sb 0)
    (.append sb (str (subs s 0 i) (subs s (inc i))))
    sb))

(deftype LinkedBlockingQueue [q]
  clojure.lang.Counted (count [_] (count @q))
  clojure.lang.Seqable (seq [_] (seq @q))
  Object (toString [_] (str "[" (clojure.string/join ", " (map str @q)) "]")))
(defn- new-lbq ([] (->LinkedBlockingQueue (atom clojure.lang.PersistentQueue/EMPTY))) ([_] (new-lbq)))
(defn- lbq-put [b x]
  (when (nil? x) (throw (NullPointerException.)))
  (let [q (.-q b)] (locking q (swap! q conj x) (monitor-notify-all* q)) nil))
(defn- lbq-offer ([b x] (lbq-put b x) true) ([b x _n _unit] (lbq-put b x) true))
(defn- lbq-pop! [q] (let [x (peek @q)] (swap! q pop) x))
(defn- lbq-poll
  ([b] (let [q (.-q b)] (locking q (when (seq @q) (lbq-pop! q)))))
  ([b n unit]
   (let [q (.-q b) end (+' (nano-time*) (unit-to-ns unit n))]
     (locking q
       (loop []
         (if (seq @q)
           (lbq-pop! q)
           (let [left (- end (nano-time*))]
             (when (pos? left)
               (monitor-wait* q (max 1 (quot left 1000000)))
               (recur)))))))))
(defn- lbq-take [b]
  (let [q (.-q b)]
    (locking q (loop [] (if (seq @q) (lbq-pop! q) (do (monitor-wait* q) (recur)))))))
(defn- lbq-peek [b] (peek @(.-q b)))
(defn- lbq-drain
  ([b to] (lbq-drain b to Integer/MAX_VALUE))
  ([b to n]
   (let [q (.-q b)
         xs (locking q (let [xs (vec (take n @q))] (swap! q #(nth (iterate pop %) (count xs))) xs))]
     (doseq [x xs] (.add to x))
     (count xs))))
(defn- lbq-size [b] (count @(.-q b)))
(defn- lbq-empty? [b] (empty? @(.-q b)))
(defn- lbq-clear [b] (reset! (.-q b) clojure.lang.PersistentQueue/EMPTY) nil)
(defn- lbq-to-array [b] (object-array (seq @(.-q b))))
(java-class* java.util.concurrent.LinkedBlockingQueue
  {:type LinkedBlockingQueue :new new-lbq
   :methods {put lbq-put offer lbq-offer add lbq-offer poll lbq-poll take lbq-take peek lbq-peek drainTo lbq-drain
             size lbq-size isEmpty lbq-empty? clear lbq-clear toArray lbq-to-array}})

;; java.util.PriorityQueue: siftUp and siftDown as the JDK writes them
(deftype PriorityQueue [h cmp]
  clojure.lang.Counted (count [_] (count @h))
  clojure.lang.Seqable (seq [_] (seq @h))
  Object (toString [_] (str "[" (clojure.string/join ", " (map str @h)) "]")))
(defn- new-pq
  ([] (->PriorityQueue (volatile! []) compare))
  ([x] (if (number? x) (new-pq) (->PriorityQueue (volatile! []) x)))
  ([_ cmp] (->PriorityQueue (volatile! []) (or cmp compare))))
(defn- pq-add [p x]
  (when (nil? x) (throw (NullPointerException.)))
  (let [cmp (.-cmp p)
        h (loop [h (conj @(.-h p) x) k (dec (count @(.-h p)))]
            (let [k (inc k)]                      ; where x is
              (if (pos? k)
                (let [parent (unsigned-bit-shift-right (dec k) 1) e (nth h parent)]
                  (if (>= (cmp x e) 0)
                    h
                    (recur (assoc h k e parent x) (dec parent))))
                h)))]
    (vreset! (.-h p) h)
    true))
(defn- pq-sift-down [h cmp x]
  (let [n (count h) half (unsigned-bit-shift-right n 1)]
    (loop [h h k 0]
      (if (< k half)
        (let [child (inc (* 2 k)) right (inc child)
              [child c] (if (and (< right n) (> (cmp (nth h child) (nth h right)) 0))
                          [right (nth h right)] [child (nth h child)])]
          (if (<= (cmp x c) 0)
            (assoc h k x)
            (recur (assoc h k c) child)))
        (assoc h k x)))))
(defn- pq-poll [p]
  (let [h @(.-h p)]
    (when (seq h)
      (let [result (nth h 0) last-x (peek h) h (pop h)]
        (vreset! (.-h p) (if (seq h) (pq-sift-down h (.-cmp p) last-x) h))
        result))))
(defn- pq-peek [p] (first @(.-h p)))
(defn- pq-size [p] (count @(.-h p)))
(defn- pq-empty? [p] (empty? @(.-h p)))
(defn- pq-clear [p] (vreset! (.-h p) []) nil)
(defn- pq-remove ([p] (or (pq-poll p) (throw (java.util.NoSuchElementException.)))))
(java-class* java.util.PriorityQueue
  {:type PriorityQueue :new new-pq
   :methods {add pq-add offer pq-add poll pq-poll peek pq-peek size pq-size isEmpty pq-empty? clear pq-clear
             remove pq-remove}})

(defn- new-reentrant-lock ([] (host-object* "java.util.concurrent.locks.ReentrantLock" (volatile! 0))) ([_] (new-reentrant-lock)))
(defn- rl-lock [l] (let [c (host-payload* l)] (monitor-enter c) (vswap! c inc) nil))
(defn- rl-unlock [l] (let [c (host-payload* l)] (vswap! c dec) (monitor-exit c) nil))
(java-class* java.util.concurrent.locks.ReentrantLock
  {:new new-reentrant-lock :methods {lock rl-lock unlock rl-unlock lockInterruptibly rl-lock}})

(defn- new-weak-hash-map ([] (->HashMap (atom {}))) ([_] (new-weak-hash-map)))
(defn- whm-put [x k v] (when (> (count @(.-m x)) 4096) (jmap-clear (.-m x))) (jmap-put (.-m x) k v))
(java-class* java.util.WeakHashMap
  {:type HashMap :new new-weak-hash-map
   :methods {put whm-put remove jm-remove clear jm-clear containsKey jm-has}})

(defn- new-properties [] (->HashMap (atom {})))
(defn- props-set [x k v] (jmap-put (.-m x) k v))
(defn- props-get ([x k] (get @(.-m x) k)) ([x k d] (get @(.-m x) k d)))
(java-class* java.util.Properties
  {:type HashMap :new new-properties
   :methods {setProperty props-set getProperty props-get put jm-put}})

;; ------------------------------------------ java.security, javax.crypto
;;
;; The JDK's classes over crypto.c's functions: MessageDigest, Mac,
;; SecretKeySpec, SecretKeyFactory with PBEKeySpec (PBKDF2), SecureRandom,
;; KeyPairGenerator (RSA), Cipher (Blowfish, RSA).

(defn- bytes-concat [chunks]
  (let [out (byte-array (reduce + 0 (map alength chunks)))]
    (reduce (fn [at ^bytes c] (System/arraycopy c 0 out at (alength c)) (+ at (alength c))) 0 chunks)
    out))
(defn- one-byte [b] (doto (byte-array 1) (aset-byte 0 (unchecked-byte b))))
(defn- chunk-of ([b] (if (number? b) (one-byte b) b)) ([b off len] (java.util.Arrays/copyOfRange b off (+ off len))))

(defn- digest-instance [alg]
  (crypto-digest* alg (byte-array 0))                    ; NoSuchAlgorithmException, as the JDK's
  (host-object* "java.security.MessageDigest" {:alg alg :chunks (volatile! [])}))
(defn- md-update ([m b] (vswap! (:chunks (host-payload* m)) conj (chunk-of b)) nil)
  ([m b off len] (vswap! (:chunks (host-payload* m)) conj (chunk-of b off len)) nil))
(defn- md-digest
  ([m] (let [{:keys [alg chunks]} (host-payload* m) d (crypto-digest* alg (bytes-concat @chunks))] (vreset! chunks []) d))
  ([m b] (md-update m b) (md-digest m)))
(defn- md-reset [m] (vreset! (:chunks (host-payload* m)) []) nil)
(defn- md-algorithm [m] (:alg (host-payload* m)))
(java-class* java.security.MessageDigest
  {:static {getInstance digest-instance isEqual crypto-equal?*}
   :methods {update md-update digest md-digest reset md-reset getAlgorithm md-algorithm}})

(defn- secret-key-spec ([key alg] (host-object* "javax.crypto.spec.SecretKeySpec" {:key (aclone key) :alg alg}))
  ([key off len alg] (secret-key-spec (chunk-of key off len) alg)))
(defn- key-encoded [k] (aclone (:key (host-payload* k))))
(defn- key-algorithm [k] (:alg (host-payload* k)))
(java-class* javax.crypto.spec.SecretKeySpec
  {:new secret-key-spec :methods {getEncoded key-encoded getAlgorithm key-algorithm}})

(defn- mac-instance [alg]
  (crypto-hmac* alg (byte-array 1) (byte-array 0))       ; NoSuchAlgorithmException, as the JDK's
  (host-object* "javax.crypto.Mac" {:alg alg :key (volatile! nil) :chunks (volatile! [])}))
(defn- mac-init [m k] (vreset! (:key (host-payload* m)) (key-encoded k)) (vreset! (:chunks (host-payload* m)) []) nil)
(defn- mac-update ([m b] (vswap! (:chunks (host-payload* m)) conj (chunk-of b)) nil)
  ([m b off len] (vswap! (:chunks (host-payload* m)) conj (chunk-of b off len)) nil))
(defn- mac-final
  ([m] (let [{:keys [alg key chunks]} (host-payload* m)]
         (when-not @key (throw (IllegalStateException. "MAC not initialized")))
         (let [d (crypto-hmac* alg @key (bytes-concat @chunks))] (vreset! chunks []) d)))
  ([m b] (mac-update m b) (mac-final m)))
(java-class* javax.crypto.Mac
  {:static {getInstance mac-instance}
   :methods {init mac-init update mac-update doFinal mac-final getAlgorithm md-algorithm}})

(defn- pbe-key-spec [chars salt iterations bits]
  (host-object* "javax.crypto.spec.PBEKeySpec" {:password (apply str chars) :salt salt :iterations iterations :bits bits}))
(java-class* javax.crypto.spec.PBEKeySpec {:new pbe-key-spec})
(defn- skf-instance [alg]
  (when-not (re-find #"(?i)^PBKDF2WithHmacSHA(1|224|256|384|512)$" alg)
    (throw (make-exception* "java.security.NoSuchAlgorithmException" (str alg " SecretKeyFactory not available") nil)))
  (host-object* "javax.crypto.SecretKeyFactory" {:alg alg}))
(defn- skf-generate [f spec]
  (let [{:keys [password salt iterations bits]} (host-payload* spec) alg (:alg (host-payload* f))]
    (secret-key-spec (crypto-pbkdf2* alg password salt iterations bits) alg)))
(java-class* javax.crypto.SecretKeyFactory
  {:static {getInstance skf-instance} :methods {generateSecret skf-generate getAlgorithm md-algorithm}})

(defn- new-secure-random ([] (host-object* "java.security.SecureRandom" nil)) ([_] (new-secure-random)))
(defn- sr-bytes [_ b] (let [r (crypto-random-bytes* (alength b))] (System/arraycopy r 0 b 0 (alength b)) nil))
(defn- sr-bounded
  "A uniform long in [0, bound), as RandomGenerator's bounded draws."
  [bound]
  (when-not (pos? bound) (throw (IllegalArgumentException. "bound must be positive")))
  (loop []
    (let [r (unsigned-bit-shift-right (crypto-random-long*) 1) v (rem r bound)]
      (if (neg? (+ (- r v) (dec bound))) (recur) v))))
(defn- sr-long ([_] (crypto-random-long*)) ([_ bound] (sr-bounded bound)) ([_ lo hi] (+ lo (sr-bounded (- hi lo)))))
(defn- sr-int ([_] (unchecked-int (crypto-random-long*))) ([_ bound] (int (sr-bounded bound)))
  ([_ lo hi] (int (+ lo (sr-bounded (- hi lo))))))
(defn- sr-double [_] (* (unsigned-bit-shift-right (crypto-random-long*) 11) 1.1102230246251565E-16))
(defn- sr-boolean [_] (neg? (crypto-random-long*)))
(java-class* java.security.SecureRandom
  {:new new-secure-random
   :methods {nextBytes sr-bytes nextLong sr-long nextInt sr-int nextDouble sr-double nextBoolean sr-boolean}})

;; RSA: KeyPairGenerator, the keys, and Cipher's RSA/ECB/NoPadding. A key is
;; a host object whose payload has its numbers: :n :e, and :d :p :q :dp :dq
;; :qinv of a private one.
(defn- unsigned-bytes
  "The non-negative BigInteger x in `len` bytes."
  [x len]
  (let [raw (.toByteArray x) n (alength raw) out (byte-array len) k (min n len)]
    (System/arraycopy raw (- n k) out (- len k) k)
    out))
(defn- rsa-power [x e n]
  (let [size (quot (+ 7 (.bitLength n)) 8)]
    (BigInteger. 1 (crypto-modpow* (unsigned-bytes x size) (.toByteArray e) (unsigned-bytes n size)))))
(defn- rsa-private
  "x^d mod n by the two primes, x blinded by a random number, so that the
  time tells nothing of either."
  [{:keys [n e p q dp dq qinv]} x]
  (let [r (.add (.mod (BigInteger. 1 (crypto-random-bytes* (quot (.bitLength n) 8))) (.subtract n (biginteger 2))) (biginteger 1))
        blind (.mod (.multiply x (rsa-power r e n)) n)
        m1 (rsa-power (.mod blind p) dp p)
        m2 (rsa-power (.mod blind q) dq q)
        h (.mod (.multiply qinv (.subtract m1 m2)) p)]
    (.mod (.multiply (.add m2 (.multiply h q)) (.modInverse r n)) n)))

(defn- rsa-key-spec [bits e] (host-object* "java.security.spec.RSAKeyGenParameterSpec" {:bits bits :e e}))
(def ^:private rsa-f0 (biginteger 3))
(def ^:private rsa-f4 (biginteger 65537))
(defn- rsa-spec-size [s] (:bits (host-payload* s)))
(defn- rsa-public-exponent [k] (:e (host-payload* k)))
(java-class* java.security.spec.RSAKeyGenParameterSpec
  {:new rsa-key-spec :static {F0 rsa-f0 F4 rsa-f4}
   :methods {getKeysize rsa-spec-size getPublicExponent rsa-public-exponent}})

(defn- rsa-modulus [k] (:n (host-payload* k)))
(defn- rsa-private-exponent [k] (:d (host-payload* k)))
(defn- rsa-prime-p [k] (:p (host-payload* k)))
(defn- rsa-prime-q [k] (:q (host-payload* k)))
(java-class* java.security.interfaces.RSAPublicKey
  {:methods {getModulus rsa-modulus getPublicExponent rsa-public-exponent getAlgorithm key-algorithm}})
(java-class* java.security.interfaces.RSAPrivateCrtKey
  {:methods {getModulus rsa-modulus getPublicExponent rsa-public-exponent getPrivateExponent rsa-private-exponent
             getPrimeP rsa-prime-p getPrimeQ rsa-prime-q getAlgorithm key-algorithm}})
(java-class* java.security.interfaces.RSAPrivateKey {})

(defn- new-key-pair [public private] (host-object* "java.security.KeyPair" {:public public :private private}))
(defn- key-pair-public [k] (:public (host-payload* k)))
(defn- key-pair-private [k] (:private (host-payload* k)))
(java-class* java.security.KeyPair {:new new-key-pair :methods {getPublic key-pair-public getPrivate key-pair-private}})

;; String.toLowerCase and toUpperCase: the same letters in every language but
;; the three that have rules of their own for i
(defn- check-case-locale [locale]
  (when (nil? locale) (throw (NullPointerException.)))
  (let [tag (str locale)]
    (when (and (contains? #{"tr" "az" "lt"} (subs tag 0 (min 2 (count tag))))
               (or (= 2 (count tag)) (contains? #{"-" "_"} (subs tag 2 3))))
      (throw (UnsupportedOperationException. (str "Letter case by the rules of the locale " tag))))))
(defn lower-case-in*
  ([s] (clojure.string/lower-case s))
  ([s locale] (check-case-locale locale) (clojure.string/lower-case s)))
(defn upper-case-in*
  ([s] (clojure.string/upper-case s))
  ([s locale] (check-case-locale locale) (clojure.string/upper-case s)))

(defn- kpg-instance [alg]
  (when (nil? alg) (throw (NullPointerException. "null algorithm name")))
  (when-not (= "RSA" (.toUpperCase alg))
    (throw (make-exception* "java.security.NoSuchAlgorithmException" (str alg " KeyPairGenerator not available") nil)))
  (host-object* "java.security.KeyPairGenerator" {:alg alg :spec (volatile! {:bits 3072 :e rsa-f4})}))
(defn- kpg-check [{:keys [bits e]} kind]
  (cond (< bits 512) (throw (make-exception* kind "RSA keys must be at least 512 bits long" nil))
        (> bits 16384) (throw (make-exception* kind "RSA keys must be no longer than 16384 bits" nil))
        (or (< (compare e rsa-f0) 0) (not (.testBit e 0)))
        (throw (make-exception* kind "Public exponent must be an odd number, 3 or larger" nil))))
(defn- kpg-initialize
  ([g x] (kpg-initialize g x nil))
  ([g x _random]
   (let [size? (number? x) spec (if size? {:bits x :e rsa-f4} (host-payload* x))]
     (kpg-check spec (if size? "java.security.InvalidParameterException" "java.security.InvalidAlgorithmParameterException"))
     (vreset! (:spec (host-payload* g)) spec)
     nil)))
(defn- kpg-generate [g]
  (let [{:keys [bits e]} @(:spec (host-payload* g))
        one (biginteger 1)
        half (quot (inc bits) 2)
        coprime (fn [x] (= one (.gcd (.subtract x one) e)))]
    (loop []
      (let [p (BigInteger. 1 (crypto-prime* half)) q (BigInteger. 1 (crypto-prime* (- bits half)))
            [p q] (if (neg? (compare p q)) [q p] [p q])]
        (if (and (> (.bitLength (.subtract p q)) (- half 100)) (coprime p) (coprime q))
          (let [n (.multiply p q) p1 (.subtract p one) q1 (.subtract q one)
                d (.modInverse e (.multiply (.divide p1 (.gcd p1 q1)) q1))]
            (new-key-pair
              (host-object* "java.security.interfaces.RSAPublicKey" {:alg "RSA" :n n :e e})
              (host-object* "java.security.interfaces.RSAPrivateCrtKey"
                            {:alg "RSA" :n n :e e :d d :p p :q q :dp (.mod d p1) :dq (.mod d q1) :qinv (.modInverse q p)})))
          (recur))))))
(java-class* java.security.KeyPairGenerator
  {:static {getInstance kpg-instance}
   :methods {initialize kpg-initialize generateKeyPair kpg-generate genKeyPair kpg-generate getAlgorithm key-algorithm}})

;; Cipher: Blowfish/ECB and RSA/ECB, whole messages (doFinal)
(def ^:private cipher-kinds
  {"BLOWFISH" [:blowfish true] "BLOWFISH/ECB/NOPADDING" [:blowfish false]
   "BLOWFISH/ECB/PKCS5PADDING" [:blowfish true] "RSA/ECB/NOPADDING" [:rsa false]})
(defn- cipher-instance [nm]
  (if-let [[kind pad?] (get cipher-kinds (some-> nm .toUpperCase))]
    (host-object* "javax.crypto.Cipher" {:alg nm :kind kind :pad? pad? :state (volatile! nil)})
    (throw (make-exception* "java.security.NoSuchAlgorithmException"
                            (if nm (str "Cannot find any provider supporting " nm) "null or empty transformation") nil))))
(defn- cipher-init
  ([c mode k] (cipher-init c mode k nil))
  ([c mode k _random]
   (let [{:keys [kind state]} (host-payload* c)
         bad-key (fn [why] (throw (make-exception* "java.security.InvalidKeyException" why nil)))]
     (when-not (<= 1 mode 2) (throw (UnsupportedOperationException. "only encryption and decryption are supported")))
     (when (nil? k) (bad-key "No installed provider supports this key: (null)"))
     (let [m (host-payload* k)]
       (vreset! state
                (if (= kind :rsa)
                  (if (:n m) {:encrypt? (= mode 1) :key m} (bad-key "No installed provider supports this key"))
                  (if (:key m)
                    {:encrypt? (= mode 1) :key (crypto-blowfish-key* (:key m))}
                    (bad-key "Wrong algorithm: Blowfish required")))))
     nil)))
(defn- rsa-run [m data]
  (let [size (quot (+ 7 (.bitLength (:n m))) 8)]
    (when (> (alength data) size)
      (throw (make-exception* "javax.crypto.IllegalBlockSizeException" (str "Data must not be longer than " size " bytes") nil)))
    (let [x (BigInteger. 1 data)]
      (when (>= (compare x (:n m)) 0)
        (throw (make-exception* "javax.crypto.BadPaddingException" "Message is larger than modulus" nil)))
      (unsigned-bytes (if (:d m) (rsa-private m x) (rsa-power x (:e m) (:n m))) size))))
(defn- blowfish-run [{:keys [encrypt? key]} pad? data]
  (cond
    (not pad?) (crypto-blowfish* encrypt? key data)
    encrypt? (let [n (alength data) left (- 8 (rem n 8)) out (byte-array (+ n left) (unchecked-byte left))]
               (System/arraycopy data 0 out 0 n)
               (crypto-blowfish* true key out))
    (zero? (alength data)) data
    (not (zero? (rem (alength data) 8)))
    (throw (make-exception* "javax.crypto.IllegalBlockSizeException"
                            "Input length must be multiple of 8 when decrypting with padded cipher" nil))
    :else (let [out (crypto-blowfish* false key data) n (alength out) left (long (aget out (dec n)))]
            (when-not (and (<= 1 left 8) (every? (fn [i] (= left (aget out i))) (range (- n left) n)))
              (throw (make-exception* "javax.crypto.BadPaddingException"
                                      "Given final block not properly padded. Such issues can arise if a bad key is used during decryption." nil)))
            (java.util.Arrays/copyOf out (- n left)))))
(defn- cipher-final
  ([c] (cipher-final c (byte-array 0)))
  ([c data]
   (let [{:keys [kind pad? state]} (host-payload* c) s @state]
     (when-not s (throw (IllegalStateException. "Cipher not initialized")))
     (if (= kind :rsa) (rsa-run (:key s) data) (blowfish-run s pad? data))))
  ([c data off len]
   (when (or (neg? off) (neg? len) (> (+ off len) (alength data)))
     (throw (IllegalArgumentException. "Bad arguments")))
   (cipher-final c (java.util.Arrays/copyOfRange data off (+ off len)))))
(defn- cipher-block-size [c] (if (= :rsa (:kind (host-payload* c))) 0 8))
(def ^:private cipher-encrypt 1)
(def ^:private cipher-decrypt 2)
(java-class* javax.crypto.Cipher
  {:static {getInstance cipher-instance ENCRYPT_MODE cipher-encrypt DECRYPT_MODE cipher-decrypt}
   :methods {init cipher-init doFinal cipher-final getAlgorithm key-algorithm getBlockSize cipher-block-size}})

(defn string-of-part*
  "new String(bytes or chars, offset, count)"
  ([a off len] (string-of-part* a off len nil))
  ([a off len cs]
   (when (or (neg? off) (neg? len) (> (+ off len) (alength a)))
     (throw (make-exception* "java.lang.StringIndexOutOfBoundsException"
                             (str "offset " off ", count " len ", length " (alength a)) nil)))
   (if (bytes? a)
     (let [part (java.util.Arrays/copyOfRange a off (+ off len))]
       (if cs (bytes->string* part cs) (bytes->string* part)))
     (apply str (map (fn [i] (aget a i)) (range off (+ off len)))))))

(defn equals-ignore-case* [a b]
  (when (nil? a) (throw (NullPointerException. "Cannot invoke \"String.equalsIgnoreCase(String)\" because the target is null")))
  (or (= a b)
      (and (string? b)
           (= (count a) (count b))
           (every? true? (map (fn [x y]
                                (or (= x y)
                                    (let [x (Character/toUpperCase x) y (Character/toUpperCase y)]
                                      (or (= x y) (= (Character/toLowerCase x) (Character/toLowerCase y))))))
                              a b)))))

;; Runtime.addShutdownHook takes a thread not yet started
(def ^:private runtime-hooks (atom {}))
(defn runtime-add-hook* [_runtime thread]
  (when (nil? thread) (throw (NullPointerException.)))
  (locking runtime-hooks
    (when (contains? @runtime-hooks thread) (throw (IllegalArgumentException. "Hook previously registered")))
    (let [hook (add-shutdown-hook* (fn [] (.start thread) (.join thread)))]
      (swap! runtime-hooks assoc thread hook)
      nil)))
(defn runtime-remove-hook* [_runtime thread]
  (locking runtime-hooks
    (if-let [hook (get @runtime-hooks thread)]
      (do (swap! runtime-hooks dissoc thread) (remove-shutdown-hook* hook))
      false)))

(defn num-divide-and-remainder* [a b] (object-array [(num-divide* a b) (num-remainder* a b)]))

(defn num-to-biginteger-exact* [d]
  (let [i (num-to-biginteger* d)]
    (if (zero? (compare (bigdec i) d)) i (throw (ArithmeticException. "Rounding necessary")))))
(defn num-long-value-exact* [x]
  (if (decimal? x)
    (let [i (num-to-biginteger-exact* x)]
      (if (<= Long/MIN_VALUE i Long/MAX_VALUE) (long i) (throw (ArithmeticException. "Overflow"))))
    (if (<= Long/MIN_VALUE x Long/MAX_VALUE) (long x) (throw (ArithmeticException. "BigInteger out of long range")))))
(defn num-int-value-exact* [x]
  (let [n (num-long-value-exact* x)]
    (if (<= Integer/MIN_VALUE n Integer/MAX_VALUE)
      (int n)
      (throw (ArithmeticException. (if (decimal? x) "Overflow" "BigInteger out of int range"))))))

(defn class-for-name*
  "Class/forName of a name that is not a literal: `known` has the names of the
  classes there are, but for the exceptions."
  [nm known]
  (if (or (contains? known nm) (exception-class?* nm)) (symbol nm) (throw (ClassNotFoundException. nm))))

(defn class-simple-name*
  "Class.getSimpleName of what (class x) gives: a symbol, or a type."
  [c]
  (last (clojure.string/split (str c) #"[.$]")))

(defn start-virtual-thread*
  "Thread/startVirtualThread: there are no virtual threads, so a daemon
  platform thread, started."
  [f]
  (doto (Thread. f) (.setDaemon true) (.start)))

;; java.lang.ThreadLocal: values in the thread's own map (thread-locals*), so
;; they go with the thread
(deftype ThreadLocal [init])
(defn- new-thread-local [] (->ThreadLocal nil))
(defn- thread-local-with [supplier] (->ThreadLocal supplier))
(defn- tl-set [l v] (set-thread-locals!* (assoc (or (thread-locals*) {}) l v)) nil)
(defn- tl-get [l]
  (let [m (thread-locals*)]
    (if (contains? m l)
      (get m l)
      (let [v (when-let [s (.-init l)] (if (fn? s) (s) (.get s)))]
        (tl-set l v)
        v))))
(defn- tl-remove [l] (set-thread-locals!* (dissoc (or (thread-locals*) {}) l)) nil)
(java-class* java.lang.ThreadLocal
  {:type ThreadLocal :new new-thread-local :static {withInitial thread-local-with}
   :methods {get tl-get set tl-set remove tl-remove}})

;; ------------------------------------------------- owners (cclojure.c)
;; unique and shared ownership of what the collector does not free: C
;; memory, C handles, anything a deleter releases. A unique owner is closed
;; at the end of its scope by with-open; a shared one runs its deleter when
;; the last owner closes. An owner holding nil is empty: nothing to delete.

(deftype UniquePtr [cell deleter]
  clojure.lang.IDeref (deref [_] @cell)
  java.lang.AutoCloseable
  (close [_] (let [v (nth (reset-vals! cell nil) 0)] (when (some? v) (deleter v)) nil)))

(defn- owner-deleter* [deleter]
  (or deleter (fn [p] (cclojure.c/free p))))

(defn cclojure.c/unique
  "The only owner of x: closing it calls (deleter x), by default c/free."
  ([x] (cclojure.c/unique x nil))
  ([x deleter] (->UniquePtr (atom x) (owner-deleter* deleter))))

(defn- unique-arg* [u fname]
  (if (instance? UniquePtr u) u
      (throw (IllegalArgumentException. (str "cclojure.c/" fname ": not a unique owner: " (pr-str u))))))

(defn cclojure.c/disown!
  "Gives up what u owns without deleting it, and returns it; u is empty."
  [u] (nth (reset-vals! (.-cell (unique-arg* u "disown!")) nil) 0))

(defn cclojure.c/reset!
  "Deletes what u owns, and makes u own x (or nothing). Returns u."
  ([u] (cclojure.c/reset! u nil))
  ([u x] (let [u (unique-arg* u "reset!")
               old (nth (reset-vals! (.-cell u) x) 0)]
           (when (and (some? old) (not (identical? old x))) ((.-deleter u) old))
           u)))

(defn cclojure.c/move!
  "A new unique owner of what u owns, with u's deleter; u is empty."
  [u] (let [u (unique-arg* u "move!")] (->UniquePtr (atom (cclojure.c/disown! u)) (.-deleter u))))

;; Shared owners of one value hold one state, {:v value :n owners}; each
;; owner closes once. The weak one sees the state and owns nothing.
(deftype SharedPtr [state deleter live]
  clojure.lang.IDeref (deref [_] (when @live (:v @state)))
  java.lang.AutoCloseable
  (close [_]
    (when (compare-and-set! live true false)
      (let [[old new] (swap-vals! state (fn [s] (let [n (dec (:n s))] (if (zero? n) {:v nil :n 0} (assoc s :n n)))))]
        (when (and (zero? (:n new)) (some? (:v old))) (deleter (:v old)))))
    nil))

(deftype WeakPtr [state deleter])

(defn cclojure.c/shared
  "The first of the shared owners of x: when the last one closes, (deleter
  x) runs, by default c/free."
  ([x] (cclojure.c/shared x nil))
  ([x deleter] (->SharedPtr (atom {:v x :n 1}) (owner-deleter* deleter) (atom true))))

(defn- share-state* [state]
  (nth (swap-vals! state (fn [s] (if (pos? (:n s)) (update s :n inc) s))) 0))

(defn cclojure.c/share
  "Another owner of what the shared owner s owns."
  [s]
  (when-not (instance? SharedPtr s)
    (throw (IllegalArgumentException. (str "cclojure.c/share: not a shared owner: " (pr-str s)))))
  (when-not @(.-live s)
    (throw (IllegalStateException. "cclojure.c/share: this owner is closed")))
  (share-state* (.-state s))
  (->SharedPtr (.-state s) (.-deleter s) (atom true)))

(defn cclojure.c/weak
  "A weak reference to what the shared owner s owns: it does not keep it."
  [s]
  (when-not (instance? SharedPtr s)
    (throw (IllegalArgumentException. (str "cclojure.c/weak: not a shared owner: " (pr-str s)))))
  (->WeakPtr (.-state s) (.-deleter s)))

(defn cclojure.c/lock
  "A new shared owner of what the weak reference w refers to, or nil once
  the last owner has closed."
  [w]
  (when (pos? (:n (share-state* (.-state w))))
    (->SharedPtr (.-state w) (.-deleter w) (atom true))))

(defn cclojure.c/use-count
  "How many shared owners there are of what s (a shared owner or weak
  reference) refers to."
  [s] (:n @(.-state s)))

(defn cclojure.c/expired?
  "Whether the last owner of what w refers to has closed."
  [w] (zero? (cclojure.c/use-count w)))

;; ------------------------------------------------- rarer clojure.core

(defn comparator
  "Returns an implementation of java.util.Comparator based upon pred."
  [pred]
  (fn [x y]
    (cond (pred x y) -1 (pred y x) 1 :else 0)))

(defn replicate
  "DEPRECATED: Use 'repeat' instead. Returns a lazy seq of n xs."
  [n x] (take n (repeat x)))

(defn unchecked-divide-int [x y] (quot x y))
(defn unchecked-remainder-int [x y] (rem x y))

(def char-escape-string
  "Returns escape string for char or nil if none"
  {\newline "\\n" \tab "\\t" \return "\\r" \" "\\\"" \\ "\\\\" \formfeed "\\f" \backspace "\\b"})

(def char-name-string
  "Returns name string for char or nil if none"
  {\newline "newline" \tab "tab" \space "space" \backspace "backspace" \formfeed "formfeed" \return "return"})

(defn enumeration-seq
  "Returns a seq on a java.util.Enumeration: here, anything seqable."
  [e] (seq e))

(defn namespace-munge
  "Convert a Clojure namespace name to a legal Java package name."
  [ns] (.replace (str ns) \- \_))

(defn to-array-2d
  "Returns a (potentially-ragged) 2-dimensional array of Objects containing
  the contents of coll."
  [coll] (to-array (map to-array coll)))

(defn uri?
  "Return true if x is a java.net.URI"
  [x] (= "java.net.URI" (host-class* x)))

(defn supers
  "The superclasses and interfaces of a class: none here a class is a name."
  [_class] nil)

(defn test
  "test [v] finds fn at key :test in var metadata and calls it, presuming
  failure will throw exception"
  [v]
  (let [f (:test (meta v))]
    (if f (do (f) :ok) :no-test)))

(defn seque
  "Creates a queued seq on another (presumably lazy) seq s. Here, s itself:
  there is no background thread filling a queue."
  ([s] s)
  ([_n-or-q s] s))

(defn xml-seq
  "A tree seq on the xml elements as per xml/parse"
  [root]
  (tree-seq (complement string?) (comp seq :content) root))

(defn clojure.string/re-quote-replacement
  "Given a replacement string that you wish to be a literal replacement for a
  pattern match in replace or replace-first, do the necessary escaping of
  special characters in the replacement."
  [replacement]
  (clojure.string/escape (str replacement) {\$ "\\$" \\ "\\\\"}))

(defn bean [_x] (throw (UnsupportedOperationException. "bean: no JavaBeans here")))
(defn proxy-mappings [_proxy] {})
(defn update-proxy [_proxy _mappings] (throw (UnsupportedOperationException. "update-proxy: no proxies here")))
(defn proxy-call-with-super [_call _this _meth] (throw (UnsupportedOperationException. "proxy-call-with-super: no proxies here")))

;; java.lang.reflect: what SCI and tools.reader call of it
(defn- reflect-array-length [a] (count a))
(java-class* java.lang.reflect.Array {:static {getLength reflect-array-length}})
(defn- constructor? [_x] false)
(defn- constructor-parameter-types [_c] (object-array 0))
(java-class* java.lang.reflect.Constructor {:instance constructor? :methods {getParameterTypes constructor-parameter-types}})
(defn- reflector-invoke-constructor [c _args]
  (throw (UnsupportedOperationException. (str "No constructor of " c " to call by reflection"))))
(defn- reflector-invoke-static [c m _args]
  (throw (UnsupportedOperationException. (str "No static method " c "/" m " to call by reflection"))))
(java-class* clojure.lang.Reflector {:static {invokeConstructor reflector-invoke-constructor
                                              invokeStaticMethod reflector-invoke-static}})
(defn seq-to-map-for-destructuring
  "Builds a map from a seq as described in
  https://clojure.org/reference/special_forms#keyword-arguments"
  [s]
  (if (next s)
    ;; as the JVM's PersistentArrayMap/createAsIfByAssoc: in order, the last of a key winning
    (reduce (fn [m [k v]] (assoc m k v)) (array-map) (partition 2 s))
    (if (seq s) (first s) {})))
(defn proxy-super [& _] (throw (UnsupportedOperationException. "proxy-super: no proxies here")))

;; java.lang.StackTraceElement: a compiled program keeps no stack trace, so
;; there are none (code still names their methods)
(defn- stack-trace-element? [_x] false)
(defn stack-trace* "(.getStackTrace e): empty" [_e] (object-array 0))
(defn- ste-nil [_e] nil)
(java-class* java.lang.StackTraceElement
  {:instance stack-trace-element?
   :methods {getFileName ste-nil getClassName ste-nil getMethodName ste-nil getLineNumber ste-nil}})
(defn- compiler-exception? [_x] false)
(java-class* clojure.lang.Compiler$CompilerException {:instance compiler-exception? :methods {source ste-nil}})

;; java.nio.file.Path (a File here): (.relativize base other)
(defn file-relativize*
  "other relative to base, as a path: the names after their common start,
  after a .. for each of base's names past it"
  [base other]
  (let [names (fn [p] (vec (remove #(or (= "" %) (= "." %)) (clojure.string/split (str p) #"/"))))
        b (names base) o (names other)
        common (count (take-while true? (map = b o)))]
    (clojure.java.io/file
     (clojure.string/join "/" (concat (repeat (- (count b) common) "..") (drop common o))))))

;; java.io.Console: (System/console) is nil here, so this does not run
(defn console-read-password* [_console fmt & _args]
  (print fmt) (flush)
  (char-array (or (read-line) "")))

(defn load-file
  "A compiled program has no compiler at run time: an UnsupportedOperationException."
  [_name]
  (throw (UnsupportedOperationException. "load-file is not supported in a compiled program")))

(defn load-at-runtime*
  "require, use or refer-clojure called as a function: a compiled program
  cannot load code at run time"
  [& args]
  (throw (UnsupportedOperationException.
          (str "loading code at run time is not supported in a compiled program: " (pr-str args)))))

;; .startsWith / .endsWith: a String's, or a java.nio.file.Path's (a File
;; here), which compares whole names
(defn- path-names [p]
  (let [s (str p)]
    [(clojure.string/starts-with? s "/")
     (vec (remove #(= "" %) (clojure.string/split s #"/")))]))
(defn method-starts-with*
  ([s prefix]
   (if (file?* s)
     (let [[abs-a a] (path-names s) [abs-b b] (path-names prefix)]
       (and (= abs-a abs-b) (<= (count b) (count a)) (= b (subvec a 0 (count b)))))
     (clojure.string/starts-with? s prefix)))
  ([s prefix offset]
   (and (<= 0 offset (count s)) (clojure.string/starts-with? (subs s offset) prefix))))
(defn method-ends-with* [s suffix]
  (if (file?* s)
    (let [[_ a] (path-names s) [abs-b b] (path-names suffix)]
      (and (not abs-b) (<= (count b) (count a)) (= b (subvec a (- (count a) (count b))))))
    (clojure.string/ends-with? s suffix)))
