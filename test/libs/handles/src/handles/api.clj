(ns handles.api
  "Test library: Clojure values handed to a C host as opaque handles.")

(defn ^:export ^handle new-store
  "A new, empty store."
  []
  (atom {}))

(defn ^:export ^void put [^handle store ^String k ^long v] (swap! store assoc k v))

(defn ^:export ^long lookup [^handle store ^String k] (get @store k -1))

(defn ^:export ^handle snapshot
  "The store's current map, an immutable value."
  [^handle store]
  @store)

(defn ^:export ^String describe [^handle v] (pr-str (if (instance? clojure.lang.IAtom v) @v v)))

(defn ^:export ^handle numbers [^long n] (vec (range n)))

(defn ^:export ^long total [^handle xs] (reduce + xs))

(defn ^:export ^handle maybe [^boolean some?] (when some? :something))

(defn ^:export ^boolean nil-handle? [^handle v] (nil? v))
