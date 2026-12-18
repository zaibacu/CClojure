(ns cclojure.progress
  "What a build is doing, told on stderr. On a terminal one line changes as
  the build goes (the stage, how far into it, the time so far) and is wiped
  at the end; elsewhere each stage is a line of its own. Quiet unless
  `*mode*` is bound: the CLI binds it, the compiler's functions called from
  Clojure stay silent.")

(def ^:dynamic *mode*
  "nil (quiet), :tty (one changing line) or :lines."
  nil)

;; :start nanos, :stage text, :i :n :item how far into it, :shown the line
;; on the terminal, :ticker the thread that keeps its time going
(def ^:private state (atom {}))

(defn- columns []
  (let [c (some-> (System/getenv "COLUMNS") parse-long)] (if (and c (> c 20)) c 80)))

(defn- elapsed []
  (format "%.1fs" (/ (- (System/nanoTime) (or (:start @state) (System/nanoTime))) 1e9)))

(defn- line
  "The terminal's line for the state as it is."
  []
  (let [{:keys [stage i n item]} @state
        s (str "cclj: " stage (when i (str " " i (when n (str "/" n)))) "  " (elapsed)
               (when item (str "  " item)))
        w (dec (columns))]
    (if (> (count s) w) (subs s 0 w) s)))

(defn- show!
  "Draws the terminal's line again, when it changed."
  []
  (locking state
    (let [s (line)]
      (when (and (:stage @state) (not= s (:shown @state)))
        (swap! state assoc :shown s)
        (binding [*out* *err*] (print (str "\r\033[K" s)) (flush))))))

(defn files
  "\"1 C file\", \"3 C files\"."
  [n]
  (str n " C file" (when (not= n 1) "s")))

(defn start!
  "The build begins: the time shown counts from here. On a terminal, a
  daemon thread keeps that time going while a step takes long."
  []
  (some-> ^Thread (:ticker @state) .interrupt)
  (reset! state {:start (System/nanoTime)})
  (when (= *mode* :tty)
    (let [t (Thread. ^Runnable
                     (fn []
                       (try (loop []
                              (Thread/sleep 200)
                              (when (:stage @state) (show!))
                              (recur))
                            (catch InterruptedException _))))]
      (.setDaemon t true)
      (.start t)
      (swap! state assoc :ticker t))))

(defn stage
  "A stage of the build begins: \"analyzing\", \"compiling C\"… `detail`,
  if given, is for the line a stage gets off a terminal (\"23 C files\")."
  [what & [detail]]
  (when *mode*
    (swap! state assoc :stage what :i nil :n nil :item nil)
    (if (= *mode* :tty)
      (show!)
      (binding [*out* *err*]
        (println (str "cclj: " what (when detail (str ": " detail))))
        (flush)))))

(defn step
  "How far into the stage: item `i` (from 1) of `n` (nil when not known),
  named `item`. Only a terminal shows it."
  [i n item]
  (when (= *mode* :tty)
    (swap! state assoc :i i :n n :item item)
    (show!)))

(defn each
  "Calls (f x) for each x of `xs`, in order, showing the steps; returns
  the results, a vector. `label` names an x."
  [xs label f]
  (let [xs (vec xs) n (count xs)]
    (into [] (map-indexed (fn [i x] (step (inc i) n (label x)) (f x))) xs)))

(defn each-cat
  "As `each`, the results concatenated."
  [xs label f]
  (apply concat (each xs label f)))

(defn each-parallel
  "As `each`, but at most `jobs` calls at a time."
  [xs jobs label f]
  (let [xs (vec xs) n (count xs) done (atom 0)
        pool (java.util.concurrent.Executors/newFixedThreadPool (max 1 (min jobs n)))
        mode *mode*]
    (try
      (let [futures (mapv (fn [x]
                            (.submit pool ^Callable
                                     (fn []
                                       (binding [*mode* mode]
                                         (let [r (f x)]
                                           (step (swap! done inc) n (label x))
                                           r)))))
                          xs)]
        (mapv (fn [^java.util.concurrent.Future fu]
                (try (.get fu)
                     (catch java.util.concurrent.ExecutionException e (throw (.getCause e)))))
              futures))
      (finally (.shutdownNow pool)))))

(defn done
  "The build is over: wipes the terminal's line, then tells `msg` (when
  given) with the time it all took."
  [& [msg]]
  (when *mode*
    (locking state
      (some-> ^Thread (:ticker @state) .interrupt)
      (binding [*out* *err*]
        (when (:shown @state) (print "\r\033[K"))
        (when msg (println (str "cclj: " msg " in " (elapsed))))
        (flush))
      (swap! state dissoc :shown :stage :ticker))))
