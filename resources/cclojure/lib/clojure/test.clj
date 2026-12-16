(ns clojure.test
  "clojure.test for compiled programs: compiled into those that require it.
  Its macros (is, deftest, testing, ...) are in cclojure.test-macros, as they
  run in the compiler; this is what their expansions call.

  There are no vars at run time, so a test is a value of its own: deftest
  defines a Test, which runs when called and whose `meta` is what the JVM's
  var has ({:name :ns :file :line :test}, and the metadata of the name).
  Where the JVM's functions take and report vars, these have Tests; where
  namespaces, their names as symbols. The tests of a namespace run in the
  order they are defined."
  (:require [clojure.string :as str]))

(def ^:dynamic *load-tests* true)
(def ^:dynamic *stack-trace-depth* nil)
(def ^:dynamic *report-counters* nil)
(def ^:dynamic *initial-report-counters* {:test 0 :pass 0 :fail 0 :error 0})
(def ^:dynamic *testing-vars* (list))
(def ^:dynamic *testing-contexts* (list))
(def ^:dynamic *test-out* *out*)

;; --- the tests of the program ---------------------------------------------

;; {:order [ns ...] :nss {ns {:tests [Test ...] :hook f :each [f ...] :once [f ...]}}}
(def ^:private registry (atom {:order [] :nss {}}))

(defn- update-ns! [ns f & args]
  (swap! registry
         (fn [r]
           (-> (if (contains? (:nss r) ns) r (update r :order conj ns))
               (assoc-in [:nss ns] (apply f (get-in r [:nss ns]) args)))))
  nil)

(declare test-var)

(deftype Test [info f]
  clojure.lang.IFn
  (invoke [this] (test-var this))
  clojure.lang.IDeref
  (deref [this] this)
  clojure.lang.IMeta
  (meta [this] (assoc info :test f)))

(defmethod print-method Test [t w]
  (let [m (meta t)]
    (.write w (str "#'" (:ns m) "/" (:name m)))))

(defn make-test* [info f]
  (let [t (->Test info f)]
    (update-ns! (:ns info)
                (fn [entry]
                  (let [tests (vec (:tests entry))
                        named? (fn [x] (= (:name info) (:name (meta x))))]
                    (assoc entry :tests (if (some named? tests)
                                          (mapv (fn [x] (if (named? x) t x)) tests)
                                          (conj tests t))))))
    t))

(defn set-ns-hook* [ns f] (update-ns! ns assoc :hook f))

(defn use-fixtures* [ns type & fs]
  (when-not (#{:each :once} type)
    (throw (IllegalArgumentException.
            (str "No method in multimethod 'use-fixtures' for dispatch value: " (pr-str type)))))
  (update-ns! ns assoc type (vec fs)))

;; --- reporting --------------------------------------------------------------

(defn testing-vars-str [m]
  (str (pr-str (reverse (map (fn [t] (:name (meta t))) *testing-vars*)))
       " (" (:file m) ":" (:line m) ")"))

(defn testing-contexts-str []
  (apply str (interpose " " (reverse *testing-contexts*))))

(defn inc-report-counter [name]
  (when *report-counters*
    (dosync (commute *report-counters* update-in [name] (fnil inc 0)))))

(defmulti ^:dynamic report :type)

(defn do-report*
  "do-report called at `line` of `file`: the JVM finds these in the stack."
  [m file line]
  (report (case (:type m)
            (:fail :error) (merge {:file file :line line} m)
            m)))

(defn do-report [m] (do-report* m nil nil))

(defn- print-throwable [e]
  (println (str (exception-class* e) ": " (ex-message e)))
  (when-let [data (ex-data e)] (prn data))
  (when-let [trace (exception-trace* e)] (print trace))     ; of a --debug build
  (when-let [cause (ex-cause e)]
    (print "Caused by: ")
    (print-throwable cause)))

(defn- print-result [title m]
  (println (str "\n" title " in") (testing-vars-str m))
  (when (seq *testing-contexts*) (println (testing-contexts-str)))
  (when-let [message (:message m)] (println message))
  (println "expected:" (pr-str (:expected m))))

(defmethod report :default [m]
  (binding [*out* *test-out*] (prn m)))

(defmethod report :pass [_]
  (inc-report-counter :pass))

(defmethod report :fail [m]
  (binding [*out* *test-out*]
    (inc-report-counter :fail)
    (print-result "FAIL" m)
    (println "  actual:" (pr-str (:actual m)))))

(defmethod report :error [m]
  (binding [*out* *test-out*]
    (inc-report-counter :error)
    (print-result "ERROR" m)
    (print "  actual: ")
    (if (instance? Throwable (:actual m))
      (print-throwable (:actual m))
      (prn (:actual m)))))

(defmethod report :summary [m]
  (binding [*out* *test-out*]
    (println "\nRan" (:test m) "tests containing"
             (+ (:pass m) (:fail m) (:error m)) "assertions.")
    (println (:fail m) "failures," (:error m) "errors.")))

(defmethod report :begin-test-ns [m]
  (binding [*out* *test-out*]
    (println "\nTesting" (:ns m))))

(defmethod report :end-test-ns [_])
(defmethod report :begin-test-var [_])
(defmethod report :end-test-var [_])

;; --- what `is` expands to -----------------------------------------------------

(defn predicate-result*
  "Reports (pred arg ...), whose value was `result`, and returns that."
  [result msg form pred args file line]
  (let [call? (and (fn? pred) (not (multi?* pred)))     ; as on the JVM
        call (if call? (cons (first form) args) result)]
    (do-report* (if result
                  {:type :pass :message msg :expected form :actual call}
                  {:type :fail :message msg :expected form :actual (if call? (list 'not call) result)})
                file line)
    result))

(defn value-result* [result msg form actual file line]
  (do-report* {:type (if result :pass :fail) :message msg :expected form :actual actual} file line)
  result)

(defn error-result* [msg form e file line]
  (do-report* {:type :error :message msg :expected form :actual e} file line))

;; --- running --------------------------------------------------------------------

(defn compose-fixtures [f1 f2]
  (fn [g] (f1 (fn [] (f2 g)))))

(defn join-fixtures [fixtures]
  (reduce compose-fixtures (fn [f] (f)) fixtures))

(defn test-var [v]
  (when-let [t (:test (meta v))]
    (binding [*testing-vars* (conj *testing-vars* v)]
      (do-report {:type :begin-test-var :var v})
      (inc-report-counter :test)
      (try (t)
           (catch Throwable e
             (let [{:keys [file line]} (meta v)]
               (do-report* {:type :error :message "Uncaught exception, not in assertion."
                            :expected nil :actual e}
                           file line))))
      (do-report {:type :end-test-var :var v}))))

(defn test-vars [vars]
  (doseq [ns (distinct (map (comp :ns meta) vars))
          :let [entry (get-in @registry [:nss ns])
                each (join-fixtures (:each entry))]]
    ((join-fixtures (:once entry))
     (fn []
       (doseq [v vars :when (and (= ns (:ns (meta v))) (:test (meta v)))]
         (each (fn [] (test-var v))))))))

(defn test-all-vars [ns]
  (test-vars (get-in @registry [:nss ns :tests])))

(defn test-ns [ns]
  (binding [*report-counters* (ref *initial-report-counters*)]
    (do-report {:type :begin-test-ns :ns ns})
    (if-let [hook (get-in @registry [:nss ns :hook])]
      (hook)
      (test-all-vars ns))
    (do-report {:type :end-test-ns :ns ns})
    @*report-counters*))

(defn run-tests
  "Without arguments (in a call, where the compiler knows it) the current
  namespace's."
  [& namespaces]
  (let [summary (assoc (apply merge-with + (map test-ns namespaces)) :type :summary)]
    (do-report summary)
    summary))

(defn run-all-tests
  ([] (run-all-tests #".*"))
  ([re] (let [nss (filter (fn [n] (re-matches re (name n))) (:order @registry))]
          (if (seq nss)
            (apply run-tests nss)
            (let [summary (assoc *initial-report-counters* :type :summary)]
              (do-report summary)
              summary)))))

(defn successful? [summary]
  (and (zero? (:fail summary 0)) (zero? (:error summary 0))))

(defn run-test-var [v]
  (binding [*report-counters* (ref *initial-report-counters*)]
    (let [ns (:ns (meta v))]
      (do-report {:type :begin-test-ns :ns ns})
      (test-vars [v])
      (do-report {:type :end-test-ns :ns ns})
      (let [summary (assoc @*report-counters* :type :summary)]
        (do-report summary)
        summary))))
