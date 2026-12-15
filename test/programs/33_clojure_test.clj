(ns clj-test.program
  (:require [clojure.string :as str]
            [clojure.test :as t :refer [deftest is are testing use-fixtures]]))

(def log (atom []))
(defn note! [x] (swap! log conj x) x)
(defn twice [x] (* 2 x))
(def table {:a 1})
(def add-one (partial + 1))
(def not-a-function 5)
(defrecord Point [x y])
(defprotocol Area (area [s]))
(extend-type Point Area (area [p] (* (:x p) (:y p))))
(defmulti kind :kind)
(defmethod kind :default [_] nil)

(use-fixtures :once (fn [f] (note! :once-in) (f) (note! :once-out)))
(use-fixtures :each (fn [f] (note! :each-in) (f) (note! :each-out)) (fn [f] (note! :inner-in) (f) (note! :inner-out)))

(deftest passing
  (is true)
  (is (= 4 (twice 2)) "twice")
  (is (thrown? ArithmeticException (/ 1 0)))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"bo+m" (throw (ex-info "a boom" {}))))
  (is (instance? String "x"))
  (testing "values" (note! [:returned (is (twice 4)) (is (= 1 2)) (is (instance? Long 1)) (is nil)
                             (class (is (thrown? Exception (throw (IllegalArgumentException. "q")))))])))

(deftest failing
  (is (= 5 (twice 2)))
  (is (= 1 (twice 1) (+ 1 1)) (str "a message " (+ 1 1)))
  (is (not (= 1 1)))
  (is false)
  (is nil)
  (is not-a-function)
  (is (:b table))
  (is (table :b))
  (is (add-one 1))
  (is (and true nil))
  (is (when false 1))
  (is (empty? [1 2]))
  (is (str/includes? "abc" "z"))
  (is (clojure.string/blank? "x"))
  (is (zero? (area (->Point 2 3))))
  (is (nil? (area (->Point 2 3))))
  (is (kind {}))
  (is (contains? #{:a} (keyword "b")) "in a set")
  (is (some #{3} [1 2]))
  (is (every? #{1} [1 -2]))
  (is (let [x 1] (= x 2)))
  (is (Double/isNaN 1.0))
  (is (.isEmpty "x"))
  (is (instance? String 1))
  (is (instance? Point 1) "a point")
  (is (thrown? ArithmeticException (/ 1 1)))
  (is (thrown-with-msg? ArithmeticException #"x" (+ 1 1)))
  (let [f (fn [x] (pos? x)) even? odd?]
    (is (f -1))
    (is (even? 2)))
  (testing "outer"
    (is (= 1 2))
    (testing (str "in" "ner")
      (is (= [1 "two" :three \4 nil 5.0] [1 "two" :three \4 nil]))))
  (t/is (= "a\nb" "a")))

(deftest erring
  (is (= 1 (/ 1 0)))
  (is (throw (ex-info "with data" {:a [1 "x"]} (IllegalStateException. "cause"))) "message")
  (is (thrown? ArithmeticException (throw (IllegalStateException. "other"))))
  (testing "and goes on" (is (= 1 1)))
  (throw (RuntimeException. "outside")))

(deftest ^:slow ^{:level 3} with-meta-test (is (= 1 1)))

(t/deftest- private-test (is (= :private :private)))

(deftest are-test
  (are [x y] (= x y)
    2 (+ 1 1)
    4 (* 2 3)
    nil (first []))
  (are [s] (str/blank? s) "" " " "x"))

(deftest threads
  (let [f (future (is (= 1 1)) (testing "in a future" (is (= 1 2))) (count t/*testing-vars*))]
    (is (= 1 @f))))

(deftest composed (passing) (private-test))

(t/with-test
  (defn half [x] (/ x 2))
  (is (= 2 (half 4)))
  (is (= 3 (half 4))))

;; assertions of the program's own
(defmethod t/assert-expr 'near? [msg form]
  (let [[_ a b] form]
    `(let [a# ~a b# ~b ok# (< (abs (- a# b#)) 0.01)]
       (t/do-report {:type (if ok# :pass :fail) :message ~msg :expected '~form :actual (list '~'near a# b#)})
       ok#)))
(defmethod t/assert-expr 'always [msg form] (t/assert-predicate msg (list* '= (rest form))))

(deftest own-assertions
  (is (near? 1.0 1.001))
  (is (near? 1.0 1.5) "far")
  (is (always 1 1))
  (is (always 1 2)))

(defn check [x] (t/do-report {:type (if (pos? x) :pass :fail) :expected 'positive :actual x}))
(deftest reported (check 1) (check -1) (t/do-report {:type :fail :message "mine" :file "f.clj" :line 3 :expected 1 :actual 2}))

(defn clean
  "Test output without what differs: frames of stack traces, where errors are from."
  [s]
  (->> (str/split-lines s)
       (remove #(re-find #"^( at |    [a-zA-Z])" %))
       (map #(if (re-find #"^ERROR in" %) (str/replace % #"\([^()]*:\d*\)$" "(...)") %))
       (str/join "\n")))

(defmacro captured [& body]
  `(let [w# (java.io.StringWriter.) r# (binding [t/*test-out* w#] ~@body)]
     (println (clean (str w#)))
     (println "=>" r#)))

(defn -main [& _]
  (doseq [v [#'passing #'failing #'erring #'with-meta-test #'private-test #'are-test #'threads #'own-assertions #'reported #'composed]]
    (reset! log [])
    (captured (t/run-test-var v))
    (println "log" @log))
  (captured (t/run-test passing))
  ;; fixtures around several tests
  (reset! log [])
  (binding [t/report (fn [m] (when (#{:pass :fail :begin-test-var :end-test-var} (:type m))
                               (note! [(:type m) (when (:var m) (:name (meta (:var m))))])))]
    (t/test-vars [#'with-meta-test #'private-test]))
  (println @log)
  (println (select-keys (meta #'with-meta-test) [:name :slow :level]) (str (ns-name (:ns (meta #'passing)))) (fn? (:test (meta #'passing)))
           (pr-str #'passing) (:private (meta #'private-test)))
  ;; everything, quietly: the counts don't depend on the order
  (let [seen (atom [])]
    (binding [t/report (fn [m] (swap! seen conj m) (t/inc-report-counter (:type m)))]
      (let [r (t/run-tests 'clj-test.program)]
        (println (into (sorted-map) (dissoc r :type)) (t/successful? r))))
    (println (sort (map (comp :name meta :var) (filter #(= :begin-test-var (:type %)) @seen))))
    (println (sort (distinct (map :type @seen))) (into (sorted-set) (mapcat keys) @seen)))
  (println (t/successful? {:fail 0 :error 0}) (t/successful? {:test 1 :fail 1}) (t/testing-contexts-str))
  (println ((t/join-fixtures [(fn [f] [1 (f)]) (fn [f] [2 (f)])]) (fn [] :x)) ((t/join-fixtures []) (fn [] :y)))
  (shutdown-agents))
