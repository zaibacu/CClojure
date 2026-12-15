(ns cclojure.test-macros
  "The macros of clojure.test, whose functions are in
  resources/cclojure/lib/clojure/test.clj. They report what the JVM's do;
  file and line, which the JVM takes from the stack, are put into the
  expansions.

  Assertions of a program's own, (defmethod clojure.test/assert-expr 'name
  [msg form] ...), are methods of the JVM's multimethod: the definition is
  evaluated by the compiler and called to expand (is (name ...))."
  (:require [cclojure.analyzer :as a]
            [clojure.java.io :as io]
            [clojure.test]
            [clojure.walk :as walk]))

(defn- t [s] (symbol "clojure.test" s))
(defn- core [s] (symbol "clojure.core" s))
(defn- q [x] (list 'quote x))
(defn- cur-ns [] (:ns @a/*state*))

(defn- file-name [] (some-> (:file @a/*state*) io/file .getName))

(defn- line-of [form]
  (or (:line (meta form)) (:line (meta a/*form*)) a/*toplevel-line*))

(def ^:private builtin-methods (methods clojure.test/assert-expr))

(defn- own-method
  "The program's assert-expr method for `form`, or nil."
  [form]
  (a/flush-assert-methods!)
  (let [dispatch (cond (nil? form) :always-fail (seq? form) (first form) :else :default)
        m (get-method clojure.test/assert-expr dispatch)]
    (when-not (some #(identical? m %) (vals builtin-methods)) m)))

(defn- assert-form [msg form at]
  (let [head (when (seq? form) (first form))
        own (own-method form)]
    (cond
      own
      (own msg form)

      (nil? form)
      (list* (t "do-report*") {:type :fail :message msg} at)

      ('#{thrown? thrown-with-msg?} head)
      (let [[_ klass & more] form
            [re body] (if (= 'thrown? head) [nil more] [(first more) (rest more)])
            e (gensym "e__")
            pass {:type :pass :message msg :expected (q form) :actual e}]
        (list 'try
              (list* 'do body)
              (list* (t "do-report*") {:type :fail :message msg :expected (q form) :actual nil} at)
              (list 'catch klass e
                    (list* (t "do-report*")
                           (if (= 'thrown? head)
                             pass
                             (assoc pass :type (list 'if (list (core "re-find") re (list (core "ex-message") e))
                                                     :pass :fail)))
                           at)
                    e)))

      (= 'instance? head)
      (let [[_ klass x] form
            o (gensym "object__")]
        (list (core "let") [o x]
              (list* (t "value-result*") (list (core "instance?") klass o) msg (q form)
                     (list (core "class") o) at)))

      (and head (a/function-symbol? head))
      (let [args (gensym "values__") result (gensym "result__")]
        (list (core "let") [args (list* (core "list") (rest form))
                            result (list (core "apply") head args)]
              (list* (t "predicate-result*") result msg (q form) head args at)))

      :else
      (let [value (gensym "value__")]
        (list (core "let") [value form]
              (list* (t "value-result*") value msg (q form) value at))))))

(defn- try-expr [&form _ msg form]
  (let [at [(file-name) (line-of &form)]
        e (gensym "t__")]
    (list 'try (assert-form msg form at)
          (list 'catch 'Throwable e
                (list* (t "error-result*") msg (q form) e at)))))

(defn- is
  ([&form &env form] (is &form &env form nil))
  ([&form &env form msg] (try-expr &form &env msg form)))

(defn- test-value [&form name body]
  (list (t "make-test*")
        (merge (dissoc (meta name) :line :column :end-line :end-column :file :tag)
               {:ns (q (cur-ns)) :name (q (symbol (clojure.core/name name)))
                :file (file-name) :line (line-of &form)})
        (list* (core "fn") [] body)))

(defn- deftest [&form _ name & body]
  (when-not (symbol? name) (a/error "First argument to deftest must be a symbol"))
  (list 'def name (test-value &form name body)))

(defn- are [&form _ argv expr & args]
  (when-not (or (and (empty? argv) (empty? args))
                (and (seq argv) (seq args) (zero? (mod (count args) (count argv)))))
    (a/error "The number of args doesn't match are's argv."))
  (list* 'do
         (for [values (if (empty? argv) [] (partition (count argv) args))]
           (with-meta (list (t "is") (walk/postwalk-replace (zipmap argv values) expr))
             {:line (line-of &form)}))))

(defn- run-tests [&form _ & namespaces]
  (doseq [n namespaces]
    (when (and (seq? n) (= 'quote (first n)) (symbol? (second n))
               (not (contains? (:user-nss @a/*state*) (str (second n)))))
      (a/error (str "No namespace: " (second n) " found (require it)"))))
  ;; apply: so that this macro doesn't see the call again
  (list (core "apply") (t "run-tests") (vec (or (seq namespaces) [(q (cur-ns))]))))

(def macros
  {'is is
   'try-expr try-expr
   'are are
   'deftest deftest
   'deftest- (fn [&form &env name & body]
               (apply deftest &form &env (vary-meta name assoc :private true) body))
   'testing (fn [_ _ string & body]
              (list* (core "binding") [(t "*testing-contexts*") (list (core "conj") (t "*testing-contexts*") string)]
                     body))
   'with-test-out (fn [_ _ & body] (list* (core "binding") ['*out* (t "*test-out*")] body))
   'with-test (fn [&form _ definition & body]
                (list 'do definition (test-value &form (second definition) body)))
   'set-test (fn [&form _ name & body] (test-value &form name body))
   'use-fixtures (fn [_ _ type & fs] (list* (t "use-fixtures*") (q (cur-ns)) type fs))
   'do-report (fn [&form _ m] (list (t "do-report*") m (file-name) (line-of &form)))
   'run-tests run-tests
   'run-test (fn [_ _ test] (list (t "run-test-var") test))})
