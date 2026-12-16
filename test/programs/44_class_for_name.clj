(ns class-for-name
  (:require [clojure.set :refer [union]]
            [clojure.string :as str :refer [join upper-case]]
            [clojure.test :refer [are deftest is run-tests testing]])
  (:import [java.io StringWriter]))

;; Class/forName: the classes there are, and ClassNotFoundException
(defrecord Point [x y])

(defn- there? [nm] (try (class? (Class/forName nm)) (catch ClassNotFoundException e (ex-message e))))

(println (Class/forName "java.lang.String") (= (Class/forName "java.lang.String") String (class "")))
(println (try (Class/forName "org.nowhere.Driver") (catch Throwable e [(instance? ClassNotFoundException e) (ex-message e)])))
(println (identical? (Class/forName "class_for_name.Point") Point) (instance? (Class/forName "class_for_name.Point") (->Point 1 2)))
(doseq [nm ["java.lang.Long" "java.util.UUID" "java.util.HashMap" "java.io.IOException" "java.util.concurrent.TimeoutException"
            "clojure.lang.PersistentHashMap" "String" "org.h2.Driver" ""]]
  (println (pr-str nm) (there? nm)))

;; what a macro's template names by :refer, without an alias
(def databases [[:a 1] [:b 2]])

(defmacro ^:private on-each [[db n] & body]
  `(doseq [[~db ~n] databases]
     (testing (name ~db) ~@body)))

(defmacro shout [& words] `(upper-case (join "-" [~@words])))
(defmacro both [a b] `(union ~a ~b))

(println `testing `join `str/join `union `on-each `nowhere)
(println (shout "a" "b") (= #{1 2} (both #{1} #{2})))

(deftest referred-in-a-template
  (on-each [db n] (is (pos? n)) (are [x] (= x n) n)))

(println (dissoc (binding [clojure.test/*test-out* (StringWriter.)] (run-tests 'class-for-name)) :type))
