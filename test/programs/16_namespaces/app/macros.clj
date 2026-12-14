(ns app.macros
  (:require [app.string-utils :as su]))

(println "loading app.macros")

(defmacro unless [test & body]
  `(if ~test nil (do ~@body)))

(defn render [tag parts]
  (str "<" (name tag) ">" (apply str parts) "</" (name tag) ">"))

;; expands into calls to this namespace's functions, from other namespaces
(defmacro with-tag [tag & parts]
  `(render ~tag [~@(map (fn [p] `(su/shout ~p)) parts)]))

(declare twice)

(defmacro defined-later [x] `(twice ~x))

(defn twice [x] (* 2 x))
