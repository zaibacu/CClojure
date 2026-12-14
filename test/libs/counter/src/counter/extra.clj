(ns counter.extra
  (:require [counter.impl :as impl]))

(println "init counter.extra")

(defn ^:export ^long twice [^long x] (* 2 x))
(defn ^:export ^double scale [^double x ^double by] (* x by))
