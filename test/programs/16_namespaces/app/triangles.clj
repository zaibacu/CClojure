(ns app.triangles
  (:require [app.shapes :as shapes]))

(println "loading app.triangles")

;; extends a multimethod of another namespace
(defmethod shapes/area :tri [{:keys [b h]}] (/ (* b h) 2))
