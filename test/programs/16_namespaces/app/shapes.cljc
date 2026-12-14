(ns app.shapes)

(println "loading app.shapes")

(defrecord Circle [r])
(defrecord Rect [w h])

(defmulti area (fn [s] (or (:kind s) (if (:r s) :circle :rect))))
(defmethod area :circle [{:keys [r]}] #?(:clj (* 3 r r) :cljs 0))
(defmethod area :rect [{:keys [w h]}] (* w h))

(defn describe [s] (str "shape with area " (area s)))
