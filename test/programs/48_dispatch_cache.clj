(ns dispatch-cache)

;; dispatch by class is cached; these change what a class dispatches to,
;; or share a tag between classes, and must not see a stale answer
(defprotocol Kind (kind [x]))
(extend-protocol Kind
  clojure.lang.PersistentVector (kind [_] :vector)
  clojure.lang.MapEntry (kind [_] :map-entry)
  clojure.lang.Cons (kind [_] :cons)
  clojure.lang.PersistentList (kind [_] :list)
  clojure.lang.PersistentArrayMap (kind [_] :array-map)
  clojure.lang.PersistentHashMap (kind [_] :hash-map)
  Object (kind [_] :object))

(defrecord Point [x y])
(deftype Plain [a])

(defn -main []
  (dotimes [_ 2]
    (println (map kind [[1 2] (first {:a 1}) (cons 1 '(2)) '(1 2) {:a 1} (zipmap (range 20) (range 20)) "s" 1])))
  (extend-protocol Kind String (kind [_] :string))
  (println "after extend" (kind "s") (kind 1))

  (println "before" (pr-str (->Point 1 2)) (pr-str [1 2]))
  (defmethod print-method Point [p ^java.io.Writer w] (.write w (str "#pt" [(:x p) (:y p)])))
  (println "after" (pr-str (->Point 1 2)) (pr-str [1 2]))
  (defmethod print-method clojure.lang.MapEntry [e ^java.io.Writer w] (.write w (str "<" (key e) " " (val e) ">")))
  (println "entries" (pr-str (first {:a 1})) (pr-str [:a 1]) (pr-str {:b 2}))
  (remove-method print-method clojure.lang.MapEntry)
  (println "removed" (pr-str (first {:a 1})))
  (defmethod print-method ::special [x ^java.io.Writer w] (.write w "#special"))
  (println "by :type" (pr-str (with-meta (->Point 3 4) {:type ::special})) (pr-str (->Point 3 4)))
  (defmethod print-method Plain [x ^java.io.Writer w] (.write w (str "#plain " (.-a ^Plain x))))
  (println "deftype" (pr-str (Plain. 1)) (pr-str (Plain. 2)))
  (println "transients" (kind (transient [])) (kind (transient {})) (kind (transient #{})))
  (println "many" (pr-str (vec (for [i (range 3)] [(->Point i i) (first {i i}) (Plain. i)])))))
