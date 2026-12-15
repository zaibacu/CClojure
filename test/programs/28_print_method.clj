(ns print-method-test
  (:import (java.io StringWriter Writer)))

(defn show [label x]
  (println label (pr-str x) "|" (print-str x) "|" (if (record? x) "" (str x))))

(deftype Point [x y]
  Object
  (toString [_] (str x "," y)))
(defrecord Box [item])
(defrecord Plain [item])
(deftype Opaque [x])

(defmethod print-method Point [p ^Writer w]
  (.write w "<")
  (print-method (.-x p) w)
  (.write w " ")
  (print-method (.-y p) w)
  (.write w ">"))
(defmethod print-method Box [b ^Writer w]
  (.write w "Box:")
  (print-method (:item b) w))
(defmethod print-method Opaque [_ ^Writer w] (.write w "#<opaque>"))

;; alone, nested, and as keys
(show "point" (Point. 1 "two"))
(show "vector" [(Point. 1 "two") (Opaque. 1)])
(show "list" (list (Point. \a :b)))
(show "set" #{(Point. 1 2)})
(show "map" {:k (Point. 1 2)})
(show "key" {(Opaque. 1) 1})
(show "lazy" (mapv #(Point. % %) (range 3)))
(show "box" (->Box "s"))
(show "box in box" (->Box (->Box (Point. "a" "b"))))
(show "plain record" (->Plain (Point. "a" "b")))

;; every way of printing
(prn (Point. "a" 1)) (pr (Point. "a" 1)) (newline)
(println (Point. "a" 1)) (print (Point. "a" 1)) (newline)
(print (prn-str (Point. "a" 1)))
(print (println-str (Point. "a" 1)))
(println (with-out-str (prn [(Point. "a" 1)])))
(println (format "%s" (Point. "a" 1)))
(println (binding [*print-readably* false] (pr-str ["q" \c (Point. "a" \b)])))

;; called directly, on a writer
(let [w (StringWriter.)]
  (print-method {:a "x" :b [(Point. "p" nil)]} w)
  (.write w " ; ")
  (print-method nil w)
  (.write w " ")
  (print-method "s\n" w)
  (.write w " ")
  (print-method () w)
  (println (str w)))

;; built-in classes and interfaces
(defmethod print-method java.util.UUID [u ^Writer w] (.write w "UUID!"))
(let [u (java.util.UUID/fromString "00000000-0000-0000-0000-000000000001")]
  (println (pr-str [u]) (str u)))
(defmethod print-method clojure.lang.Keyword [k ^Writer w] (.write w (str "kw" k)))
(println (pr-str [:a {:b 'c}]) (str :a) (str [:a]))

;; classes are values
(println String (= String (class "x")) (get {Long 1} (class 5)) java.util.UUID (map class ["a" 1.5]))
(defmulti kind class)
(defmethod kind String [_] :string)
(defmethod kind clojure.lang.Keyword [_] :keyword)
(defmethod kind Point [_] :point)
(defmethod kind nil [_] :nothing)
(defmethod kind :default [_] :other)
(println (map kind ["a" :b (Point. 1 2) nil 1.5]))

;; str and println of types without a method
(deftype Named [x] Object (toString [_] (str "named " x)))
(defrecord Rec [x] Object (toString [_] "rec's own"))
(println (str (Named. 1)) (str (->Rec 1)) (->Rec 1))
(println (clojure.string/replace (pr-str (Named. 1)) #"0x\w+" "0x") (clojure.string/replace (print-str (Named. 1)) #"0x\w+" "0x"))
(println (clojure.string/replace (str (->Plain 1)) #"@\w+" "@"))

;; the method is a function like any other
(let [f (get-method print-method Point) w (StringWriter.)]
  (f (Point. 5 6) w)
  (println (str w)))
(println (contains? (methods print-method) Point))

;; an exception in a method leaves the printer as it was
(deftype Bad [])
(defmethod print-method Bad [_ w] (throw (ex-info "bad" {})))
(println (try (print-str ["x" (Bad.)]) (catch clojure.lang.ExceptionInfo e (.getMessage e))))
(println *print-readably* (pr-str "x"))
(println (try (with-out-str (println "lost" (Bad.))) (catch clojure.lang.ExceptionInfo e (.getMessage e))))
(prn "after")

;; redefined
(defmethod print-method Point [_ ^Writer w] (.write w "P"))
(prn [(Point. 1 2)])

;; a type with metadata and a collection's interfaces
(deftype Bag [items m]
  clojure.lang.IObj
  (meta [_] m)
  (withMeta [_ m] (Bag. items m))
  clojure.lang.Seqable
  (seq [_] (seq items)))
(defmethod print-method Bag [b ^Writer w]
  (.write w "#bag ")
  (print-method (or (seq b) ()) w))
(prn (Bag. [1 "a"] nil) [(with-meta (Bag. [] nil) {:a 1})])
