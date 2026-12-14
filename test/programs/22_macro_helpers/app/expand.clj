(ns app.expand
  "Functions that macros of other namespaces call at compile time."
  (:require [clojure.string :as str]))

(def kinds '{:io java.io.IOException :arg java.lang.IllegalArgumentException :any java.lang.Throwable})

(defn- kind-class [k] (or (kinds k) (throw (ex-info (str "unknown kind " k) {}))))

(defn expand-try [forms]
  (cons 'try (map (fn [f] (if (and (seq? f) (= 'catch (first f)) (keyword? (second f)))
                            (list* 'catch (kind-class (second f)) (drop 2 f))
                            f))
                  forms)))

(defn shout [s] (str/upper-case s))
