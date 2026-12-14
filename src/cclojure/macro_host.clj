(ns cclojure.macro-host
  "Namespace in which the bodies of user defmacros are evaluated (they run
  on the JVM at compile time, with clojure.core available)."
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [clojure.walk :as walk]))
