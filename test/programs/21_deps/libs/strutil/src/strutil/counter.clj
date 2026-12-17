(ns strutil.counter
  "Nobody requires this: cclojure/java-classes.edn says it declares a Java class.")

(deftype Counter [n])
(defn- counter [] (Counter. (atom 0)))
(defn- add [c k] (swap! (.-n c) + k))

(java-class* org.example.Counter {:type Counter :new counter :methods {add add}})
