(ns app.config)

(println "loading app.config")

(def app-name "demo")
(def ^:dynamic *verbose* false)
(def ^:private settings {:retries 3})

(defn config-value [k] (get settings k))
(defn greeting [who] (if *verbose* (str "HELLO, " who "!!!") (str "hello, " who)))
