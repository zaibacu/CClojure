(ns strutil.doubler
  "Nobody requires this either; its class is declared in a top-level do, as
  a reader conditional's branch makes it.")

(deftype Doubler [])
(defn- doubler [] (Doubler.))
(defn- twice [_ x] (* 2 x))

(do (java-class* org.example.Doubler {:type Doubler :new doubler :methods {twice twice}}))
