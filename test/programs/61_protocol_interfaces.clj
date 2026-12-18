;; a protocol is an interface on the JVM: (instance? ns.P x) is true of the
;; types and reify forms that implement it inline, (.m x) calls the method,
;; and (.f x) reads a field
(ns protocol-interfaces)

(defprotocol Eval (eval-node [n ctx]))
(defprotocol Named2 (getName [n]))
(defprotocol Other (other [n]))

(deftype Const [x] Eval (eval-node [_ _] x))
(deftype Add [a b] Eval (eval-node [_ ctx] (+ (.eval-node a ctx) (.eval-node b ctx))) Named2 (getName [_] "add"))
(defrecord Lit [v] Eval (eval-node [_ _] v))
(deftype Plain [x])
(extend-protocol Eval Plain (eval-node [p _] (.-x p)))   ; extended: not an instance
(extend-protocol Other Object (other [_] :other))

(def node (reify Eval (eval-node [_ ctx] (* 2 ctx))))

(doseq [x [(Const. 1) (Add. (Const. 1) (Const. 2)) (Lit. 5) (Plain. 3) node 7 "s" nil]]
  (println (instance? protocol_interfaces.Eval x)
           (instance? protocol_interfaces.Named2 x)
           (when (satisfies? Eval x) (eval-node x 10))))

(println (.eval-node (Add. (Const. 1) (Lit. 4)) 0) (.eval-node node 4) (.getName (Add. nil nil)))
;; (.getName f) of a File still is File's
(println (.getName (java.io.File. "/tmp/x.txt")))
;; (.x c): a field
(println (.x (Const. 42)) (.a (Add. 1 2)))
(println (try (.getName (Const. 1)) (catch Exception _ "no getName")))
