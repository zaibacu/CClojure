(ns interpreter
  (:require [clojure.string :as str]))

;; ---- tokenizer
(defn tokenize [s]
  (->> (re-seq #"[0-9]+|[A-Za-z_]+|[-+*/()=<>]|;" s)
       (map (fn [t]
              (cond
                (re-matches #"[0-9]+" t) {:type :num :value (parse-long t)}
                (re-matches #"[A-Za-z_]+" t) (if (#{"let" "print" "if" "then" "else"} t)
                                               {:type (keyword t)}
                                               {:type :ident :value t})
                :else {:type :op :value t})))
       vec))

;; ---- parser: returns [ast rest-tokens]
(declare parse-expr)

(defn expect [tokens type & [value]]
  (let [t (first tokens)]
    (when-not (and (= type (:type t)) (or (nil? value) (= value (:value t))))
      (throw (ex-info (str "expected " (name type) " " value " but got " (pr-str t)) {:token t})))
    (rest tokens)))

(defn parse-atom [[t & more :as tokens]]
  (case (:type t)
    :num [{:node :lit :value (:value t)} more]
    :ident [{:node :var :name (:value t)} more]
    :op (if (= "(" (:value t))
          (let [[e rest] (parse-expr more)]
            [e (expect rest :op ")")])
          (if (= "-" (:value t))
            (let [[e rest] (parse-atom more)]
              [{:node :neg :expr e} rest])
            (throw (ex-info (str "unexpected " (:value t)) {}))))
    (throw (ex-info (str "unexpected token " (pr-str t)) {}))))

(defn parse-binary [parse-sub ops]
  (fn [tokens]
    (loop [[lhs rest] (parse-sub tokens)]
      (let [t (first rest)]
        (if (and (= :op (:type t)) (ops (:value t)))
          (let [[rhs rest'] (parse-sub (next rest))]
            (recur [{:node :bin :op (:value t) :lhs lhs :rhs rhs} rest']))
          [lhs rest])))))

(def parse-term (parse-binary parse-atom #{"*" "/"}))
(def parse-sum (parse-binary parse-term #{"+" "-"}))
(def parse-cmp (parse-binary parse-sum #{"<" ">"}))

(defn parse-expr [tokens]
  (if (= :if (:type (first tokens)))
    (let [[c r1] (parse-expr (rest tokens))
          [t r2] (parse-expr (expect r1 :then))
          [e r3] (parse-expr (expect r2 :else))]
      [{:node :if :cond c :then t :else e} r3])
    (parse-cmp tokens)))

(defn parse-stmt [tokens]
  (case (:type (first tokens))
    :let (let [name (:value (second tokens))
               [e rest] (parse-expr (expect (drop 2 tokens) :op "="))]
           [{:node :let :name name :expr e} rest])
    :print (let [[e rest] (parse-expr (rest tokens))]
             [{:node :print :expr e} rest])
    (parse-expr tokens)))

(defn parse-program [tokens]
  (loop [tokens tokens stmts []]
    (if (empty? tokens)
      stmts
      (let [[s rest] (parse-stmt tokens)]
        (recur (if (= ";" (:value (first rest))) (next rest) rest) (conj stmts s))))))

;; ---- evaluator
(def binops {"+" + "-" - "*" * "/" quot "<" (fn [a b] (if (< a b) 1 0)) ">" (fn [a b] (if (> a b) 1 0))})

(defmulti evaluate (fn [env node] (:node node)))
(defmethod evaluate :lit [_ n] (:value n))
(defmethod evaluate :var [env n]
  (if (contains? env (:name n)) (get env (:name n))
      (throw (ex-info (str "undefined variable " (:name n)) {}))))
(defmethod evaluate :neg [env n] (- (evaluate env (:expr n))))
(defmethod evaluate :bin [env {:keys [op lhs rhs]}]
  ((binops op) (evaluate env lhs) (evaluate env rhs)))
(defmethod evaluate :if [env n]
  (if (not= 0 (evaluate env (:cond n))) (evaluate env (:then n)) (evaluate env (:else n))))

(defn run [src]
  (reduce (fn [[env out] stmt]
            (case (:node stmt)
              :let [(assoc env (:name stmt) (evaluate env (:expr stmt))) out]
              :print [env (conj out (evaluate env (:expr stmt)))]
              [env (conj out (evaluate env stmt))]))
          [{} []]
          (parse-program (tokenize src))))

(def program "let x = 6; let y = x * 7; print y; print (y - 2) / 4;
              print if x < 3 then 100 else -100; let z = -(x + 1) * 2; z")
(let [[env out] (run program)]
  (println "output:" out)
  (println "env:" (sort env)))
(println (try (run "print q") (catch Exception e (str "error: " (ex-message e)))))
(println (try (run "let = 4") (catch Exception e (str "error: " (ex-message e)))))
(println (tokenize "let a1 = 3"))

;; ---- a small bank ledger simulation
(defn apply-tx [accounts {:keys [type from to amount]}]
  (case type
    :deposit (update accounts to (fnil + 0) amount)
    :withdraw (if (>= (get accounts from 0) amount)
                (update accounts from - amount)
                (throw (ex-info "insufficient funds" {:account from :amount amount})))
    :transfer (-> accounts (apply-tx {:type :withdraw :from from :amount amount})
                  (apply-tx {:type :deposit :to to :amount amount}))))

(def txs [{:type :deposit :to "alice" :amount 100}
          {:type :deposit :to "bob" :amount 50}
          {:type :transfer :from "alice" :to "bob" :amount 30}
          {:type :withdraw :from "bob" :amount 500}
          {:type :transfer :from "bob" :to "carol" :amount 80}])

(let [{:keys [accounts errors]}
      (reduce (fn [state tx]
                (try (update state :accounts apply-tx tx)
                     (catch clojure.lang.ExceptionInfo e
                       (update state :errors conj [(ex-message e) (ex-data e)]))))
              {:accounts {} :errors []}
              txs)]
  (println (sort accounts))
  (println errors)
  (println (str/join ", " (for [[k v] (sort-by val > accounts)] (format "%s: %d" k v)))))
