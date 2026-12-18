(ns cclojure.reflect
  "Calls by name at run time, for interpreters (SCI) and other code that uses
  Java reflection: what (.m x args), (Class/m args), Class/FIELD and
  (Class. args) would do, the method, class and field given as strings.

  There is no reflection in a compiled program, so the compiler writes the
  table: when the program uses (clojure.core/reflect* :invoke-method) and
  the like, a last namespace, cclojure.reflect, is generated after all the
  others. For every method, static and constructor the compiler knows (its
  own, the prelude's, those of java-class* forms in the program) and every
  arity up to `max-args` at which a call compiles, it holds a function
  making that call. A call is dispatched as the compiled one would be, by
  the class of the object at run time."
  (:require [cclojure.analyzer :as a]
            [cclojure.macros :as m]
            [cclojure.prims :as p]
            [clojure.string :as str]))

(def reflect-ns "cclojure.reflect")
(def ^:private max-args 4)

(defn- simple-name [s] (last (str/split (str s) #"\.")))

(defn- compiles?
  "Whether `form` (a fn of the call) analyzes in the reflect namespace."
  [form]
  (try (a/analyze form a/empty-env) true
       (catch Throwable _ false)))

(def ^:private arg-syms (mapv #(symbol (str "a" %)) (range max-args)))

(defn- args-of [n] (subvec arg-syms 0 n))

(defn- arity-case
  "(case (count args) n (call (nth args 0) ...) ... (else))"
  [arities call else]
  (let [args 'args]
    [args
     (list* 'case (list 'clojure.core/count args)
            (concat
             (mapcat (fn [n] [n (list* 'let (vec (mapcat (fn [s i] [s (list 'clojure.core/nth args i)])
                                                          (args-of n) (range n)))
                                       [(call (args-of n))])])
                     (sort arities))
             [else]))]))

(defn- valid-arities
  "Those of `candidates` at which `(call args)` compiles."
  [candidates call]
  (filterv #(compiles? (list 'fn* (into '[o] (args-of %)) (call (args-of %)))) candidates))

(defn- candidate-arities [spec]
  (let [{:keys [arities varargs]} spec]
    (if (and arities (not varargs))
      (filter #(<= % max-args) (keys arities))
      (range (inc max-args)))))

;; ------------------------------------------------------------ the candidates

(defn- instance-methods
  "{name [arities]}: the methods (.name obj args) compiles for, the arities
  counting the arguments after the object."
  []
  (let [st @a/*state*
        names (into (sorted-set)
                    (concat (map #(subs (name %) 1) (keys p/methods))
                            (map name (keys (:java-methods st)))
                            (map name m/interface-methods)
                            (map name (keys (:proto-methods st)))))]
    (into (sorted-map)
          (for [nm names
                :let [msym (symbol (str "." nm))
                      target (get p/methods msym)
                      ;; a prim's arities count the object
                      cands (if-let [spec (and target (get p/prims target))]
                              (keep #(when (pos? %) (dec %)) (candidate-arities spec))
                              (range (inc max-args)))
                      ok (valid-arities cands (fn [args] (list* msym 'o args)))]
                :when (seq ok)]
            [nm ok]))))

(defn- class-like? [ns] (boolean (re-find #"(^|\.)[A-Z]" (str ns))))

(defn- static-candidates
  "[[class-simple-name method call-sym candidate-arities]]"
  []
  (concat
   (for [[k spec] p/prims
         :when (and (symbol? k) (namespace k) (class-like? (namespace k)))]
     [(simple-name (namespace k)) (name k) k (candidate-arities spec)])
   (for [k (keys p/static-fns)]
     [(simple-name (namespace k)) (name k) k (range (inc max-args))])
   (for [[cname {:keys [static]}] (:java @a/*state*)
         [mname _] static]
     [(simple-name cname) (name mname) (symbol cname (name mname)) (range (inc max-args))])))

(defn- static-methods
  "{class {method {:call sym :arities [n ...]}}}"
  []
  (reduce (fn [t [cls mname call cands]]
            (let [ok (valid-arities cands (fn [args] (list* call args)))]
              (if (seq ok)
                (update-in t [cls mname] (fn [e] {:call call :arities (vec (distinct (concat (:arities e) ok)))}))
                t)))
          (sorted-map) (static-candidates)))

(defn- static-fields
  "{class {field sym}}"
  []
  (reduce (fn [t [cls fname sym]]
            (if (compiles? (list 'fn* [] sym)) (assoc-in t [cls fname] sym) t))
          (sorted-map)
          (concat (for [k (keys p/static-fields)] [(simple-name (namespace k)) (name k) k])
                  (for [[cname {:keys [static]}] (:java @a/*state*)
                        [fname _] static]
                    [(simple-name cname) (name fname) (symbol cname (name fname))]))))

(defn- constructors
  "{class {:class sym :arities [n ...]}}"
  []
  (let [classes (concat (map (fn [c] (symbol (or (m/class-full-name (symbol c)) c)))
                             ["StringBuilder" "StringBuffer" "Object" "Date" "UUID" "Thread"
                              "StringWriter" "StringReader" "ByteArrayInputStream" "ByteArrayOutputStream"
                              "BigDecimal" "BigInteger" "MathContext" "File" "PushbackReader"
                              "BufferedReader" "BufferedWriter" "InputStreamReader" "OutputStreamWriter"
                              "FileReader" "FileWriter" "FileInputStream" "FileOutputStream"
                              "PrintWriter" "String" "clojure.lang.MapEntry"])
                        (map symbol (keep (fn [[c {ctor :new}]] (when ctor c)) (:java @a/*state*))))]
    (into (sorted-map)
          (for [c (distinct classes)
                :let [ok (valid-arities (range (inc max-args)) (fn [args] (list* 'new c args)))]
                :when (seq ok)]
            [(simple-name c) {:class c :arities ok}]))))

;; ----------------------------------------------------------- the namespace

(defn forms
  "The forms of namespace cclojure.reflect, for the program analyzed so far
  (call after its units, in that namespace)."
  []
  (let [ims (instance-methods)
        sms (static-methods)
        sfs (static-fields)
        ctors (constructors)
        o (gensym "o")]
    [(list 'ns (symbol reflect-ns))
     (list 'defn 'no-method [o 'm 'args]
           (list 'throw (list 'IllegalArgumentException.
                              (list 'str "No matching method " 'm " found taking " (list 'count 'args)
                                    " args for class " (list 'class o)))))
     (list 'def 'instance-table
           (into {} (for [[nm arities] ims]
                      [nm (let [[args body] (arity-case arities (fn [as] (list* (symbol (str "." nm)) o as))
                                                        (list 'no-method o nm 'args))]
                            (list 'fn* [o args] body))])))
     (list 'def 'instance-arities (into {} (for [[nm arities] ims] [nm (set arities)])))
     (list 'defn 'invoke-method
           "(.m o args...) of method m (a string) and the arguments, a seq or array"
           [o 'm 'args]
           (list 'if-let ['f (list 'get 'instance-table 'm)] (list 'f o 'args) (list 'no-method o 'm 'args)))
     (list 'def 'static-table
           (into {} (for [[cls ms] sms]
                      [cls (into {} (for [[mn {:keys [call arities]}] ms]
                                      [mn (let [[args body] (arity-case arities (fn [as] (list* call as))
                                                                        (list 'throw (list 'IllegalArgumentException.
                                                                                           (str "No matching method " mn " for class " cls))))]
                                            (list 'fn* [args] body))]))])))
     (list 'def 'static-arities
           (into {} (for [[cls ms] sms] [cls (into {} (for [[mn {:keys [arities]}] ms] [mn (set arities)]))])))
     (list 'def 'field-table
           (into {} (for [[cls fs] sfs] [cls (into {} (for [[fname sym] fs] [fname (list 'fn* [] sym)]))])))
     (list 'def 'ctor-table
           (into {} (for [[cls {:keys [class arities]}] ctors]
                      [cls (let [[args body] (arity-case arities (fn [as] (list* 'new class as))
                                                         (list 'throw (list 'IllegalArgumentException.
                                                                            (str "No matching ctor found for class " class))))]
                             (list 'fn* [args] body))])))
     (list 'def 'ctor-arities (into {} (for [[cls {:keys [arities]}] ctors] [cls (set arities)])))
     '(defn class-key
        "The simple name of class c (a symbol, a type or a string), as the tables have it"
        [c]
        (let [s (if (symbol? c) (name c) (str c))
              i (clojure.string/last-index-of s ".")]
          (if i (subs s (inc i)) s)))
     '(defn method-arities
        "The arities (a set) at which method m (a string) of an object or, with
        static?, of class c can be called; nil if none"
        [c m static?]
        (if static? (get-in static-arities [(class-key c) m]) (get instance-arities m)))
     '(defn invoke-static [c m args]
        (if-let [f (get-in static-table [(class-key c) m])]
          (f args)
          (throw (IllegalArgumentException.
                  (str "No matching method " m " found taking " (count args) " args for class " c)))))
     '(defn static-field? [c f] (contains? (get field-table (class-key c)) f))
     '(defn static-field [c f]
        (if-let [g (get-in field-table [(class-key c) f])]
          (g)
          (throw (IllegalArgumentException. (str "No matching field found: " f " for class " c)))))
     '(defn ctor-arities* [c]
        (let [k (class-key c)]
          (or (get ctor-arities k)
              (when (re-find #"(Exception|Error)$" k) #{0 1 2}))))
     '(defn invoke-ctor [c args]
        (let [k (class-key c)]
          (if-let [f (get ctor-table k)]
            (f args)
            (if (re-find #"(Exception|Error)$" k)
              (make-exception* (if (symbol? c) (name c) (str c)) (first args) (second args))
              (throw (IllegalArgumentException. (str "No matching ctor found for class " c)))))))]))
