(ns edn-test
  (:require [clojure.edn :as edn])
  (:import (java.io PushbackReader StringReader)))

(defn t [s]
  (println s "=>"
           (try (let [v (edn/read-string s)] (str (pr-str v) " " (cond (nil? v) "nil" (integer? v) "int" (float? v) "float" (list? v) "list" :else "")))
                (catch Throwable e (str "! " (.getMessage e))))))

(println "-- atoms")
(doseq [s ["nil" "true" "false" "truex" "1" "-1" "+1" "0" "-0" "007" "0x1F" "-0xff" "2r1011" "36rZZ" "16rff"
           "9223372036854775807" "-9223372036854775808" "1.5" "-1.5e3" "1e3" "1." "1E-2" "3/4" "6/4" "4/2" "-3/9"
           "08" "1a" "1/0" "1/" "0x" "1.5.2" "40r1" "2r3"
           "##Inf" "##-Inf" "##NaN" "##Foo"
           "a" "a/b" "a.b/c" "/" "+" "-" "-a" "+a" "a/" "/a" "a/b/c" "foo/" "a:b" "a:" "a#" "a'" ".5" "->x" "ns//"
           ":a" ":a/b" ":a.b/c-d" "::a" "::a/b" ":" ":/" ":1" ":a/1" ":a:" ":a/b/c" ":a::b"]]
  (t s))

(println "-- strings and characters")
(doseq [s ["\"\"" "\"abc\"" "\"a\\n\\t\\\"\\\\\"" "\"\\u00e9\\101\"" "\"ąž😀\"" "\"a\nb\"" "\"\\ud83d\\ude00\""
           "\"abc" "\"\\q\"" "\"\\u12\"" "\"\\u12g4\"" "\"\\777\"" "\"\\9\""
           "\\a" "\\newline" "\\space" "\\tab" "\\backspace" "\\formfeed" "\\return" "\\u0041" "\\o101" "\\ą" "\\(" "\\\\" "\\\""
           "\\foo" "\\u00" "\\ud800" "\\o777" "\\o1234" "\\"]]
  (t s))

(println "-- collections")
(doseq [s ["()" "[]" "{}" "#{}" "(1 2 3)" "[1 [2 [3]]]" "{:a 1, :b {:c 2}}" "#{:a}" "(a, b,,c)" "[1\n;; comment\n2]"
           "[1 #_2 3]" "[1 #_#_2 3 4]" "[#_1]" "{:a #_1 2}" "[1 ;]\n]" "#_1 2" "; only\n 5" "[1 2" "(1 (2)" "{:a" "{:a 1" "#{1"
           "]" ")" "}" "[1 2)" "{:a}" "{:a 1 :a 2}" "{\"k\" 1 \"k\" 2}" "#{1 1}" "#{[1] (1)}" "{1 1 1.0 2}" "1 2 3"
           "#:a{:b 1 :c/d 2 :_/e 3 f 4 \"s\" 5}" "#:a [1]" "#:a{:b}" "#::{:a 1}" "^:m [1]" "^{:a 1} x" "^String s" "^1 [2]" "^:a 1"
           "'a" "@a" "`a" "~a" "a@b" "#(a)" "#\"re\"" "#'a" "#=(+ 1 2)" "#<x>" "#" "#1"]]
  (t s))

(println "-- tags")
(doseq [s ["#uuid \"00000000-0000-0000-0000-00000000000a\"" "#inst \"2020-02-29T12:34:56.789Z\"" "#inst \"2020\"" "#inst \"2020-05\""
           "#inst \"2020-05-06\"" "#inst \"2020-05-06T07\"" "#inst \"2020-05-06T07:08\"" "#inst \"2020-05-06T07:08:09\""
           "#inst \"2020-05-06T07:08:09.1\"" "#inst \"2020-05-06T07:08:09.123456789\"" "#inst \"2020-01-01T00:00:00+02:30\""
           "#inst \"2020-01-01T00:00:00.000-11:00\"" "#inst \"1969-12-31T23:59:59.999Z\"" "#inst \"1582-10-15\"" "#inst \"1582-10-04\""
           "#inst \"1000-01-01\"" "#inst \"0001-01-01\"" "#inst \"9999-12-31T23:59:59.999Z\"" "#inst \"1900-03-01\""
           "#inst \"2020-13-01\"" "#inst \"2021-02-29\"" "#inst \"2020-01-01T24:00\"" "#inst \"x\"" "#inst \"2020-1\""
           "#foo 1" "#foo/bar {:a 1}" "#foo"]]
  (t s))

(println "-- options")
(prn (edn/read-string "") (edn/read-string nil) (edn/read-string "  ; nothing"))
(prn (edn/read-string {:eof :end} "") (edn/read-string {:eof :end} "1"))
(println (try (edn/read-string {} "") (catch RuntimeException e (.getMessage e))))
(prn (edn/read-string {:readers {'p (fn [[x y]] {:x x :y y})}} "[#p [1 2] #p [3 4]]"))
(prn (edn/read-string {:readers {'inst (fn [s] [:my-inst s])}} "#inst \"whatever\""))
(prn (edn/read-string {:default (fn [tag v] [tag v])} "{:a #x/y 5 :b #uuid \"00000000-0000-0000-0000-000000000001\"}"))
(prn (edn/read-string {:default tagged-literal} "[#x/y 5 #z {:a \"s\"}]"))
(let [tl (tagged-literal 'a 1)]
  (prn (tagged-literal? tl) (:tag tl) (:form tl) (= tl (tagged-literal 'a 1)) (tagged-literal? 1)))

(println "-- readers")
(let [r (PushbackReader. (StringReader. "1 :a \"two\" [3 4]{:b 5}#{6};c\nq"))]
  (loop []
    (let [v (edn/read {:eof ::end} r)]
      (when-not (= v ::end) (prn v) (recur)))))
(println (try (edn/read (PushbackReader. (StringReader. ""))) (catch RuntimeException e (.getMessage e))))

(println "-- dates")
(let [a #inst "2020-01-01" b (edn/read-string "#inst \"2020-01-02T00:00:00Z\"")]
  (prn (inst? a) (inst-ms a) (.getTime b) (= a b) (= a #inst "2020-01-01T00:00:00.000-00:00") (compare a b))
  (prn (= (hash a) (hash (java.util.Date. 1577836800000))) (sort [b a]) (instance? java.util.Date a) (inst? 5))
  (prn (java.util.Date. 0) {:at a} (get {a 1} (java.util.Date. (inst-ms a)))))

(println "-- round trips")
(doseq [v [{:a [1 2.5 "x\n\"" \space \a nil true] 'b/c #{1 2 3}} '(1 (2 [3])) [##Inf 1/2 -7] {{:k 1} [#{}]}
           (zipmap (range 100) (map str (range 100))) (apply str (repeat 1000 "ą\\\""))]]
  (println (= v (edn/read-string (pr-str v)))))
(println (count (edn/read-string (pr-str (vec (range 10000))))))
