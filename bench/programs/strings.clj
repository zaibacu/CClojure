(ns strings
  "Building, splitting and searching strings; printing and reading data."
  (:require [clojure.string :as str]
            [clojure.edn :as edn]))

(defn benchmarks []
  (let [line (str/join "," (map #(str "field" %) (range 50)))
        text (str/join "\n" (repeat 2000 line))
        data (vec (for [i (range 2000)] {:id i :name (str "user-" i) :tags #{:a :b} :score (* i 1.5)}))
        printed (pr-str data)]
    [["str of 100k numbers" #(count (apply str (range 100000)))]
     ["StringBuilder appends 200k" #(let [sb (StringBuilder.)] (dotimes [i 200000] (.append sb i)) (.length sb))]
     ["str/join 100k" #(count (str/join ", " (range 100000)))]
     ["str/split lines and fields" #(reduce + (map (fn [l] (count (str/split l #","))) (str/split-lines text)))]
     ["regex re-seq" #(count (re-seq #"field\d+" text))]
     ["str/replace with a regex" #(count (str/replace text #"field(\d)" "f$1"))]
     ["format 20k" #(count (apply str (map (fn [i] (format "%05d:%.2f;" i (/ i 3.0))) (range 20000))))]
     ["upper-case and subs" #(reduce + (map (fn [i] (count (str/upper-case (subs line (mod i 40))))) (range 20000)))]
     ["pr-str of 2000 maps" #(count (pr-str data))]
     ["edn/read-string of 2000 maps" #(count (edn/read-string printed))]
     ["keyword and symbol creation" #(count (into #{} (map (fn [i] (keyword "k" (str (mod i 3000)))) (range 100000))))]]))
