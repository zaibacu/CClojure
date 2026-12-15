(ns transducers)
(def xs (range 10))
(doseq [[n x] [['map (map inc)] ['cat cat] ['mapcat (mapcat #(list % %))] ['filter (filter even?)] ['remove (remove even?)]
               ['take (take 3)] ['take-while (take-while #(< % 4))] ['take-nth (take-nth 3)] ['drop (drop 7)]
               ['drop-while (drop-while #(< % 7))] ['replace (replace {1 :one})] ['partition-by (partition-by #(quot % 4))]
               ['partition-all (partition-all 4)] ['keep (keep #(when (odd? %) %))] ['keep-indexed (keep-indexed (fn [i v] (when (even? i) [i v])))]
               ['map-indexed (map-indexed vector)] ['distinct (distinct)] ['interpose (interpose :x)] ['dedupe (dedupe)]
               ['halt-when (halt-when #(> % 5))] ['comp (comp (filter odd?) (map str))]]]
  (println n (try (into [] x (if (= n 'cat) [[1 2] [3]] xs)) (catch Throwable e (str "ERR " (ex-message e))))
           (try (sequence x (if (= n 'cat) [[1 2] [3]] xs)) (catch Throwable e (str "ERR " (ex-message e))))))
(println (transduce (keep-indexed (fn [i c] (when (= c \newline) (inc i)))) conj [0] "a\nb\nc"))
(println (vec (eduction (map-indexed vector) [:a :b])))
(println (replace [:a :b :c] [0 2 5]) (replace {:a 1} '(:a :b)) (into [] (halt-when #(> % 2) (fn [r x] [r x])) (range 10)))
(println (into [] (comp (partition-all 3) (take 2)) (range 10)) (into [] (comp (partition-by odd?) (take 2)) [1 3 2 4 5]) (sequence (comp (interpose 0) (take 4)) [1 2 3]))
(println (transduce (take-nth 2) + (range 10)) (sequence (keep-indexed #(when (odd? %1) %2)) "abcd"))
