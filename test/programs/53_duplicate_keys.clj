;; a map or set literal whose keys are equal at run time is an error; the
;; hash-map and hash-set functions keep one instead
(ns duplicate-keys)
(defn -main []
  (println (try (let [a 0 b 0] {a 1 b 2}) (catch IllegalArgumentException e (.getMessage e))))
  (println (try (let [a 0 b 0] #{a b}) (catch IllegalArgumentException e (.getMessage e))))
  (println (try (let [a :x b :x] {a 1 :y 2 b 3 :z 4 :w 5 :v 6 :u 7 :t 8 :s 9}) (catch IllegalArgumentException e (.getMessage e))))
  (println (try (let [a 1 b 2] {a 1 b 2}) (catch IllegalArgumentException e (.getMessage e))))
  (println (let [a 0 b 0] [(hash-map a 1 b 2) (hash-set a b) (array-map a 1 b 2)])))
