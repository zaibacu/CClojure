;; Part of app.main (see main.clj, which loads it).
(in-ns 'app.main)

(defn- helper [s] (str "helper of " s ", " (shout "loud")))

(declare twice-later)

(defn part-value [] (twice-later 3))

(defn twice-later [x] (* 2 x))
