;; deftype fields marked ^:volatile-mutable / ^:unsynchronized-mutable, changed by set!
(defprotocol ICounter
  (inc! [c])
  (add! [c n])
  (value [c])
  (closure [c]))

(deftype Counter [name ^:volatile-mutable n ^:unsynchronized-mutable history]
  ICounter
  (inc! [this] (set! n (inc n)) (set! history (conj history n)) this)
  (add! [this n2] (dotimes [_ n2] (inc! this)) n)
  (value [_] [name n history])
  ;; a closure has the value the field had when the closure was made
  (closure [this] (let [f (fn [] n)] (inc! this) [f (fn [] n)]))
  Object
  (toString [_] (str name ":" n)))

(def c (Counter. "c" 0 []))
(inc! c)
(inc! c)
(println (value c) (str c))
(println (add! c 3) (value c))
(let [[before after] (closure c)]
  (inc! c)
  (println (before) (after) (value c)))

;; a let or parameter of the same name shadows the field
(defprotocol IShadow (shadow [s x]) (shadow-let [s]))
(deftype Shadow [^:volatile-mutable x]
  IShadow
  (shadow [_ y] (set! x (* y 2)) [x (let [x 5] x) ((fn [x] x) 7)])
  (shadow-let [this] (let [x 5] x)))
(def s (Shadow. 1))
(println (shadow s 21) (shadow-let s))

;; many threads incrementing under a lock
(defprotocol ITally (tally! [t]) (total [t]))
(deftype Tally [^:volatile-mutable total-n lock]
  ITally
  (tally! [_] (locking lock (set! total-n (inc total-n))))
  (total [_] total-n))
(def t (Tally. 0 (Object.)))
(let [fs (doall (for [_ (range 8)] (future (dotimes [_ 1000] (tally! t)))))]
  (run! deref fs))
(println (total t))

;; a field past the 32nd
(deftype Wide [a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 a15 a16 a17 a18 a19 a20
               a21 a22 a23 a24 a25 a26 a27 a28 a29 a30 a31 a32 ^:volatile-mutable a33]
  ICounter
  (inc! [this] (set! a33 (inc a33)) this)
  (add! [_ _] nil)
  (value [_] [a0 a32 a33])
  (closure [_] nil))
(def w (apply ->Wide (range 34)))
(inc! w)
(println (value w))
