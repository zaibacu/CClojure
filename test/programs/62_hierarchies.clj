;; derive, isa?, parents/ancestors/descendants, underive, and multimethods
;; dispatching through a hierarchy with prefer-method
(derive ::square ::rect)
(derive ::rect ::shape)
(derive ::circle ::shape)
(println (isa? ::square ::shape) (isa? ::circle ::rect) (isa? [::square ::circle] [::shape ::shape]))
(println (parents ::square) (sort (ancestors ::square)) (sort (descendants ::shape)))

(defmulti area :kind)
(defmethod area ::rect [{:keys [w h]}] (* w h))
(defmethod area ::circle [{:keys [r]}] (* 3 r r))
(defmethod area :default [x] [:unknown (:kind x)])
(println (area {:kind ::square :w 2 :h 2}) (area {:kind ::circle :r 1}) (area {:kind ::blob}))

;; two parents: ambiguous until preferred
(derive ::tagged ::a)
(derive ::tagged ::b)
(defmulti which identity)
(defmethod which ::a [_] :a)
(defmethod which ::b [_] :b)
(println (try (which ::tagged) (catch IllegalArgumentException e (ex-message e))))
(prefer-method which ::b ::a)
(println (which ::tagged) (get (prefers which) ::b))
(println (try (prefer-method which ::a ::b) (catch IllegalStateException e (ex-message e))))
;; a method added later for the value itself wins
(defmethod which ::tagged [_] :own)
(println (which ::tagged) (sort (keys (methods which))))
(remove-method which ::tagged)
(println (which ::tagged) ((get-method which ::tagged) nil) (get-method which ::nothing))

;; a hierarchy of one's own
(def h (-> (make-hierarchy) (derive :dog :animal) (derive :cat :animal) (derive :puppy :dog)))
(println (isa? h :puppy :animal) (sort (descendants h :animal)) (ancestors h :puppy))
(def h2 (underive h :dog :animal))
(println (isa? h2 :puppy :animal) (isa? h2 :puppy :dog) (parents h2 :dog))
(defmulti sound identity :hierarchy #'h)
(defmethod sound :animal [_] "...")
(defmethod sound :dog [_] "woof")
(println (map sound [:puppy :cat :dog]))
(println (try (derive h :dog :puppy) (catch Exception e (ex-message e))))
(underive ::circle ::shape)
(println (isa? ::circle ::shape) (area {:kind ::circle :r 1}))
