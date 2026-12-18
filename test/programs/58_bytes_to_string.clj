;; new String(bytes, charset): well-formed text, ASCII, and the malformed
;; bytes Java's decoders read as U+FFFD (one per maximal ill-formed part)
(doseq [bs [[104 105] [] [-59 -66 -60 -105] [-30 -126 -84 32 49] [-19 -96 -128] [-1 65] [-61] [-17 -69 -65 65]
            [-30 -126] [-64 -128] [-12 -112 -128 -128] [-32 -128 -128] [-19 -97 -65] [-61 40 104]]
        cs ["UTF-8" "ISO-8859-1" "US-ASCII"]]
  (let [s (String. (byte-array bs) cs)]
    (println cs bs (count s) (mapv int s) (vec (.getBytes s "UTF-8")))))
(println (String. (.getBytes "Šiauliai — ąčęėįšųūž") "UTF-8"))
