(ns regex-25 (:require [clojure.string :as str]))

(defn show [f]
  (try (pr-str (f))
       (catch Exception e (str (last (str/split (.getName (class e)) #"\.")) ": " (first (str/split-lines (str (ex-message e))))))))

(def cases
  [[#"a+" "baaac"] [#"a*?" "aaa"] [#"(a|ab)(c|bcd)(d*)" "abcd"] [#"^(\w+)@(\w+)\.com$" "joe@example.com"]
   [#"(?i)hello" "HeLLo world"] [#"(?m)^b" "a\nb\nc"] [#"(?s)a.c" "a\nc"] [#"a.c" "a\nc"]
   [#"\bcat\b" "concat cat category"] [#"\Bcat" "concat cat"] [#"foo(?=bar)" "foobaz foobar"]
   [#"foo(?!bar)" "foobar foobaz"] [#"(?<=\$)\d+" "cost $42 now"] [#"(?<!\$)\b\d+" "$42 17"]
   [#"(\d+)-\1" "12-12 3-4"] [#"(?<year>\d{4})-(?<mon>\d{2})" "on 2026-12-14"] [#"\d{2,3}" "1 12 123 1234"]
   [#"a{2,}" "a aa aaaa"] [#"x{0}y" "xy"] [#"[a-c&&[^b]]+" "abcabc"] [#"[\w&&[^\d]]+" "ab12cd"]
   [#"\p{Lu}+" "abcDEFghi"] [#"\p{L}+" "žalgiris 123"] [#"\p{IsAlphabetic}+" "ąčę!"] [#"\p{Punct}+" "a!?b"]
   [#"\P{Alpha}+" "ab12cd"] [#"\p{javaUpperCase}" "aBc"] [#"[^\s,]+" "a, b,c"] [#"\s+" "a \t\n b"]
   [#"(?x) a \s* b  # comment" "a   b"] [#"\Qa.b\E+" "a.bbb a.b"] [#"(?>a+)b" "aaab"] [#"(?>a+)ab" "aaab"]
   [#"a++b" "aaab"] [#"a++ab" "aaab"] [#"(a)|(b)" "b"] [#"(a)?b" "b"] [#"(?:ab)+" "ababab"] [#"" "abc"]
   [#"$" "abc\n"] [#"a$" "a\n"] [#"a\z" "a\n"] [#"a\Z" "a\n"] [#"\Aab" "abab"] [#"(?m)$" "a\nb"]
   [#"[A-C]+" "xABCDx"] [#"\x41\x{1F600}" "A😀"] [#"." "😀x"] [#"[😀-😂]+" "a😁😂b"]
   [#"(?iu)ŽAL" "žal"] [#"(?i)ŽAL" "žal"] [#"(?U)\w+" "žalgiris"] [#"\w+" "žalgiris"] [#"\t\n" "\t\n"]
   [#"\R" "a\r\nb"] [#"\h+" "a  b"] [#"(a*)*b" "aaab"] [#"(a*)+$" "aaa"] [#"(|a)+b" "aab"]
   [#"(?<=ab|abc)d" "abcd"] [#"(?<=a{1,3})b" "aaab"] [#"((a)|b)+" "ab"] [#"(a)|b" "b"] [#"[-a]+" "-a-"]
   [#"[a-]+" "-a-"] [#"[]a]+" "]a]"] [#"[\]]" "]"] [#"[\\]" "\\"] [#"\." "a.b"] [#"\$\d" "$5"]
   [#"(?i)[a-z]+" "ABC"] [#"(?i)[^a-z]+" "ABC123"] [#"\\d" "\\d"] [#"\0101" "A"] [#"\cA" "\u0001"]
   [#"(?-i:a)b" "ab"] [#"(?i:a)b" "Ab"] [#"(?i:a)b" "AB"] [#"a|b|c" "xcx"] [#"(ab|a)(bc|c)?" "abc"]
   [#"\G\d" "12a3"] [#"x*" "axxb"] [#"(?d)a$" "a\r\n"] [#"a$" "a\r\n"] [#"a.$" "a\r\n"] [#"(?m)^" "\n\n"]])

(doseq [[re s] cases]
  (println (pr-str re) (pr-str s) "|" (show #(re-find re s)) "|" (show #(re-seq re s)) "|" (show #(re-matches re s))))

(println "--- split")
(doseq [[s re & [lim]] [["a,b,,c,," #","] ["a,b,,c,," #"," -1] ["a,b,c" #"," 2] ["" #","] ["abc" #""]
                        [",a" #","] ["aXbXc" #"x"] ["a1b22c" #"\d"] ["a  b c" #"\s+"] ["boo:and:foo" #"o" 0]
                        ["boo:and:foo" #"o" -2] ["abc" #"(?=b)"] [",,," #","]]]
  (println (pr-str s) (pr-str re) lim (show #(if lim (str/split s re lim) (str/split s re)))))

(println "--- replace")
(doseq [[s re r] [["hello world" #"o" "0"] ["John Smith" #"(\w+) (\w+)" "$2, $1"] ["a.b" #"\." "\\$"]
                  ["2026-12-14" #"(?<y>\d+)-(?<m>\d+)-(?<d>\d+)" "${d}/${m}/${y}"] ["aaa" #"a*" "X"]
                  ["abc" #"" "-"] ["abc" #"b" "$"] ["abc" #"b" "$9"] ["abc" #"(b)" "$12"] ["abc" #"b" "x\\"]
                  ["abc" #"b" "${nope}"] ["žalia" #"[aą]" "_"]]]
  (println (pr-str s) (pr-str re) (pr-str r) "|" (show #(str/replace s re r)) "|" (show #(str/replace-first s re r))))
(println (str/replace "a1b22" #"\d+" #(str "<" % ">")) (str/replace "k=v,x=y" #"(\w)=(\w)" (fn [[_ k v]] (str v k)))
         (str/replace-first "aaa" #"a" (fn [m] "$1")) (str/replace "a.b" "." "$"))

(println "--- matcher")
(let [m (re-matcher #"(\d+)(x)?" "a12b345x c6")]
  (loop [acc []]
    (if (.find m)
      (recur (conj acc [(.group m) (.group m 1) (.group m 2) (.start m) (.end m) (.start m 2) (.end m 1) (re-groups m)]))
      (println acc)))
  (println (show #(.group m)) (show #(.start m)) (show #(.group m 3)))
  (println (.find m 0) (.group m) (.find m 5) (.group m) (show #(.find m 99)))
  (.reset m)
  (println (re-find m) (re-find m) (.groupCount m))
  (.region m 1 3)
  (println (.matches m) (.group m) (.regionStart m) (.regionEnd m))
  (.region m 1 7)
  (println (.lookingAt m) (.group m) (.matches m) (show #(.region m 3 2))))
(let [m (re-matcher #"(?<w>[a-zą]+)" "ąžuolas ir beržas")]
  (println (.find m) (.group m "w") (show #(.group m "nope")) (.find m) (.end m "w")))
(let [m (re-matcher #"^\w" "ab cd")] (.region m 3 5) (println (.find m) (.group m)))
(let [m (re-matcher #"\bc" "abc")] (.region m 2 3) (println (.find m)))
(let [m (re-matcher #"(?<=a)b" "ab")] (.region m 1 2) (println (.find m)))

(println "--- pattern")
(println (re-find (java.util.regex.Pattern/compile "abc" java.util.regex.Pattern/CASE_INSENSITIVE) "xABCx")
         (re-find (java.util.regex.Pattern/compile "a.c" java.util.regex.Pattern/LITERAL) "abc a.c")
         (re-find (java.util.regex.Pattern/compile "^b" (bit-or java.util.regex.Pattern/MULTILINE java.util.regex.Pattern/CASE_INSENSITIVE)) "a\nB")
         (java.util.regex.Pattern/quote "a.b\\Ec") (re-find (re-pattern (java.util.regex.Pattern/quote "a.b\\Ec")) "xa.b\\Ecx")
         (java.util.regex.Matcher/quoteReplacement "$1\\x") (.flags (java.util.regex.Pattern/compile "a" 10))
         (.pattern #"a+b") (.matches "abc" "a.c") (.matches "abcd" "a.c") (vec (.split #"," "a,b,,")) (vec (.split "a1b2c" "\\d"))
         (.replaceAll "a1b2" "\\d" "<$0>") (.replaceFirst "a1b2" "\\d" "#") (vec (.split "a,b,c" "," 2)))

(println "--- errors")
(doseq [p ["(" "a)" "[a" "a{2,1}" "*a" "a**" "\\" "(?<n>a)(?<n>b)" "\\k<x>" "\\p{Foo}" "[z-a]" "\\xZZ" "(?<=a+)b" "a{" "{1}" "(?z)" "\\uZZ" "[\\b]" "\\y"]]
  (println (pr-str p) (show #(re-pattern p))))
