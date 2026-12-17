(ns ciphers
  "javax.crypto.Cipher's Blowfish and RSA, RSA key pairs, and the String and
  Runtime methods that came with them."
  (:import (java.math BigInteger)
           (java.security KeyPair KeyPairGenerator)
           (java.security.interfaces RSAPublicKey RSAPrivateCrtKey)
           (java.security.spec RSAKeyGenParameterSpec)
           (javax.crypto Cipher)
           (javax.crypto.spec SecretKeySpec)))

(defn hex [^bytes b] (apply str (map #(format "%02x" (bit-and % 0xff)) b)))
(defn unhex [s] (byte-array (map (fn [[a b]] (unchecked-byte (Integer/parseInt (str a b) 16))) (partition 2 s))))
(defmacro caught [& body]
  `(try ~@body (catch Throwable e# [(.getSimpleName (class e#)) (.getMessage e#)])))

(defn blowfish [mode alg key data]
  (let [c (doto (Cipher/getInstance alg) (.init (int mode) (SecretKeySpec. key "Blowfish")))]
    (.doFinal c data)))

;; Schneier's test vectors, then keys of other lengths
(doseq [[k p] [["0000000000000000" "0000000000000000"] ["ffffffffffffffff" "ffffffffffffffff"]
               ["3000000000000000" "1000000000000001"] ["0123456789abcdef" "1111111111111111"]
               ["fedcba9876543210" "0123456789abcdef"] ["7ca110454a1a6e57" "01a1d6d039776742"]
               ["6b60cb5b82ce90b1cc2b6c556c6c6c6c" "00112233445566778899aabbccddeeff"]
               [(apply str (repeat 14 "f0e1d2c3")) "fedcba9876543210"]
               ["0102030405" "8000000000000001"]]]
  (let [enc (blowfish Cipher/ENCRYPT_MODE "Blowfish/ECB/NoPadding" (unhex k) (unhex p))]
    (println k p (hex enc) (= p (hex (blowfish Cipher/DECRYPT_MODE "Blowfish/ECB/NoPadding" (unhex k) enc))))))

(let [k (.getBytes "a key")]
  (doseq [n [0 1 7 8 9 20]]
    (let [enc (blowfish Cipher/ENCRYPT_MODE "Blowfish" k (byte-array (range n)))]
      (println n (hex enc) (hex (blowfish Cipher/DECRYPT_MODE "blowfish/ecb/pkcs5padding" k enc)))))
  (println (caught (blowfish 1 "Blowfish/ECB/NoPadding" k (byte-array 9))))
  (println (first (caught (blowfish 2 "Blowfish" k (byte-array 9)))))
  (println (first (caught (blowfish 2 "Blowfish" k (byte-array 8)))))
  (println (first (caught (blowfish 1 "Blowfish" (byte-array 57) (byte-array 8)))))
  (let [c (doto (Cipher/getInstance "Blowfish/ECB/NoPadding") (.init Cipher/ENCRYPT_MODE (SecretKeySpec. k "Blowfish")))]
    (println (.getBlockSize c) (.getAlgorithm c) (hex (.doFinal c (byte-array (range 32)) 4 8)))))
(println (caught (Cipher/getInstance "No/Such/Cipher")))
(println (first (caught (.doFinal (Cipher/getInstance "RSA/ECB/NoPadding") (byte-array 8)))))

(defn rsa [key mode data]
  (.doFinal (doto (Cipher/getInstance "RSA/ECB/NoPadding") (.init (int mode) key)) data))

(defn fermat? [^BigInteger p]
  (= BigInteger/ONE (.modPow (biginteger 2) (.subtract p BigInteger/ONE) p)))

(doseq [bits [512 1024 1031 1536]]
  (let [gen (doto (KeyPairGenerator/getInstance "RSA")
              (.initialize (RSAKeyGenParameterSpec. bits RSAKeyGenParameterSpec/F4)))
        ^KeyPair pair (.generateKeyPair gen)
        ^RSAPublicKey public (.getPublic pair)
        ^RSAPrivateCrtKey private (.getPrivate pair)
        n (.getModulus public)
        size (quot (+ 7 bits) 8)
        message (byte-array (cons 0 (map unchecked-byte (range 1 size))))
        sealed (rsa public Cipher/ENCRYPT_MODE message)]
    (println bits (.bitLength n) (.getPublicExponent public) (.getAlgorithm public) (instance? RSAPublicKey public)
             (= n (.getModulus private) (.multiply (.getPrimeP private) (.getPrimeQ private)))
             (fermat? (.getPrimeP private)) (fermat? (.getPrimeQ private)))
    (println (alength sealed)
             (= (BigInteger. 1 sealed) (.modPow (BigInteger. 1 message) (.getPublicExponent public) n))
             (= (BigInteger. 1 message) (.modPow (BigInteger. 1 sealed) (.getPrivateExponent private) n))
             (= (seq message) (seq (rsa private Cipher/DECRYPT_MODE sealed))))
    (println (hex (rsa private 2 (rsa public 1 (unhex "0102")))))
    (println (caught (rsa public 1 (byte-array (inc size)))))
    (println (first (caught (rsa public 1 (byte-array size (byte -1))))))))
(println (first (caught (.initialize (KeyPairGenerator/getInstance "RSA") 100))))

(let [b (.getBytes "hello, wörld" "UTF-8")]
  (prn (String. b 1 4 "US-ASCII") (String. b 7 6 "UTF-8") (String. b 0 5) (String. (char-array "abcdef") 2 3)
       (first (caught (String. b 10 10)))))
(prn (for [[a b] [["Abc" "aBC"] ["abc" "abd"] ["abc" "ab"] ["" ""] ["ÄÖ" "äö"] ["ß" "SS"] ["I" "ı"] ["x" nil]]]
       (.equalsIgnoreCase ^String a b)))

(let [hook (Thread. #(println "bye")) other (Thread. #(println "never"))
      rt (Runtime/getRuntime)]
  (.addShutdownHook rt hook)
  (.addShutdownHook rt other)
  (println (caught (.addShutdownHook rt hook)))
  (println (.removeShutdownHook rt other) (.removeShutdownHook rt other)))
