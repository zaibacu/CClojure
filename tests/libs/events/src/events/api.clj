(ns events.api
  "Test library: Clojure functions handed to C as function pointers, and C
  function pointers called from Clojure."
  (:require [cclojure.c :as c]))

(c/defcallback ^long long-fn [^long x])

(defn ^:export ^pointer make-scaler [^long k] (c/callback long-fn #(* k %)))

(defn ^:export ^pointer make-summer []
  (c/callback long-fn (fn [n] (reduce + (map inc (range n))))))

(defn ^:export ^pointer make-thrower []
  (c/callback long-fn (fn [x] (throw (ex-info "thrown in callback" {:x x})))))

(defn ^:export ^void release [^pointer f] (c/release f))

(defn ^:export ^long apply-twice
  "Calls the C function f twice: (f (f x))."
  [^pointer f ^long x]
  (c/call long-fn f (c/call long-fn f x)))

(defn ^:export ^long sum-mapped [^pointer f ^long n]
  (reduce + (map #(c/call long-fn f %) (range n))))
