(ns tech.thomascothran.apophis.source-fixture.edamame-syntax
  (:require [clojure.set :as set]))

(def state (atom 1))

(defn with-anon-fn
  [xs]
  (map #(+ % 1) xs))

(defn with-regex
  [s]
  (boolean (re-find #"abc" s)))

(defn with-deref
  []
  (+ @state 1))

(defn with-var-quote
  []
  (if true #'with-deref nil))

(defn with-reader-quote
  [x]
  {:quoted '(+ x 1)
   :slash '/
   :result (+ x 1)})

(defn with-ns-kw
  [x]
  [::local ::set/aliased x])
