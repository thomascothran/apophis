(ns tech.thomascothran.apophis.impl-test.testns
  "this ns exists only to be looked up by the tests"
  (:require [clojure.set :as set]))

(def ^:private private-map
  {:public false})

(def public-map
  {:public true})

(def load-token
  (atom nil))

(defn- private-fn
  [a] (not a))

(defn- private-testable-fn
  [a]
  (if a :private :other))

(defn testable-fn
  [a b]
  (if a public-map b))

(defn another-testable-fn
  [a]
  (constantly a))

(defn fn-ns-kw
  [a]
  [::a ::set/a a])

(defn reader-conditional-fn
  [x]
  #?(:clj (+ x 1)
     :cljs (- x 1)))

(comment
  (->> (ns-interns *ns*)
       vals
       (map symbol)))
