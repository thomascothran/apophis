(ns tech.thomascothran.apophis.source-fixture.complex-ns)

(defprotocol Greeter
  (greet [this who]))

(defrecord Person [name]
  Greeter
  (greet [_ who]
    (str name " says hi to " who)))

(defmulti dispatch-kind :kind)

(defmethod dispatch-kind :plus
  [{:keys [x]}]
  (+ x 1))

(let [offset 10]
  (defn closure-fn
    [x]
    (+ x offset)))

(defmacro def-generated
  [fn-name]
  `(defn ~fn-name [x#] (+ x# 1)))

(def-generated generated-fn)

(def fn-via-def
  (fn [x]
    (+ x 1)))

(defn normal-fn
  [x]
  (if (< x 0)
    (- x)
    x))
