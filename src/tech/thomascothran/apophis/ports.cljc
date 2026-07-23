(ns tech.thomascothran.apophis.ports)

(defmulti spawn-mutants
  (fn [mutations _form]
    (type mutations)))

(defmulti find-testable
  (fn [[testable-type reference]]
    [testable-type (type reference)]))

(defmulti results
  (fn [strategy _test-fn testable _mutations]
    [strategy (type testable)]))

(defmulti survivors
  (fn [strategy _test-fn testable _mutations]
    [strategy (type testable)]))
