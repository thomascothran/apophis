(ns tech.thomascothran.apophis.internal.runner
  (:require [tech.thomascothran.apophis.ports :as p]))

(defn- result-status
  [test-result]
  (if (or (pos? (get test-result :fail 0))
          (pos? (get test-result :error 0)))
    :killed
    :survived))

(defn fn-survivors
  [test-fn testable-fn mutations]
  (let [original-form (get testable-fn :form)
        form-ns       (get testable-fn :namespace)
        fn-symbol     (get testable-fn :symbol)
        mutations     (p/spawn-mutants mutations original-form)]
    (mapv (fn [mutation]
            (binding [*ns* form-ns]
              (try
                (eval mutation)
                (try
                  (let [test-result (test-fn)]
                    (assoc test-result
                           :status (result-status test-result)
                           :mutation mutation
                           :ns (symbol (str form-ns))
                           :symbol fn-symbol
                           :original-form original-form))
                  (catch Exception e
                    {:status :invalid
                     :phase :test
                     :exception e
                     :mutation mutation}))
                (catch Exception e
                  {:status :invalid
                   :phase :evaluation
                   :exception e
                   :mutation mutation}))))
          mutations)))

(defn run-fn-all
  [test-fn testable-fn mutations]
  (let [form-ns (get testable-fn :namespace)
        ns-sym  (symbol (str form-ns))
        _       (require ns-sym)]
    (try
      (fn-survivors test-fn testable-fn mutations)
      (finally
        (require ns-sym :reload-all)))))
