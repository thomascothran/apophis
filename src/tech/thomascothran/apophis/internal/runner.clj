(ns tech.thomascothran.apophis.internal.runner
  (:require [tech.thomascothran.apophis.ports :as p]))

(defn- result-status
  [test-result]
  (if (or (pos? (get test-result :fail 0))
          (pos? (get test-result :error 0)))
    :killed
    :survived))

(defn- restore-var!
  [target-var original-root original-meta]
  (alter-var-root target-var (constantly original-root))
  (reset-meta! target-var original-meta))

(defn- run-mutant
  [test-fn mutation {:keys [namespace form] fn-symbol :symbol}]
  (try
    (eval mutation)
    (try
      (let [test-result (test-fn)]
        (assoc test-result
               :status (result-status test-result)
               :mutation mutation
               :ns (symbol (str namespace))
               :symbol fn-symbol
               :original-form form))
      (catch Exception e
        {:status :run-error
         :phase :test
         :exception e
         :mutation mutation}))
    (catch Exception e
      {:status :invalid
       :phase :evaluation
       :exception e
       :mutation mutation})))

(defn fn-survivors
  [test-fn testable-fn mutations]
  (let [original-form (get testable-fn :form)
        form-ns       (get testable-fn :namespace)
        fn-symbol     (get testable-fn :symbol)
        target-var    (find-var fn-symbol)
        original-root (var-get target-var)
        original-meta (meta target-var)
        mutations     (p/spawn-mutants mutations original-form)]
    (mapv (fn [mutation]
            (binding [*ns* form-ns]
              (try
                (run-mutant test-fn mutation testable-fn)
                (finally
                  (restore-var! target-var original-root original-meta)))))
          mutations)))

(defn run-fn-all
  [test-fn testable-fn mutations]
  (let [form-ns       (get testable-fn :namespace)
        ns-sym        (symbol (str form-ns))
        _             (require ns-sym)
        target-var    (find-var (get testable-fn :symbol))
        original-root (var-get target-var)
        original-meta (meta target-var)]
    (try
      (fn-survivors test-fn testable-fn mutations)
      (finally
        (restore-var! target-var original-root original-meta)))))
