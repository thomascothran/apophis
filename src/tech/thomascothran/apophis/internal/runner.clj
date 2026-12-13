(ns tech.thomascothran.apophis.internal.runner
  (:require [tech.thomascothran.apophis.ports :as p])
  (:import [java.util.concurrent
            Callable
            ExecutionException
            Executors
            ThreadFactory
            TimeUnit
            TimeoutException]))

(def default-timeout-ms 5000)

(defonce ^:private runner-executor
  (Executors/newCachedThreadPool
   (reify ThreadFactory
     (newThread [_ runnable]
       (doto (Thread. runnable "apophis-mutant-runner")
         (.setDaemon true))))))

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

(defn- fatal-error?
  [t]
  (or (instance? ThreadDeath t)
      (and (instance? VirtualMachineError t)
           (not (instance? StackOverflowError t)))))

(defn- unwrap-execution-exception
  [t]
  (if (and (instance? ExecutionException t)
           (.getCause t))
    (.getCause t)
    t))

(defn- resolve-timeout-ms
  [opts]
  (let [timeout-ms (if (and (map? opts) (contains? opts :timeout-ms))
                     (:timeout-ms opts)
                     default-timeout-ms)]
    (when (and (some? timeout-ms)
               (not (and (number? timeout-ms) (pos? timeout-ms))))
      (throw (ex-info "Invalid :timeout-ms option; expected a positive number or nil"
                      {:timeout-ms timeout-ms})))
    timeout-ms))

(defn- invoke-test-fn
  [test-fn timeout-ms]
  (if (nil? timeout-ms)
    (test-fn)
    (let [bound-test (bound-fn [] (test-fn))
          fut (.submit runner-executor ^Callable bound-test)]
      (try
        (.get fut (long timeout-ms) TimeUnit/MILLISECONDS)
        (catch TimeoutException _
          (.cancel fut true)
          ::timeout)
        (catch InterruptedException e
          (.cancel fut true)
          (.interrupt (Thread/currentThread))
          (throw e))))))

(defn- base-result
  [mutation {:keys [namespace form] fn-symbol :symbol}]
  {:mutation mutation
   :ns (symbol (str namespace))
   :symbol fn-symbol
   :original-form form})

(defn- run-mutant
  [test-fn mutation testable-fn timeout-ms]
  (let [base (base-result mutation testable-fn)]
    (try
      (eval mutation)
      (try
        (let [test-result (invoke-test-fn test-fn timeout-ms)]
          (if (= ::timeout test-result)
            (assoc base
                   :status :timeout
                   :phase :test
                   :timeout-ms timeout-ms)
            (assoc (merge test-result base)
                   :status (result-status test-result))))
        (catch InterruptedException e
          (throw e))
        (catch Throwable t
          (let [cause (unwrap-execution-exception t)]
            (when (fatal-error? cause)
              (throw cause))
            (assoc base
                   :status :run-error
                   :phase :test
                   :exception cause))))
      (catch InterruptedException e
        (throw e))
      (catch Throwable t
        (when (fatal-error? t)
          (throw t))
        (assoc base
               :status :invalid
               :phase :evaluation
               :exception t)))))

(defn fn-survivors
  ([test-fn testable-fn mutations]
   (fn-survivors test-fn testable-fn mutations nil))
  ([test-fn testable-fn mutations opts]
   (let [timeout-ms    (resolve-timeout-ms opts)
         original-form (get testable-fn :form)
         form-ns       (get testable-fn :namespace)
         fn-symbol     (get testable-fn :symbol)
         target-var    (find-var fn-symbol)
         original-root (var-get target-var)
         original-meta (meta target-var)
         mutations     (p/spawn-mutants mutations original-form)]
     (mapv (fn [mutation]
             (binding [*ns* form-ns]
               (try
                 (run-mutant test-fn mutation testable-fn timeout-ms)
                 (finally
                   (restore-var! target-var original-root original-meta)))))
           mutations))))

(defn run-fn-all
  ([test-fn testable-fn mutations]
   (run-fn-all test-fn testable-fn mutations nil))
  ([test-fn testable-fn mutations opts]
   (let [form-ns       (get testable-fn :namespace)
         ns-sym        (symbol (str form-ns))
         _             (require ns-sym)
         target-var    (find-var (get testable-fn :symbol))
         original-root (var-get target-var)
         original-meta (meta target-var)]
     (try
       (if (some? opts)
         (fn-survivors test-fn testable-fn mutations opts)
         (fn-survivors test-fn testable-fn mutations))
       (finally
         (restore-var! target-var original-root original-meta))))))
