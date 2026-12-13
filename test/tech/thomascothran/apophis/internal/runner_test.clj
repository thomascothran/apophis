(ns tech.thomascothran.apophis.internal.runner-test
  (:require [clojure.test :refer [deftest is]]
            [tech.thomascothran.apophis.internal.runner :as r]
            [tech.thomascothran.apophis.impl-test.testns :as tns]))

(def if-mutations
  {`if #{`if-not}})

(def testable-fn
  {:form '(defn testable-fn [a b]
            (if a public-map b))
   :symbol 'tech.thomascothran.apophis.impl-test.testns/testable-fn
   :namespace
   (find-ns 'tech.thomascothran.apophis.impl-test.testns)})

(defn test-fn
  []
  (let [result (tns/testable-fn true :expected)]
    (if (= :expected result)
      {:test 1 :pass 1 :fail 0}
      {:test 1 :pass 0 :fail 1})))

(deftest test-return-results
  (is (= [{:fail 0,
           :status :survived
           :mutation '(defn testable-fn [a b] (clojure.core/if-not a public-map b)),
           :original-form '(defn testable-fn [a b] (if a public-map b))
           :ns 'tech.thomascothran.apophis.impl-test.testns
           :symbol 'tech.thomascothran.apophis.impl-test.testns/testable-fn
           :pass 1
           :test 1}]
         (r/run-fn-all test-fn
                       testable-fn
                       if-mutations))))

(deftest test-restores-only-the-target-var
  (let [target-var #'tns/testable-fn
        original-root (var-get target-var)
        original-meta (meta target-var)
        original-load-token tns/load-token]
    (r/run-fn-all test-fn testable-fn if-mutations)
    (is (identical? original-root (var-get target-var))
        "The exact original function root is restored")
    (is (= original-meta (meta target-var))
        "The original Var metadata is restored")
    (is (identical? original-load-token tns/load-token)
        "The target namespace is not reloaded")))

(deftest test-mutant-evaluation-errors-do-not-abort-the-run
  (let [result (r/run-fn-all test-fn
                             testable-fn
                             {`if #{`if-not 'missing-mutation-operator}})]
    (is (= 2 (count result)))
    (is (= #{:survived :invalid} (set (map :status result))))
    (is (= 1 (count (filter :exception result))))
    (is (= :evaluation (->> result (filter :exception) first :phase)))
    (is (instance? Exception (->> result
                                  (filter :exception)
                                  first
                                  :exception)))
    (is (= tns/public-map (tns/testable-fn true :fallback))
        "The original function is restored after an invalid mutant")))

(deftest test-test-function-errors-do-not-abort-the-run
  (let [result (r/run-fn-all #(throw (ex-info "Test runner failed" {}))
                             testable-fn
                             if-mutations)]
    (is (= 1 (count result)))
    (is (= :run-error (-> result first :status)))
    (is (= :test (-> result first :phase)))
    (is (= "Test runner failed"
           (-> result first :exception ex-message)))
    (is (= tns/public-map (tns/testable-fn true :fallback))
        "The original function is restored after the test runner throws")))

(deftest test-original-function-is-restored-when-the-run-aborts
  (is (thrown? Exception
               (with-redefs [r/fn-survivors
                             (fn [_test-fn testable _mutations]
                               (binding [*ns* (:namespace testable)]
                                 (eval '(defn testable-fn [a b]
                                          (if-not a public-map b))))
                               (throw (ex-info "Unexpected runner failure" {})))]
                 (r/run-fn-all test-fn testable-fn if-mutations))))
  (is (= tns/public-map (tns/testable-fn true :fallback))
      "The finally block restores the original namespace"))

(deftest test-timed-out-mutant-returns-timeout-status-and-restores-var
  (let [started (System/nanoTime)
        result (r/run-fn-all (fn []
                               (Thread/sleep 2000)
                               {:test 1 :pass 1 :fail 0})
                             testable-fn
                             if-mutations
                             {:timeout-ms 50})
        elapsed-ms (/ (- (System/nanoTime) started) 1e6)]
    (is (< elapsed-ms 1000)
        "Timed-out mutant should abort promptly instead of waiting for test-fn")
    (is (= 1 (count result)))
    (is (= :timeout (-> result first :status)))
    (is (= :test (-> result first :phase)))
    (is (= 50 (-> result first :timeout-ms)))
    (is (= 'tech.thomascothran.apophis.impl-test.testns/testable-fn
           (-> result first :symbol)))
    (is (= tns/public-map (tns/testable-fn true :fallback))
        "The original function is restored after a timeout")))

(deftest test-stackoverflow-error-in-test-fn-does-not-abort-the-run
  (let [result (r/run-fn-all (fn [] (throw (StackOverflowError. "infinite recursion")))
                             testable-fn
                             if-mutations)]
    (is (= 1 (count result)))
    (is (= :run-error (-> result first :status)))
    (is (= :test (-> result first :phase)))
    (is (instance? StackOverflowError (-> result first :exception)))
    (is (= tns/public-map (tns/testable-fn true :fallback))
        "The original function is restored after StackOverflowError")))

(deftest test-assertion-error-in-test-fn-does-not-abort-the-run
  (let [result (r/run-fn-all (fn [] (throw (AssertionError. "Assert failed")))
                             testable-fn
                             if-mutations)]
    (is (= 1 (count result)))
    (is (= :run-error (-> result first :status)))
    (is (= :test (-> result first :phase)))
    (is (instance? AssertionError (-> result first :exception)))
    (is (= tns/public-map (tns/testable-fn true :fallback))
        "The original function is restored after AssertionError")))

(deftest test-throwable-during-mutant-eval-does-not-abort-the-run
  (let [bad-testable (assoc testable-fn
                            :form '(if true
                                     (defn testable-fn [a b] a)
                                     (throw (AssertionError. "eval error"))))
        result (r/run-fn-all test-fn
                             bad-testable
                             if-mutations)]
    (is (= 1 (count result)))
    (is (= :invalid (-> result first :status)))
    (is (= :evaluation (-> result first :phase)))
    (is (instance? AssertionError (-> result first :exception)))
    (is (= tns/public-map (tns/testable-fn true :fallback))
        "The original function is restored after a Throwable during evaluation")))
