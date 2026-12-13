(ns tech.thomascothran.apophis-test
  (:require [clojure.test :refer [deftest is]]
            [tech.thomascothran.apophis :as a]))

(deftest test-returns-survivors-when-tests-pass
  (let [result
        (a/survivors (constantly {:fail 0 :pass 1 :test 1})
                     [:fn 'tech.thomascothran.apophis.impl-test.testns/testable-fn])]
    (is (= 1 (count result)))
    (is (= :survived (-> result first :status)))
    (is (= '(defn testable-fn [a b] (clojure.core/if-not a public-map b))
           (-> result first :mutation)))))

(deftest test-results-classify-surviving-and-killed-mutants
  (is (= #{:survived}
         (->> (a/results (constantly {:fail 0 :error 0})
                         [:fn 'tech.thomascothran.apophis.impl-test.testns/testable-fn])
              (map :status)
              set)))
  (is (= #{:killed}
         (->> (a/results (constantly {:fail 1 :error 0})
                         [:fn 'tech.thomascothran.apophis.impl-test.testns/testable-fn])
              (map :status)
              set))))

(deftest test-results-target-a-namespace
  (let [results (a/results
                 (constantly {:fail 0 :error 0})
                 [:ns 'tech.thomascothran.apophis.impl-test.testns])]
    (is (= 2 (count results))
        "Only mutable public functions should produce results")
    (is (= #{'tech.thomascothran.apophis.impl-test.testns/testable-fn
             'tech.thomascothran.apophis.impl-test.testns/reader-conditional-fn}
           (set (map :symbol results))))
    (is (= #{:survived} (set (map :status results))))))

(deftest test-namespace-survivors-exclude-killed-mutants
  (is (empty?
       (a/survivors
        (constantly {:fail 1 :error 0})
        [:ns 'tech.thomascothran.apophis.impl-test.testns]))))

(deftest test-returns-no-survivors-when-tests-kill-mutants
  (is (empty? (a/survivors (constantly {:fail 1 :pass 1 :test 2})
                           [:fn 'tech.thomascothran.apophis.impl-test.testns/testable-fn]))))

(deftest test-reported-test-errors-kill-mutants
  (is (= #{:killed}
         (->> (a/results (constantly {:error 1 :fail 0 :pass 0 :test 1})
                         [:fn 'tech.thomascothran.apophis.impl-test.testns/testable-fn])
              (map :status)
              set))))

(deftest test-thrown-test-runner-errors-have-an-unknown-outcome
  (is (= #{:run-error}
         (->> (a/results #(throw (ex-info "Test infrastructure failed" {}))
                         [:fn 'tech.thomascothran.apophis.impl-test.testns/testable-fn])
              (map :status)
              set))))

(deftest test-timed-out-mutants-have-timeout-status-and-are-excluded-from-survivors
  (let [hanging-test-fn (fn []
                          (Thread/sleep 2000)
                          {:fail 0 :error 0})
        target [:fn 'tech.thomascothran.apophis.impl-test.testns/testable-fn]]
    (is (= #{:timeout}
           (->> (a/results hanging-test-fn target {:timeout-ms 50})
                (map :status)
                set)))
    (is (empty? (a/survivors hanging-test-fn target {:timeout-ms 50})))))

(deftest test-results-target-namespace-with-protocols-records-and-nested-fns
  (let [results (a/results (constantly {:fail 0 :error 0})
                           [:ns 'tech.thomascothran.apophis.source-fixture.complex-ns])]
    (is (= #{'tech.thomascothran.apophis.source-fixture.complex-ns/normal-fn
             'tech.thomascothran.apophis.source-fixture.complex-ns/fn-via-def}
           (set (map :symbol results))))
    (is (= #{:survived} (set (map :status results))))))
