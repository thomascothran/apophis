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

(deftest test-errors-kill-mutants
  (is (empty? (a/survivors (constantly {:error 1 :fail 0 :pass 0 :test 1})
                           [:fn 'tech.thomascothran.apophis.impl-test.testns/testable-fn]))))
