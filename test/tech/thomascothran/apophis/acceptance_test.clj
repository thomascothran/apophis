(ns tech.thomascothran.apophis.acceptance-test
  (:require [clojure.test :as test :refer [deftest is]]
            [tech.thomascothran.apophis :as apophis]
            [tech.thomascothran.apophis.acceptance-test.testns :as subject]))

(deftest positive-input-test
  (is (= :non-negative (subject/classify 1))))

(deftest negative-input-test
  (is (= :negative (subject/classify -1))))

(deftest zero-input-test
  (is (= :non-negative (subject/classify 0))))

(defn- test-runner
  [test-vars]
  (fn []
    (binding [test/*report-counters* (ref test/*initial-report-counters*)]
      (with-redefs [test/report
                    (fn [{:keys [type]}]
                      (when (#{:pass :fail :error} type)
                        (test/inc-report-counter type)))]
        (test/test-vars test-vars))
      @test/*report-counters*)))

(deftest weak-and-strong-suite-acceptance-test
  (let [testable [:fn 'tech.thomascothran.apophis.acceptance-test.testns/classify]
        weak-survivors (apophis/survivors
                        (test-runner [#'positive-input-test])
                        testable)]
    (is (= 1 (count weak-survivors)))
    (is (= '(defn classify
              [x]
              (if (clojure.core/= x 0)
                :negative
                :non-negative))
           (-> weak-survivors first :mutation)))
    (is (= :negative (subject/classify -1))
        "The original function is restored after the weak suite")

    (let [strong-survivors (apophis/survivors
                            (test-runner [#'positive-input-test
                                          #'negative-input-test
                                          #'zero-input-test])
                            testable)]
      (is (empty? strong-survivors))
      (is (= :negative (subject/classify -1))
          "The original function is restored after the strong suite"))))
