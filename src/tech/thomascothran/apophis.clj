(ns tech.thomascothran.apophis
  (:require [tech.thomascothran.apophis.ports :as ports]
            [tech.thomascothran.apophis.mutations :as mutations]
            [tech.thomascothran.apophis.impl]))

(defn results
  "Returns every mutation result, classified with one of these statuses:
  `:survived`, `:killed`, `:timeout`, `:invalid`, or `:run-error`.

  `test-fn` runs the relevant test suite and returns a clojure.test-style
  result map containing numeric `:fail` and, optionally, `:error` counts.
  `testable` identifies the mutation target, for example
  `[:fn 'my-app/my-fn]`, `[:fn #'my-app/my-fn]`, or `[:ns 'my-app.core]`.
  Namespace targets include discoverable public, non-macro functions.

  Optional `opts` map:
  - `:timeout-ms` — per-mutant test timeout in milliseconds (default 5000;
    pass `nil` to disable)."
  ([test-fn testable]
   (results test-fn testable nil))
  ([test-fn testable opts]
   (ports/results :all test-fn
                  (ports/find-testable testable)
                  mutations/default-swaps
                  opts)))

(defn survivors
  "Returns the mutation results whose status is `:survived`.

  See `results` for parameter and result details."
  ([test-fn testable]
   (survivors test-fn testable nil))
  ([test-fn testable opts]
   (ports/survivors :all test-fn
                    (ports/find-testable testable)
                    mutations/default-swaps
                    opts)))

(comment
  ;; ...
  (survivors (constantly {:fail 0 :pass 1 :test 1})
             [:fn 'tech.thomascothran.apophis.impl-test.testns/testable-fn]))
