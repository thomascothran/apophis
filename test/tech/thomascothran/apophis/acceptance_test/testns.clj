(ns tech.thomascothran.apophis.acceptance-test.testns)

(defn classify
  [x]
  (if (< x 0)
    :negative
    :non-negative))
