(ns tech.thomascothran.apophis.impl
  (:require [clojure.zip :as z]
            [clojure.java.io :as io]
            [edamame.core :as e]
            [tech.thomascothran.apophis.internal.runner :as r]
            [tech.thomascothran.apophis.ports :as ports]))

(defn- mutation-replacements
  [mutations node]
  (let [alternate (when (symbol? node)
                    (if (= "clojure.core" (namespace node))
                      (symbol (name node))
                      (when-not (namespace node)
                        (symbol "clojure.core" (name node)))))]
    (or (get mutations node)
        (when alternate
          (get mutations alternate)))))

(defn spawn-mutants
  [mutations form]
  (loop [mutants #{}
         loc (z/seq-zip form)]
    (let [mutants' (->> (mutation-replacements mutations (z/node loc))
                        (map #(z/root (z/replace loc %)))
                        (into mutants))]
      (if (z/end? loc)
        mutants'
        (recur mutants' (z/next loc))))))

(defmethod ports/spawn-mutants
  :default
  [mutations forms]
  (spawn-mutants mutations forms))

(defn fn-sym->testable
  "For a given function var, find its source"
  [fn-sym]
  (let [fn-var (find-var fn-sym)

        {:keys [file line]} (meta fn-var)

        fn-ns (find-ns (symbol (namespace (symbol fn-var))))

        file-contents (slurp (io/resource file))

        ns-forms (e/parse-string-all
                  file-contents
                  {:auto-resolve-ns true
                   :auto-resolve {:current
                                  (symbol (str fn-ns)) ; resolve the current namespace
                                  :all true} ; resolve all symbols
                   :syntax-quote true})

        form
        (->> ns-forms
             (filter (comp (partial = line) :row meta))
             first)]
    ^{:type :fn}
    {:namespace fn-ns
     :symbol fn-sym
     :form form}))

(defmethod ports/find-testable
  [:fn #?(:clj clojure.lang.Symbol
          :cljs Symbol)]
  [args]
  (fn-sym->testable (second args)))

(defn ns-sym->testable
  "Find the public, non-macro function Vars in a namespace."
  [ns-sym]
  (require ns-sym)
  (let [target-ns (find-ns ns-sym)
        functions (->> (ns-publics target-ns)
                       vals
                       (filter #(and (fn? (var-get %))
                                     (not (:macro (meta %)))))
                       (mapv #(fn-sym->testable (symbol %))))]
    ^{:type :ns}
    {:namespace target-ns
     :symbol ns-sym
     :functions functions}))

(defmethod ports/find-testable
  [:ns #?(:clj clojure.lang.Symbol
          :cljs Symbol)]
  [args]
  (ns-sym->testable (second args)))

(comment
  (ports/find-testable
   [:fn 'tech.thomascothran.apophis.impl-test.testns/testable-fn]))

(defmethod ports/results
  [:all :fn]
  [_strategy test-fn testable mutations]
  (r/run-fn-all test-fn testable mutations))

(defmethod ports/results
  [:all :ns]
  [strategy test-fn testable mutations]
  (into []
        (mapcat #(ports/results strategy test-fn % mutations))
        (:functions testable)))

(defn- surviving-results
  [strategy test-fn testable mutations]
  (filter #(= :survived (:status %))
          (ports/results strategy test-fn testable mutations)))

(defmethod ports/survivors
  [:all :fn]
  [strategy test-fn testable mutations]
  (surviving-results strategy test-fn testable mutations))

(defmethod ports/survivors
  [:all :ns]
  [strategy test-fn testable mutations]
  (surviving-results strategy test-fn testable mutations))
