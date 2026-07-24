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

(defn- rebuild-form
  [node children]
  (let [rebuilt (cond
                  (list? node) (apply list children)
                  (map-entry? node) (vec children)
                  (seq? node) (doall children)
                  :else (into (empty node) children))]
    (if-let [m (meta node)]
      (with-meta rebuilt m)
      rebuilt)))

(defn- form-zip
  [form]
  (z/zipper coll? seq rebuild-form form))

(defn- quoted-form?
  [node]
  (and (seq? node)
       (= 'quote (first node))))

(defn- next-after-subtree
  [loc]
  (let [depth (count (z/path loc))]
    (loop [next-loc (z/next loc)]
      (if (or (z/end? next-loc)
              (<= (count (z/path next-loc)) depth))
        next-loc
        (recur (z/next next-loc))))))

(defn spawn-mutants
  [mutations form]
  (loop [mutants #{}
         loc (form-zip form)]
    (let [mutants' (->> (mutation-replacements mutations (z/node loc))
                        (map #(z/root (z/replace loc %)))
                        (into mutants))]
      (if (z/end? loc)
        mutants'
        (recur mutants'
               (if (quoted-form? (z/node loc))
                 (next-after-subtree loc)
                 (z/next loc)))))))

(defmethod ports/spawn-mutants
  :default
  [mutations forms]
  (spawn-mutants mutations forms))

(defn- source-discovery-error!
  ([reason fn-sym message]
   (source-discovery-error! reason fn-sym message nil nil))
  ([reason fn-sym message data cause]
   (throw (ex-info message
                   (merge {:apophis/error :source-discovery
                           :reason reason
                           :symbol fn-sym}
                          data)
                   cause))))

(defn- var->symbol
  [fn-var]
  (let [{:keys [ns name]} (meta fn-var)]
    (symbol (str (ns-name ns)) (str name))))

(defn- find-function-var
  [fn-sym]
  (when-not (and (symbol? fn-sym) (namespace fn-sym))
    (source-discovery-error!
     :invalid-symbol fn-sym
     "Function targets must be namespace-qualified symbols"))
  (let [ns-sym (symbol (namespace fn-sym))]
    (when-not (find-ns ns-sym)
      (try
        (require ns-sym)
        (catch Exception e
          (source-discovery-error!
           :namespace-not-found fn-sym
           (str "Could not load namespace " ns-sym)
           {:namespace ns-sym}
           e))))
    (or (find-var fn-sym)
        (source-discovery-error!
         :var-not-found fn-sym
         (str "Could not find Var " fn-sym)))))

(defn- parse-source-forms
  [fn-sym fn-ns file]
  (let [source (io/resource file)]
    (when-not source
      (source-discovery-error!
       :source-not-found fn-sym
       (str "Could not find source resource " file)
       {:file file}
       nil))
    (try
      (e/parse-string-all
       (slurp source)
       {:read-cond :allow
        :features #{:clj}
        :auto-resolve-ns true
        :auto-resolve {:current (ns-name fn-ns)
                       :all true}
        :syntax-quote true})
      (catch Exception e
        (source-discovery-error!
         :source-parse-failed fn-sym
         (str "Could not parse source resource " file)
         {:file file}
         e)))))

(defn fn-sym->testable
  "Find the source form for a namespace-qualified function symbol."
  [fn-sym]
  (let [fn-var (find-function-var fn-sym)
        {:keys [file line]} (meta fn-var)
        fn-ns (:ns (meta fn-var))]
    (when-not (and file line)
      (source-discovery-error!
       :source-metadata-missing fn-sym
       (str "Var " fn-sym " has no source file or line metadata")))
    (let [form (->> (parse-source-forms fn-sym fn-ns file)
                    (filter (comp (partial = line) :row meta))
                    first)]
      (when-not form
        (source-discovery-error!
         :form-not-found fn-sym
         (str "Could not find the source form for " fn-sym)
         {:file file :line line}
         nil))
      ^{:type :fn}
      {:namespace fn-ns
       :symbol fn-sym
       :form form})))

(defmethod ports/find-testable
  [:fn #?(:clj clojure.lang.Symbol
          :cljs Symbol)]
  [args]
  (fn-sym->testable (second args)))

#?(:clj
   (defmethod ports/find-testable
     [:fn clojure.lang.Var]
     [args]
     (fn-sym->testable (var->symbol (second args)))))

(defn ns-sym->testable
  "Find the public, non-macro function Vars in a namespace."
  [ns-sym]
  (require ns-sym)
  (let [target-ns (find-ns ns-sym)
        functions (->> (ns-publics target-ns)
                       vals
                       (filter #(and (fn? (var-get %))
                                     (not (:macro (meta %)))))
                       (mapv #(fn-sym->testable (var->symbol %))))]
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
