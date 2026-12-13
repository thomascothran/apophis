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

(defn- auto-resolve-map
  [fn-ns]
  (into {:current (ns-name fn-ns)}
        (map (fn [[alias-sym target-ns]]
               [alias-sym (ns-name target-ns)]))
        (ns-aliases fn-ns)))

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
       {:all true
        :read-eval false
        :read-cond :allow
        :features #{:clj}
        :auto-resolve-ns true
        :auto-resolve (auto-resolve-map fn-ns)})
      (catch Exception e
        (source-discovery-error!
         :source-parse-failed fn-sym
         (str "Could not parse source resource " file)
         {:file file}
         e)))))

(def ^:private supported-def-heads
  #{'defn 'defn- 'def
    'clojure.core/defn 'clojure.core/defn- 'clojure.core/def})

(defn- supported-var-form?
  [form var-name]
  (and (seq? form)
       (contains? supported-def-heads (first form))
       (symbol? (second form))
       (= (name var-name) (name (second form)))))

(defn- cached-parse-source-forms
  [forms-cache fn-sym fn-ns file]
  (if forms-cache
    (let [cache-key [(ns-name fn-ns) file]]
      (if (contains? @forms-cache cache-key)
        (get @forms-cache cache-key)
        (let [forms (parse-source-forms fn-sym fn-ns file)]
          (swap! forms-cache assoc cache-key forms)
          forms)))
    (parse-source-forms fn-sym fn-ns file)))

(defn- var->testable
  [fn-sym fn-var forms-cache]
  (let [var-meta (meta fn-var)
        {:keys [file line protocol]} var-meta
        fn-ns (:ns var-meta)]
    (when protocol
      (source-discovery-error!
       :protocol-method fn-sym
       (str "Var " fn-sym " is a protocol method and cannot be mutated directly")
       {:protocol protocol}
       nil))
    (when-not (and file line)
      (source-discovery-error!
       :source-metadata-missing fn-sym
       (str "Var " fn-sym " has no source file or line metadata")))
    (let [form (->> (cached-parse-source-forms forms-cache fn-sym fn-ns file)
                    (filter (comp (partial = line) :row meta))
                    first)]
      (when-not form
        (source-discovery-error!
         :form-not-found fn-sym
         (str "Could not find the source form for " fn-sym)
         {:file file :line line}
         nil))
      (when-not (supported-var-form? form (:name var-meta))
        (source-discovery-error!
         :unsupported-form fn-sym
         (str "Source form for " fn-sym " is not a directly mutable top-level def/defn")
         {:file file
          :line line
          :form-head (when (seq? form) (first form))}
         nil))
      ^{:type :fn}
      {:namespace fn-ns
       :symbol fn-sym
       :form form})))

(defn fn-sym->testable
  "Find the source form for a namespace-qualified function symbol."
  [fn-sym]
  (var->testable fn-sym (find-function-var fn-sym) nil))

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

(def ^:private ns-skippable-reasons
  #{:protocol-method
    :source-metadata-missing
    :form-not-found
    :unsupported-form})

(defn- skippable-ns-discovery-error?
  [ex-data-map]
  (and (= :source-discovery (:apophis/error ex-data-map))
       (or (contains? ns-skippable-reasons (:reason ex-data-map))
           (and (= :source-not-found (:reason ex-data-map))
                (contains? #{"NO_SOURCE_PATH" "NO_SOURCE_FILE"}
                           (:file ex-data-map))))))

(defn ns-sym->testable
  "Find the discoverable public, non-macro function Vars in a namespace.
  Vars that cannot be safely discovered as top-level def/defn forms (such as
  protocol methods, record/type constructors, or nested/generated definitions)
  are skipped and recorded under `:skipped`."
  [ns-sym]
  (require ns-sym)
  (let [target-ns (find-ns ns-sym)
        forms-cache (atom {})
        candidates (->> (ns-publics target-ns)
                        vals
                        (filter #(and (fn? (var-get %))
                                      (not (:macro (meta %)))))
                        (sort-by var->symbol))
        {:keys [functions skipped]}
        (reduce (fn [acc fn-var]
                  (let [fn-sym (var->symbol fn-var)]
                    (try
                      (update acc :functions conj
                              (var->testable fn-sym fn-var forms-cache))
                      (catch clojure.lang.ExceptionInfo e
                        (let [data (ex-data e)]
                          (if (skippable-ns-discovery-error? data)
                            (update acc :skipped conj
                                    {:symbol fn-sym
                                     :reason (:reason data)})
                            (throw e)))))))
                {:functions [] :skipped []}
                candidates)]
    ^{:type :ns}
    {:namespace target-ns
     :symbol ns-sym
     :functions functions
     :skipped skipped}))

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
  ([_strategy test-fn testable mutations]
   (r/run-fn-all test-fn testable mutations))
  ([_strategy test-fn testable mutations opts]
   (r/run-fn-all test-fn testable mutations opts)))

(defmethod ports/results
  [:all :ns]
  ([strategy test-fn testable mutations]
   (into []
         (mapcat #(ports/results strategy test-fn % mutations))
         (:functions testable)))
  ([strategy test-fn testable mutations opts]
   (into []
         (mapcat #(ports/results strategy test-fn % mutations opts))
         (:functions testable))))

(defn- surviving-results
  ([strategy test-fn testable mutations]
   (filter #(= :survived (:status %))
           (ports/results strategy test-fn testable mutations)))
  ([strategy test-fn testable mutations opts]
   (filter #(= :survived (:status %))
           (ports/results strategy test-fn testable mutations opts))))

(defmethod ports/survivors
  [:all :fn]
  ([strategy test-fn testable mutations]
   (surviving-results strategy test-fn testable mutations))
  ([strategy test-fn testable mutations opts]
   (surviving-results strategy test-fn testable mutations opts)))

(defmethod ports/survivors
  [:all :ns]
  ([strategy test-fn testable mutations]
   (surviving-results strategy test-fn testable mutations))
  ([strategy test-fn testable mutations opts]
   (surviving-results strategy test-fn testable mutations opts)))
