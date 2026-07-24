(ns build
  (:refer-clojure :exclude [test])
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.tools.build.api :as b]
            [deps-deploy.deps-deploy :as dd]))

(def lib 'tech.thomascothran/apophis)
(def version (format "0.1.%s" (b/git-count-revs nil)))
(def class-dir "target/classes")

(defn test "Run all the tests." [opts]
  (let [basis    (b/create-basis {:aliases [:test]})
        cmds     (b/java-command
                  {:basis      basis
                   :main      'clojure.main
                   :main-args ["-m" "kaocha.runner"]})
        {:keys [exit]} (b/process cmds)]
    (when-not (zero? exit) (throw (ex-info "Tests failed" {}))))
  opts)

(defn- pom-template [version]
  [[:description "Mutation testing tools for Clojure."]
   [:url "https://github.com/thomascothran/apophis"]
   [:licenses
    [:license
     [:name "Eclipse Public License 1.0"]
     [:url "https://www.eclipse.org/legal/epl-v10.html"]]]
   [:developers
    [:developer
     [:name "Thomas Cothran"]
     [:email "tmcothran@gmail.com"]]]
   [:scm
    [:url "https://github.com/thomascothran/apophis"]
    [:connection "scm:git:https://github.com/thomascothran/apophis.git"]
    [:developerConnection "scm:git:ssh://git@github.com/thomascothran/apophis.git"]
    [:tag "HEAD"]]])

(defn- jar-opts [opts]
  (assoc opts
         :lib lib   :version version
         :jar-file  (format "target/%s-%s.jar" lib version)
         :basis     (b/create-basis {})
         :class-dir class-dir
         :target    "target"
         :src-dirs  ["src"]
         :pom-data  (pom-template version)))

(defn jar "Build the JAR." [opts]
  (b/delete {:path "target"})
  (let [opts (jar-opts opts)]
    (println "\nWriting pom.xml...")
    (b/write-pom opts)
    (println "\nCopying source and license...")
    (b/copy-dir {:src-dirs ["resources" "src"] :target-dir class-dir})
    (b/copy-file {:src "LICENSE" :target (str class-dir "/LICENSE")})
    (println "\nBuilding JAR..." (:jar-file opts))
    (b/jar opts)
    opts))

(defn ci "Run the CI pipeline of tests (and build the JAR)." [opts]
  (test opts)
  (jar opts))

(defn install "Build and install the JAR locally." [opts]
  (let [opts (jar opts)]
    (b/install opts)
    opts))

(defn- deploy-artifact!
  [{:keys [jar-file] :as opts}]
  (dd/deploy {:installer :remote
              :artifact (b/resolve-path jar-file)
              :pom-file (b/pom-path (select-keys opts [:lib :class-dir]))})
  opts)

(defn deploy "Build and deploy the JAR to Clojars." [opts]
  (deploy-artifact! (jar opts)))

(defn- validate-clean-worktree!
  []
  (when-not (str/blank? (b/git-process {:git-args ["status" "--porcelain"]}))
    (throw (ex-info "Refusing to release from a dirty Git worktree"
                    {:reason :dirty-worktree}))))

(defn- validate-release-version!
  []
  (when (str/ends-with? version "-SNAPSHOT")
    (throw (ex-info "Refusing to release a SNAPSHOT version"
                    {:reason :snapshot-version
                     :version version}))))

(defn- validate-clojars-credentials!
  []
  (let [missing (->> ["CLOJARS_USERNAME" "CLOJARS_PASSWORD"]
                     (filter #(str/blank? (System/getenv %)))
                     vec)]
    (when (seq missing)
      (throw (ex-info
              (str "Missing required Clojars credentials: "
                   (str/join ", " missing))
              {:reason :missing-clojars-credentials
               :missing missing})))))

(defn- validate-artifact!
  [{:keys [jar-file] :as opts}]
  (let [pom-file (b/pom-path (select-keys opts [:lib :class-dir]))
        required-files [jar-file pom-file (str class-dir "/LICENSE")]
        missing (->> required-files
                     (remove #(.isFile (io/file %)))
                     vec)]
    (when (seq missing)
      (throw (ex-info "Release artifact is incomplete"
                      {:reason :incomplete-artifact
                       :missing missing})))
    opts))

(defn release
  "Test, build, validate, and deploy an immutable release to Clojars."
  [opts]
  (validate-clean-worktree!)
  (validate-release-version!)
  (validate-clojars-credentials!)
  (test opts)
  (-> opts
      jar
      validate-artifact!
      deploy-artifact!))
