# Apophis

Mutation inspired testing tools for Clojure.

## Design Goals

### Choose what you want to test

Choose whether to test an individual function, namespace, or project.

### Assess quality of code base

Use mutation tests to check the quality of code bases at the namespace level.

### Pluggable

Extend apophis to test pull requests or commits. Plug in different mutations at your choosing.

## API

```clojure
(ns my.test.ns
  (:require [clojure.test :as test]
            [tech.thomascothran.apophis :as apophis]))

(defn run-app-tests []
  (test/run-tests 'my.test.stuff-test))

;; Target one function.
(apophis/results run-app-tests
                 [:fn 'my.test.stuff/my-fn])

;; Function targets also accept Vars: [:fn #'my.test.stuff/my-fn].

;; Target every discoverable public, non-macro function in a namespace.
(apophis/results run-app-tests
                 [:ns 'my.test.stuff])

;; Return only mutants for which the tests still pass.
(apophis/survivors run-app-tests
                   [:ns 'my.test.stuff])

;; Configure the per-mutant test timeout in milliseconds (default 5000;
;; pass `nil` to disable).
(apophis/results run-app-tests
                 [:ns 'my.test.stuff]
                 {:timeout-ms 10000})
```

Each result has a `:status` of `:survived`, `:killed`, `:timeout`,
`:invalid`, or `:run-error`. A `:timeout` means the mutant exceeded
`:timeout-ms` (excluded from `survivors`), and a `:run-error` means the test
runner itself threw, so the mutant's outcome is unknown.

Namespace targets (`[:ns ...]`) mutate discoverable top-level `def`/`defn`
functions and skip non-discoverable or unsafe Vars such as protocol methods,
`defrecord`/`deftype` constructors, and nested or macro-generated definitions.

## Releasing

Releases use immutable versions in the form `0.1.<git-commit-count>`. The
release task requires a clean Git worktree and Clojars credentials in
`CLOJARS_USERNAME` and `CLOJARS_PASSWORD`.

Store a Clojars deploy token outside the repository in
`~/.secrets/.clojars`, then release with:

```bash
env $(cat ~/.secrets/.clojars | xargs) clojure -T:build release
```

The release task runs the tests, builds and validates the JAR and POM, and
deploys that exact tested artifact. To validate locally without deploying:

```bash
clojure -T:build install
```

Clojars coordinate: `tech.thomascothran/apophis`.

## License

Copyright © Thomas Cothran

Distributed under the Eclipse Public License 1.0. See [LICENSE](LICENSE).
