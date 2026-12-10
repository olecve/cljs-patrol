(ns cljs-patrol.integration.idioms-test
  (:require
   [cljs-patrol.core :as core]
   [cljs-patrol.disk :as disk]
   [cljs-patrol.groups.idioms :as idioms]
   [clojure.test :refer [deftest is testing]]))

(def ^:private fixture-dir "test-projects/idioms-app/src")

(defn- found
  ([] (found :nested-call-chain))
  ([rule] (-> (core/run (disk/typed-path fixture-dir) [idioms/group]) :group-results first rule)))

(deftest nested-call-chain-fixture-test
  (testing "a function defined in another file counts, referred or through an alias"
    (is (= ["referred" "aliased"] (map :test (found)))))

  (testing "carries the cleanup tier"
    (is (every? #(= :cleanup (:tier %)) (found)))))

(deftest cond-else-nil-fixture-test
  (is (= #{"plain" "reader-def-other" "aliased-cond" "as-alias-cond"} (->> (found :cond-else-nil)
                                                                           (map :test)
                                                                           set))
      "a cond the ns form may take from elsewhere is left alone, a reader conditional included"))

(deftest negated-test-fixture-test
  (is (= ["negated-plain"] (map :test (found :negated-test)))
      "a when-not the ns form excludes, or the namespace defines in another file, is no fold to ask for"))

(deftest plus-minus-one-fixture-test
  (is (= ["plus-one-plain"] (map :test (found :plus-minus-one)))
      "an inc or dec the namespace defines, declares or excludes, anywhere in it, is no step to ask for"))

(deftest negated-equality-fixture-test
  (is (= ["negated-equality-plain"] (map :test (found :negated-equality)))
      "a not= the namespace defines in another file, loads or interns is no fix to ask for"))

(deftest unconditional-cond-threading-fixture-test
  (is (= ["true-clause-plain"] (map :test (found :unconditional-cond-threading)))
      "a cond-> the ns form excludes, or a cond->> or -> the namespace defines in another file, is no thread to ask for"))

(deftest vec-of-map-filter-fixture-test
  (is (= ["vec-of-map-filter-plain"] (map :test (found :vec-of-map-filter)))
      "a filterv the ns form excludes, or a mapv the namespace defines in another file, is no call to ask for"))

(deftest bang-prefixed-binding-cljs-file
  (let [findings (found :bang-prefixed-binding)]
    (is (= #{'!server '!client '!value} (->> findings
                                             (map :kw)
                                             set))
        "cljs and both written cljc branches are read by default")
    (is (every? #(= :cleanup (:tier %)) findings)
        "binding names carry the cleanup tier")))

(deftest bang-prefixed-binding-clj-file
  (let [findings (-> (core/run (disk/typed-path fixture-dir) [(idioms/make-group nil true)])
                     :group-results first :bang-prefixed-binding)]
    (is (= #{'!value '!server '!client '!ready} (->> findings
                                                     (map :kw)
                                                     set))
        "experimental clj mode includes clj bindings alongside cljs and cljc")))
