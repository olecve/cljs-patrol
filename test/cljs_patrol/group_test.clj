(ns cljs-patrol.group-test
  (:require
   [cljs-patrol.group :as group]
   [cljs-patrol.groups.a11y :as a11y]
   [cljs-patrol.groups.tests :as tests]
   [clojure.string :as str]
   [clojure.test :refer [deftest is]]))

(deftest docs-ref-test
  (is (= "v0.0.38" (group/docs-ref "0.0.38"))
      "release links its own tag")
  (is (= "main" (group/docs-ref "dev"))
      "build from source links main"))

(deftest docs-url-test
  (is (str/ends-with? (group/docs-url a11y/group :img-alt-missing)
                      (str "/blob/" (group/docs-ref group/tool-version) "/docs/rules/a11y.md#img-missing-alt"))
      "url names version, group page and rule anchor")
  (is (nil? (group/docs-url a11y/group :no-such-rule))
      "rule without section has no url"))

(deftest guides-test
  (is (= {:text (:img-alt-missing (group/suggestions a11y/group))
          :docs (group/docs-url a11y/group :img-alt-missing)}
         (:img-alt-missing (group/guides a11y/group)))
      "guide pairs suggestion with its docs url"))

(deftest rule-platforms-inherit-group-default
  (is (= {} (group/rule-platforms a11y/group))
      "group without overrides uses empty map")
  (is (= #{:cljs} (group/platforms-for-rule a11y/group :img-alt-missing))
      "UI rule inherits ClojureScript default")
  (is (= #{:clj :cljs} (group/platforms-for-rule tests/group :conditional-assertion))
      "language rule inherits both platforms"))

(deftest test-rule-platform-overrides
  (is (= {:js-hint-in-test #{:cljs}}
         (group/rule-platforms tests/group))
      "only externs hint rule overrides default")
  (is (= #{:cljs} (group/platforms-for-rule tests/group :js-hint-in-test))
      "externs hint applies only to ClojureScript")
  (is (= #{:clj :cljs} (group/platforms-for-rule tests/group :var-deref-in-test))
      "var deref rule holds on both platforms"))

(defn- platform-group [default overrides]
  (reify group/RuleGroup
    (group-id [_] :platform-probe)
    (group-name [_] "Platform probe")
    (parse-handlers [_] {})
    (analyze [_ _] {})
    (summary-lines [_ _] [])
    (failed? [_ _] false)
    (suggestions [_] {})
    (docs-anchors [_] {})
    (rule->tier [_] {:probe :cleanup})
    (default-levels [_] {})
    (platforms [_] default)
    (file-extensions [_] #{".clj" ".cljs" ".cljc"})
    group/RulePlatforms
    (rule-platforms [_] overrides)))

(deftest platform-validation-rejects-unknown-override
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown rule"
                        (group/validate-platforms (platform-group #{:clj :cljs} {:unknown-rule #{:cljs}})))
      "override must name a declared rule"))

(deftest platform-validation-rejects-invalid-platform-sets
  (doseq [supported [nil [] #{} #{:cljr} #{:clj :cljr}]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"non-empty set"
                          (group/validate-platforms (platform-group supported {})))
        (str "rejects invalid group default " supported))))

(deftest platform-validation-rejects-widening-override
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must narrow"
                        (group/validate-platforms (platform-group #{:cljs} {:probe #{:clj}})))
      "ClojureScript group cannot give a rule another platform")
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must narrow"
                        (group/validate-platforms (platform-group #{:cljs} {:probe #{:clj :cljs}})))
      "override cannot add a platform"))

(deftest platform-validation-rejects-override-equal-to-group
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must narrow"
                        (group/validate-platforms (platform-group #{:clj :cljs} {:probe #{:clj :cljs}})))
      "override that repeats the group's platforms says nothing"))

(deftest platform-validation-accepts-narrowing-override
  (is (nil? (group/validate-platforms (platform-group #{:clj :cljs} {:probe #{:cljs}})))
      "group for both platforms may narrow a rule"))

(deftest platform-validation-rejects-invalid-group-default-under-overrides
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Group needs a non-empty set"
                        (group/validate-platforms (platform-group #{:clj :cljs :bb} {:probe #{:cljs}})))
      "invalid group default is caught even when every rule overrides it"))

(deftest platform-validation-rejects-invalid-override
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"non-empty set"
                        (group/validate-platforms (platform-group #{:clj :cljs} {:probe #{}})))
      "override must supply valid platforms"))

(deftest platform-gate-preserves-metadata
  (let [item {:kw 'probe
              :row 3}
        result {:count 1
                :note "metadata"
                :dynamic-sites [item]}]
    (is (= result (group/filter-platforms a11y/group result))
        "scalar metadata and observations without a file stay unchanged")))

(deftest platform-gate-rejects-unsupported-files
  (is (= {:img-alt-missing []}
         (group/filter-platforms a11y/group
                                 {:img-alt-missing [{:file "view.clj"} {:file "view.edn"}]}))
      "UI rule excludes JVM and unknown file types"))

(deftest platform-gate-keeps-clj-only-rules-in-cljc
  (let [clj {:file "example.clj"
             :row 1}
        cljc {:file "example.cljc"
              :row 2}]
    (is (= {:probe [clj cljc]}
           (group/filter-platforms (platform-group #{:clj :cljs} {:probe #{:clj}})
                                   {:probe [clj cljc {:file "example.cljs"}]}))
        "either supported platform keeps shared-file finding")))

(defn- experimental-group [defaults experimental]
  (reify
    group/RuleGroup
    (group-id [_] :lab)
    (group-name [_] "Lab")
    (parse-handlers [_] {})
    (analyze [_ _] {})
    (summary-lines [_ _] [])
    (failed? [_ _] false)
    (suggestions [_] {})
    (docs-anchors [_] {})
    (rule->tier [_] {})
    (default-levels [_] defaults)
    (platforms [_] #{:cljs})
    (file-extensions [_] #{".cljs"})
    group/RuleExperimental
    (experimental-rules [_] experimental)))

(deftest experimental-validation-accepts-off-experimental-rule
  (is (nil? (group/validate-experimental (experimental-group {:trial :off
                                                              :steady :warning}
                                                             #{:trial})))))

(deftest experimental-validation-rejects-unknown-rule
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Experimental rule is unknown"
                        (group/validate-experimental (experimental-group {:steady :warning} #{:trial})))))

(deftest experimental-validation-rejects-experimental-rule-that-is-on
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"defaults to :off"
                        (group/validate-experimental (experimental-group {:trial :warning} #{:trial})))))

(deftest experimental-validation-rejects-off-rule-that-is-not-experimental
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"defaults to :off"
                        (group/validate-experimental (experimental-group {:steady :off} #{})))))
