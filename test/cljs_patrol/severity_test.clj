(ns cljs-patrol.severity-test
  (:require
   [cljs-patrol.core :as core]
   [cljs-patrol.group :as group]
   [cljs-patrol.groups.a11y :as a11y]
   [cljs-patrol.groups.comments :as comments]
   [cljs-patrol.groups.css-order :as css-order]
   [cljs-patrol.groups.docstrings :as docstrings]
   [cljs-patrol.groups.idioms :as idioms]
   [cljs-patrol.groups.layout :as layout]
   [cljs-patrol.groups.re-frame :as re-frame]
   [cljs-patrol.groups.react-testing-library-cljs :as react-testing-library-cljs]
   [cljs-patrol.groups.reagent :as reagent]
   [cljs-patrol.groups.spade :as spade]
   [cljs-patrol.groups.tests :as tests]
   [cljs-patrol.groups.typography :as typography]
   [cljs-patrol.severity :as severity]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]))

(def ^:private all-groups
  [re-frame/group spade/group reagent/group typography/group a11y/group docstrings/group
   css-order/group tests/group react-testing-library-cljs/group layout/group idioms/group comments/group])

(def ^:private rule->tier
  (severity/collect-rule->tier all-groups))

(deftest collect-rule->tier-test
  (testing "merges tier maps across groups"
    (is (= :bugs (get rule->tier :duplicate-subs)))
    (is (= :bugs (get rule->tier :duplicate-events)))
    (is (= :deprecations (get rule->tier :deprecated-effects)))
    (is (= :deprecations (get rule->tier :defclass-as-sole-attr)))
    (is (= :deprecations (get rule->tier :defattrs-as-data)))
    (is (= :deprecations (get rule->tier :mixed-token-groups)))
    (is (= :cleanup (get rule->tier :unused-subs)))
    (is (= :cleanup (get rule->tier :unused-events)))
    (is (= :cleanup (get rule->tier :unused-styles)))
    (is (= :cleanup (get rule->tier :phantom-subs)))
    (is (= :cleanup (get rule->tier :phantom-events))))

  (testing "info-only rules are absent from the map"
    (is (nil? (get rule->tier :dynamic-sites)))))

(deftest annotate-tiers-test
  (testing "attaches :tier to each issue based on its rule key"
    (let [result {:duplicate-subs [{:kw :app/a
                                    :file "a.cljs"
                                    :row 1}]
                  :unused-subs [{:kw :app/b
                                 :file "b.cljs"
                                 :row 2}]
                  :phantom-subs [{:kw :app/c
                                  :file "c.cljs"
                                  :row 3}]
                  :deprecated-effects [{:effect ":dispatch-n"
                                        :file "d.cljs"
                                        :row 4}]
                  :dynamic-sites [{:form "(dispatch [x])"
                                   :file "e.cljs"
                                   :row 5}]}
          annotated (severity/annotate-tiers re-frame/group result)]
      (is (= :bugs (-> annotated :duplicate-subs first :tier)))
      (is (= :cleanup (-> annotated :unused-subs first :tier)))
      (is (= :cleanup (-> annotated :phantom-subs first :tier)))
      (is (= :deprecations (-> annotated :deprecated-effects first :tier)))
      (is (nil? (-> annotated :dynamic-sites first :tier))
          "info-only rules get :tier nil")))

  (testing "spade rules"
    (let [result {:unused-styles [{:kw :app.ui/a
                                   :file "a.cljs"
                                   :row 1}]
                  :defattrs-as-data [{:kw :app.ui/b
                                      :file "b.cljs"
                                      :row 2}]}
          annotated (severity/annotate-tiers spade/group result)]
      (is (= :cleanup (-> annotated :unused-styles first :tier)))
      (is (= :deprecations (-> annotated :defattrs-as-data first :tier)))))

  (testing "reagent rule"
    (let [result {:defclass-as-sole-attr [{:kw :app.ui/a
                                           :file "a.cljs"
                                           :row 1}]}
          annotated (severity/annotate-tiers reagent/group result)]
      (is (= :deprecations (-> annotated :defclass-as-sole-attr first :tier)))))

  (testing "typography rule"
    (let [result {:mixed-token-groups [{:decl-kw :app.styles/a
                                        :file "a.cljs"
                                        :row 1}]}
          annotated (severity/annotate-tiers typography/group result)]
      (is (= :deprecations (-> annotated :mixed-token-groups first :tier)))))

  (testing "empty rule vectors stay empty"
    (let [annotated (severity/annotate-tiers re-frame/group {:unused-subs []})]
      (is (= [] (:unused-subs annotated)))))

  (testing "non-sequential values pass through unchanged"
    (let [annotated (severity/annotate-tiers re-frame/group {:meta 42})]
      (is (= 42 (:meta annotated))))))

(deftest group-rule->tier-test
  (testing "each group exposes its own tier classification"
    (is (= :bugs (-> (group/rule->tier re-frame/group) :duplicate-subs)))
    (is (= :cleanup (-> (group/rule->tier spade/group) :unused-styles)))
    (is (= :deprecations (-> (group/rule->tier reagent/group) :defclass-as-sole-attr)))
    (is (= :deprecations (-> (group/rule->tier typography/group) :mixed-token-groups)))))

(deftest list-rules-test
  (let [tiered (severity/list-rules all-groups)]
    (testing "groups every rule by tier"
      (is (= #{:duplicate-subs :duplicate-events
               :reg-event-fx-empty :reg-event-db-empty
               :reg-event-db-returning-effects
               :img-alt-missing :invalid-tabindex :invalid-role :on-click-on-non-interactive
               :empty-interactive-element
               :pseudo-in-main-map
               :consecutive-self-selectors
               :spade-ampersand-not-at-start
               :spade-keyword-combinator-selector
               :missing-accessible-name :repeated-accessible-name
               :aria-live-contradicts-role
               :aria-hidden-focusable :nested-interactive-element :non-focusable-tooltip-trigger
               :label-not-associated :aria-label-beside-visible-label :button-missing-type
               :discarded-hiccup :remounting-branch :controlled-input-dispatch}
             (->> tiered :bugs (map :rule) set)))
      (is (= #{:deprecated-effects :defclass-as-sole-attr
               :defattrs-as-data :mixed-token-groups}
             (->> tiered :deprecations (map :rule) set)))
      (is (= #{:unused-subs :unused-events :unused-styles
               :phantom-subs :phantom-events :role-value-spelling
               :reg-sub-=>-1-arity :reg-event-fx-db-only :reg-fx-public-fn
               :redundant-into-hiccup :empty-fragment-props :redundant-fragment
               :inline-component :inline-handler-logic
               :docstring-summary :docstring-indentation
               :docstring-leading-trailing-whitespace :docstring-repeats-name
               :css-property-order-outside-in
               :deftest-leading-article :assertion-message-inline :conditional-assertion :get-by-presence-check
               :lookup-helper-name
               :test-id-query-on-role
               :var-deref-in-test :js-hint-in-test :literal-constant-assertion
               :form-after-split-map :split-map-after-sibling :short-thread :nested-call-chain :cond-else-nil
               :negated-test :into-empty :plus-minus-one :negated-equality
               :unconditional-cond-threading :vec-of-map-filter :bang-prefixed-binding
               :commented-out-code :restating-comment}
             (->> tiered :cleanup (map :rule) set))))

    (testing "info-only contains rules without a tier"
      (is (contains? (->> tiered :info-only (map :rule) set) :dynamic-sites)))

    (testing "every entry has rule, group, platforms, tier, and suggestion"
      (doseq [tier [:bugs :deprecations :cleanup :info-only]
              entry (get tiered tier)]
        (is (every? entry [:rule :group :platforms :tier :suggestion])
            (str "entry under " tier " missing keys"))))))

(deftest list-rules-preserves-disabled-state
  (let [entries (->> (severity/list-rules [spade/group] (severity/policy [spade/group] {:rules {:unused-styles :off}} {} false))
                     (mapcat val)
                     (into {} (map (juxt :rule identity))))]
    (is (true? (:disabled? (get entries :unused-styles)))
        "disabled rule has explicit disabled state")
    (is (false? (:disabled? (get entries :pseudo-in-main-map)))
        "sibling rule has explicit enabled state")
    (is (= :cleanup (:tier (get entries :unused-styles)))
        "disabled rule keeps its tier")))

(deftest format-rules-links-docs-test
  (is (str/includes? (severity/format-rules (severity/list-rules [re-frame/group]))
                     "\n      https://github.com/olecve/cljs-patrol/blob/")
      "every rule line is followed by its docs url"))

(deftest list-rules-respects-group-filter-test
  (let [tiered (severity/list-rules [re-frame/group])
        all-groups (->> tiered vals (mapcat identity) (map :group) set)]
    (is (= #{:re-frame} all-groups)
        "only re-frame rules present when only re-frame group is enabled")))

(deftest format-rules-test
  (let [output (severity/format-rules (severity/list-rules all-groups))]
    (is (re-find #"bugs:" output))
    (is (re-find #"deprecations:" output))
    (is (re-find #"cleanup:" output))
    (is (re-find #"info-only" output))
    (is (re-find #":duplicate-subs" output))
    (is (re-find #":dynamic-sites" output))))

(deftest format-rules-keeps-platforms-aligned-and-truncates-suggestions
  (let [suggestion (str (apply str (repeat 80 "x")) "hidden")
        tiered {:cleanup [{:rule :probe
                           :group :sample
                           :platforms #{:cljs :clj}
                           :suggestion suggestion
                           :docs "https://example.org/rule"}]}]
    (is (= (str "\ncleanup:\n  :probe                    (sample)  [clj, cljs]  "
                (apply str (repeat 80 "x")) "...\n      https://example.org/rule")
           (severity/format-rules tiered))
        "platform column preserves tier layout, suggestion limit and docs link")))

(def ^:private complete-groups (#'core/assemble-groups {} false))

(defn- resolved
  ([config] (resolved config {} false))
  ([config options baseline?]
   (binding [*err* (java.io.StringWriter.)]
     (severity/policy complete-groups config options baseline?))))

(deftest defaults-reproduce-every-groups-check
  (doseq [g complete-groups
          :let [defaults (group/default-levels g)]]
    (is (= (set (keys (group/suggestions g))) (set (keys defaults)))
        "every rule declares its default beside its tier")
    (is (every? severity/fail-levels (vals defaults))
        "every default is a valid reporting level")
    (is (not (group/failed? g {}))
        "empty group result does not fail")
    (doseq [[rule level] defaults]
      (is (= (= :error level) (boolean (group/failed? g {rule [{}]})))
          (str "default reproduces group check for " (group/group-id g) "/" (name rule))))))

(deftest confirmation-level-precedence
  (doseq [level [:off :info :warning :error]
          [rules expected] [[{} :warning]
                            [{:tier/cleanup level} level]
                            [{:tier/cleanup :error
                              :idioms/* level} level]
                            [{:tier/cleanup :error
                              :idioms/* :off
                              :idioms/cond-else-nil level} level]]]
    (is (= expected (get-in (resolved {:rules rules}) [:levels :cond-else-nil]))
        "rule overrides group which overrides tier which overrides default")))

(deftest confirmation-flags-resolve-before-merge
  (doseq [[config options expected] [[{:rules {:cond-else-nil :off}} {:rules {:idioms/cond-else-nil :error}} :error]
                                     [{:rules {:idioms/cond-else-nil :error}} {:rules {:cond-else-nil :off}} :off]
                                     [{:rules {:idioms/* :off}} {:rules {:tier/cleanup :error}} :off]
                                     [{:rules {:idioms/* :off}} {:rules {:idioms/* :info}} :info]
                                     [{:rules {:idioms/cond-else-nil :off}} {:rules {:idioms/* :error}} :off]]]
    (is (= expected (get-in (resolved config options false) [:levels :cond-else-nil]))
        "same canonical key is replaced before specificity is applied"))
  (is (= :info (:fail-level (resolved {:fail-level :warning} {:fail-level :info} false)))
      "flag fail level replaces configured fail level"))

(deftest confirmation-invalid-settings
  (doseq [[config valid] [[{:rules {:missing :error}} [":idioms/cond-else-nil" ":idioms/*" ":tier/bugs"]]
                          [{:rules {:tier/other :error}} [":tier/bugs" ":tier/deprecations" ":tier/cleanup"]]
                          [{:rules {:cond-else-nil :warn}} [":off" ":info" ":warning" ":error"]]
                          [{:fail-level :off} [":info" ":warning" ":error"]]
                          [{:rules nil} [":idioms/cond-else-nil"]]
                          [{:rules {:cond-else-nil :off
                                    :idioms/cond-else-nil :error}} [":idioms/cond-else-nil"]]]]
    (let [message (try (resolved config) nil (catch clojure.lang.ExceptionInfo e (ex-message e)))]
      (is (and message (str/includes? message "Valid values:") (every? #(str/includes? message %) valid))
          "invalid setting lists valid values")))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":tier is reserved"
                        (severity/rule-catalog [(reify group/RuleGroup
                                                  (group-id [_] :tier)
                                                  (group-name [_] "Reserved")
                                                  (parse-handlers [_] {})
                                                  (analyze [_ _] {})
                                                  (summary-lines [_ _] [])
                                                  (failed? [_ _] false)
                                                  (suggestions [_] {})
                                                  (docs-anchors [_] {})
                                                  (rule->tier [_] {})
                                                  (default-levels [_] {})
                                                  (platforms [_] #{:cljs})
                                                  (file-extensions [_] #{".cljs"}))]))
      "tier cannot be used as group id"))

(deftest resolved-levels-drive-labels-and-counts
  (doseq [[level fail-level blocking label errors warnings]
          [[:info :info true "error" 2 0]
           [:info :warning false "info" 0 2]
           [:info :error false "info" 0 2]
           [:warning :info true "error" 2 0]
           [:warning :warning true "error" 2 0]
           [:warning :error false "warning" 0 2]
           [:error :info true "error" 2 0]
           [:error :warning true "error" 2 0]
           [:error :error true "error" 2 0]]
          :let [policy (resolved {:rules {:idioms/cond-else-nil level}
                                  :fail-level fail-level})]]
    (is (= blocking (severity/blocking? policy :cond-else-nil))
        "threshold comparison includes equal levels")
    (is (= label (severity/label policy :cond-else-nil))
        "nonblocking label retains level")
    (is (= {:blocking errors
            :warning warnings}
           (severity/count-by-level [{:cond-else-nil [{} {}]
                                      :metadata true
                                      :empty []}] policy))
        "counts use policy even when blocking set is empty"))
  (let [policy (resolved {:rules {:idioms/* :off
                                  :idioms/cond-else-nil :info}})
        entries (mapcat val (severity/list-rules complete-groups policy))
        rule (->> entries (filter #(= :cond-else-nil (:rule %))) first)]
    (is (= :info (:level rule))
        "list rules shows configured level")
    (is (= :warning (:default-level rule))
        "list rules keeps original default")
    (is (not (:disabled? rule))
        "info rule remains enabled")
    (is (= :idioms/cond-else-nil (:key rule))
        "list rules shows canonical key")
    (is (contains? (severity/off-rules policy) :plus-minus-one)
        "group off omits sibling rule")
    (is (not (contains? (severity/off-rules policy) :cond-else-nil))
        "specific info overrides group off")))

(deftest configured-fail-level-cannot-be-hidden
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":warn.*:warning"
                        (resolved {:fail-level :warn} {:fail-level :error} false))
      "invalid configured fail level is checked before valid override"))

(deftest invalid-fail-level-hints-match-input-source
  (doseq [[config options expected unknown] [[{:fail-level :warn} {} ":error, :info, :warning" ":warn"]
                                             [{} {:fail-level :warn} "error, info, warning" "warn"]]]
    (let [message (try (resolved config options false)
                       nil
                       (catch clojure.lang.ExceptionInfo e (ex-message e)))]
      (is (str/includes? message (str "Unknown fail level: " unknown "."))
          "invalid value matches config or cli syntax")
      (is (= expected (second (str/split message #"Valid values: ")))
          "fail-level alternatives match config or cli syntax"))))

(deftest rule-ids-are-unique-across-real-groups
  (let [owners (for [g complete-groups rule (keys (group/suggestions g))] [rule (group/group-id g)])
        duplicates (->> owners
                        (group-by first)
                        (into {} (filter (fn [[_ entries]] (> (count entries) 1)))))]
    (is (= {} duplicates)
        "rule ids belong to exactly one group")))

(deftest policy-defaults-and-info-label
  (doseq [[config baseline? fail-level label] [[{} false :error "info"]
                                               [{} true :info "error"]
                                               [{:fail-level :error} true :error "info"]]]
    (let [policy (resolved config {} baseline?)]
      (is (= fail-level (:fail-level policy))
          "mode selects default fail level")
      (is (= label (severity/label policy :dynamic-sites))
          "info label follows threshold"))))

(deftest removed-disabled-rules-config-is-error
  (doseq [[input expected] [[#{:unused-styles} "{:rules {:spade/unused-styles :off}}"]
                            [#{:spade/unused-styles :dynamic-sites}
                             "{:rules {:re-frame/dynamic-sites :off, :spade/unused-styles :off}}"]
                            [#{} "{:rules {}}"]
                            [nil "{:rules {}}"]
                            [true "{:rules {}}"]]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          (re-pattern (java.util.regex.Pattern/quote
                                       (str ":disabled-rules was removed in 0.0.70; use " expected)))
                          (resolved {:disabled-rules input
                                     :rules {}}))
        "removed key errors even with empty or malformed input")))

(deftest removed-fail-on-config-is-error
  (doseq [[input expected] [[[:deprecations] "{:rules {:tier/deprecations :error}, :fail-level :error}"]
                            [[:unused-styles] "{:rules {:spade/unused-styles :error}, :fail-level :error}"]
                            [[:all] (str "{:rules {:tier/bugs :error, :tier/cleanup :error, :tier/deprecations :error}, "
                                         ":fail-level :error}")]
                            [[] "{:rules {}, :fail-level :error}"]
                            [nil "{:rules {}, :fail-level :error}"]]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
                          (re-pattern (java.util.regex.Pattern/quote
                                       (str ":fail-on was removed in 0.0.70; use " expected)))
                          (resolved {:fail-on input}))
        "replacement preserves selection without run-specific levels")))

(deftest removed-disable-rules-cli-error-keeps-qualified-selection
  (is (thrown-with-msg? clojure.lang.ExceptionInfo
                        (re-pattern (str "--disable-rules was removed in 0.0.70; use --rules '"
                                         "\\{:missing/check :off, :spade/unused-styles :off\\}'"))
                        (severity/removed-setting! (severity/rule-catalog complete-groups)
                                                   :disabled-rules " spade/unused-styles, missing/check, " true))
      "replacement keeps full supplied tokens and removes blank tokens"))

(deftest removed-fail-on-cli-error-names-both-flags
  (is (thrown-with-msg? clojure.lang.ExceptionInfo
                        #"--fail-on was removed in 0.0.70; use --rules '\{:tier/bugs :error\}' --fail-level error"
                        (severity/removed-setting! (severity/rule-catalog complete-groups) :fail-on "bugs" true))
      "replacement uses cli syntax"))
