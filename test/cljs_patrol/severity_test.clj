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
   [clojure.edn :as edn]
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

(deftest tier->rules-test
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
         (severity/tier->rules rule->tier :bugs)))
  (is (= #{:deprecated-effects :defclass-as-sole-attr
           :defattrs-as-data :mixed-token-groups}
         (severity/tier->rules rule->tier :deprecations)))
  (is (= #{:unused-subs :unused-events :unused-styles
           :phantom-subs :phantom-events :role-value-spelling
           :reg-sub-=>-1-arity :reg-event-fx-db-only :reg-fx-public-fn
           :redundant-into-hiccup :empty-fragment-props :redundant-fragment
           :inline-component :inline-handler-logic
           :docstring-summary :docstring-indentation
           :docstring-leading-trailing-whitespace :docstring-repeats-name
           :css-property-order-outside-in
           :deftest-leading-article :assertion-message-inline :conditional-assertion :get-by-presence-check :lookup-helper-name
           :test-id-query-on-role
           :var-deref-in-test :js-hint-in-test :literal-constant-assertion
           :form-after-split-map :split-map-after-sibling :short-thread :nested-call-chain :cond-else-nil
           :negated-test :into-empty :plus-minus-one :negated-equality
           :unconditional-cond-threading :vec-of-map-filter :bang-prefixed-binding
           :commented-out-code :restating-comment}
         (severity/tier->rules rule->tier :cleanup)))
  (is (= #{} (severity/tier->rules rule->tier :unknown))
      "unknown tier returns empty set"))

(deftest parse-fail-on-test
  (testing "tier names"
    (is (= {:ok #{:duplicate-subs :duplicate-events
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
                  :discarded-hiccup :remounting-branch :controlled-input-dispatch}}
           (severity/parse-fail-on "bugs" rule->tier)))
    (is (= {:ok (severity/tier->rules rule->tier :deprecations)}
           (severity/parse-fail-on "deprecations" rule->tier)))
    (is (= {:ok (severity/tier->rules rule->tier :cleanup)}
           (severity/parse-fail-on "cleanup" rule->tier))))

  (testing "individual rule IDs"
    (is (= {:ok #{:phantom-subs}}
           (severity/parse-fail-on "phantom-subs" rule->tier)))
    (is (= {:ok #{:phantom-subs :phantom-events}}
           (severity/parse-fail-on "phantom-subs,phantom-events" rule->tier))))

  (testing "all expands to every classified rule"
    (is (= {:ok (set (keys rule->tier))}
           (severity/parse-fail-on "all" rule->tier))))

  (testing "mixed tiers and rules"
    (is (= {:ok (into (severity/tier->rules rule->tier :bugs)
                      [:deprecated-effects])}
           (severity/parse-fail-on "bugs,deprecated-effects" rule->tier))))

  (testing "whitespace is trimmed"
    (is (= {:ok #{:phantom-subs :phantom-events}}
           (severity/parse-fail-on " phantom-subs , phantom-events " rule->tier))))

  (testing "empty and blank input"
    (is (= {:ok #{}} (severity/parse-fail-on nil rule->tier)))
    (is (= {:ok #{}} (severity/parse-fail-on "" rule->tier)))
    (is (= {:ok #{}} (severity/parse-fail-on "   " rule->tier))))

  (testing "unknown tokens return error"
    (let [{:keys [error]} (severity/parse-fail-on "bogus" rule->tier)]
      (is (some? error))
      (is (re-find #"bogus" error)))
    (let [{:keys [error]} (severity/parse-fail-on "bugs,bogus,phantom-subs" rule->tier)]
      (is (some? error)
          "error returned even when some tokens are valid")
      (is (re-find #"bogus" error)))
    (let [{:keys [error]} (severity/parse-fail-on "bad-one,bad-two" rule->tier)]
      (is (re-find #"bad-one" error))
      (is (re-find #"bad-two" error)
          "both unknown tokens listed")))

  (testing "accepts vector input (from config file)"
    (is (= {:ok (severity/tier->rules rule->tier :bugs)}
           (severity/parse-fail-on [:bugs] rule->tier))
        "vector of keywords parsed as if comma-joined")
    (is (= {:ok #{:phantom-subs :phantom-events}}
           (severity/parse-fail-on [:phantom-subs :phantom-events] rule->tier))
        "vector of rule keywords parsed")))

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
               :deftest-leading-article :assertion-message-inline :conditional-assertion :get-by-presence-check :lookup-helper-name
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
  (let [entries (->> (severity/list-rules [spade/group] #{:unused-styles})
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

(deftest count-by-fail-on-test
  (let [results [{:duplicate-subs [{:kw :app/a}]
                  :unused-subs [{:kw :app/b} {:kw :app/c}]
                  :dynamic-sites []}]]
    (testing "splits issues by rule-key membership in fail-on-rules"
      (is (= {:blocking 1
              :warning 2}
             (severity/count-by-fail-on results #{:duplicate-subs}))))

    (testing "empty fail-on-rules counts everything as blocking"
      (is (= {:blocking 3
              :warning 0}
             (severity/count-by-fail-on results #{})))
      (is (= {:blocking 3
              :warning 0}
             (severity/count-by-fail-on results nil))))

    (testing "empty results returns zero counts"
      (is (= {:blocking 0
              :warning 0}
             (severity/count-by-fail-on [] #{:duplicate-subs}))))

    (testing "non-sequential values are skipped"
      (is (= {:blocking 0
              :warning 0}
             (severity/count-by-fail-on [{:meta 42}] #{:meta})))))

  (testing "sums counts across multiple result maps"
    (let [results [{:duplicate-subs [{:kw :a/x}]
                    :unused-subs [{:kw :a/y}]}
                   {:duplicate-subs [{:kw :b/x} {:kw :b/y}]
                    :unused-subs []}
                   {:unused-styles [{:kw :c/z}]}]]
      (is (= {:blocking 3
              :warning 2}
             (severity/count-by-fail-on results #{:duplicate-subs}))
          "3 duplicate-subs across 2 maps block; 1 unused-sub + 1 unused-style warn"))))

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

(deftest confirmation-deprecated-settings
  (doseq [[config options baseline? expected fail-level]
          [[{:fail-on [:bugs]} {} false :warning :error]
           [{} {:fail-on "cond-else-nil"} true :error :error]
           [{:disabled-rules #{:cond-else-nil}
             :fail-on [:cond-else-nil]}
            {} false :off :error]
           [{:fail-on []} {} false :warning :error]
           [{} {:fail-on ""} true :warning :info]
           [{:disabled-rules #{:cond-else-nil}} {:disabled-rules #{}} false :warning :error]
           [{:fail-on [:bugs]} {:fail-on ""} true :warning :info]]]
    (let [err (java.io.StringWriter.)
          policy (binding [*err* err] (severity/policy complete-groups config options baseline?))]
      (is (= expected (get-in policy [:levels :cond-else-nil]))
          "deprecated setting maps to the specified level")
      (is (= fail-level (:fail-level policy))
          "nonempty fail-on uses error and empty fail-on keeps run default")
      (is (= :info (get-in policy [:levels :dynamic-sites]))
          "dynamic sites keep their default")
      (is (every? #(str/includes? (str err) %) ["WARN:" "deprecated" ":rules"])
          "stderr warning shows replacement configuration")))
  (doseq [legacy [{:fail-on []} {:disabled-rules #{}}]
          modern [{:rules {}} {:fail-level :error}]
          [config options] [[(merge legacy modern) {}] [legacy modern] [modern legacy] [{} (merge legacy modern)]]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Cannot mix" (resolved config options false))
        "mixing either deprecated setting with either new setting across sources fails")))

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
  (let [catalog {:one/check {:rule :check
                             :group :one
                             :default :warning}
                 :two/check {:rule :check
                             :group :two
                             :default :error}}]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unique.*Valid values:.*:one/check.*:two/check"
                          (severity/resolve-rules catalog {:check :error}))
        "ambiguous bare key lists qualified alternatives")
    (is (= {:one/check :off} (severity/resolve-rules catalog {:one/check :off}))
        "qualified rule stays valid when bare id is ambiguous"))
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
           (severity/count-by-fail-on [{:cond-else-nil [{} {}]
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

(deftest policy-defaults-and-legacy-display
  (doseq [[config options baseline? fail-level label]
          [[{} {} false :error "info"]
           [{} {} true :info "error"]
           [{:fail-level :error} {} true :error "info"]
           [{:disabled-rules #{:unused-subs}} {} false :error "info"]
           [{} {:fail-on "bugs"} true :error "warning"]]]
    (let [policy (resolved config options baseline?)]
      (is (= fail-level (:fail-level policy))
          "mode defaults apply without explicit fail level")
      (is (= label (severity/label policy :dynamic-sites))
          "legacy baseline label is retained only for deprecated fail-on")))
  (let [err (java.io.StringWriter.)]
    (binding [*err* err]
      (severity/policy [spade/group] {:disabled-rules #{:unused-styles}} {} false))
    (is (str/includes? (str err) ":spade/unused-styles :off")
        "migration warning spells qualified keys in ordinary map form"))
  (let [entries (mapcat val (severity/list-rules [spade/group] #{:unused-styles}))
        levels (into {} (map (juxt :rule :level)) entries)]
    (is (= :off (:unused-styles levels))
        "legacy list argument shows off level")
    (is (= :error (:pseudo-in-main-map levels))
        "legacy list argument preserves enabled default")))

(deftest invalid-key-hints-include-only-unique-bare-keys
  (let [catalog {:one/check {:rule :check
                             :group :one
                             :default :warning}
                 :two/check {:rule :check
                             :group :two
                             :default :error}
                 :one/probe {:rule :probe
                             :group :one
                             :default :info}}
        message (try (severity/resolve-rules catalog {:missing :error})
                     nil
                     (catch clojure.lang.ExceptionInfo e (ex-message e)))
        valid (second (str/split message #"Valid values: "))]
    (is (str/includes? valid ":probe")
        "unique bare key is included in valid values")
    (is (not (re-find #"(?:^|, ):check(?:,|$)" valid))
        "ambiguous bare key is omitted from valid values")))

(deftest migration-warning-expresses-only-legacy-selection
  (doseq [baseline? [false true]
          [config options expected]
          [[{:disabled-rules #{:unused-styles}} {} {:rules {:spade/unused-styles :off}}]
           [{} {:fail-on ""} {:rules {}}]
           [{:fail-on [:deprecations]} {}
            {:rules {:tier/bugs :warning
                     :tier/deprecations :error
                     :tier/cleanup :warning}
             :fail-level :error}]
           [{} {:fail-on "all"}
            {:rules {:tier/bugs :error
                     :tier/deprecations :error
                     :tier/cleanup :error}
             :fail-level :error}]
           [{:disabled-rules #{:unused-styles}} {:fail-on "unused-styles"}
            {:rules {:tier/bugs :warning
                     :tier/deprecations :warning
                     :tier/cleanup :warning
                     :spade/unused-styles :off}
             :fail-level :error}]]]
    (let [err (java.io.StringWriter.)]
      (binding [*err* err]
        (severity/policy complete-groups config options baseline?))
      (is (= expected (some-> (re-find #" Use (\{.*\})\." (str err)) second edn/read-string))
          "migration warning includes only selected settings"))))

(deftest deprecated-policy-resolves-against-enabled-groups
  (let [policy (severity/policy complete-groups {} {:fail-on "deprecations"} false [a11y/group])]
    (is (severity/blocking? policy :a11y/img-alt-missing)
        "empty enabled tier keeps group default")
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown --fail-on"
                          (severity/policy complete-groups {} {:fail-on "unused-styles"} false [a11y/group]))
        "excluded rule is rejected by legacy resolution")))

(deftest configured-fail-level-cannot-be-hidden
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":warn.*:warning"
                        (resolved {:fail-level :warn} {:fail-level :error} false))
      "invalid configured fail level is checked before valid override"))

(deftest duplicate-bare-ids-have-independent-qualified-levels
  (let [catalog {:one/check {:rule :check
                             :group :one
                             :tier :bugs
                             :default :warning}
                 :two/check {:rule :check
                             :group :two
                             :tier :bugs
                             :default :warning}}]
    (with-redefs [severity/rule-catalog (constantly catalog)]
      (let [policy (severity/policy [] {:rules {:one/check :off
                                                :two/check :error}}
                                    {} false)]
        (is (= :off (get-in policy [:levels :one/check]))
            "first qualified rule stays off")
        (is (= :error (get-in policy [:levels :two/check]))
            "second qualified rule stays error")
        (is (not (contains? (:levels policy) :check))
            "ambiguous bare rule has no internal alias")
        (is (= #{:one/check} (severity/off-rules policy))
            "off set retains qualified identity")
        (is (= #{:two/check} (severity/blocking-rules policy))
            "blocking set retains qualified identity")))))

(deftest baseline-identity-uses-qualified-levels
  (let [identity {:rule :check
                  :file "view.cljs"
                  :form "[:img]"}
        policy {:levels {:one/check :warning
                         :two/check :error}
                :fail-level :error}]
    (is (false? (severity/blocking-identity? (assoc policy :identity-keys {identity #{:one/check}}) identity))
        "nonblocking group remains nonblocking")
    (is (true? (severity/blocking-identity? (assoc policy :identity-keys {identity #{:one/check :two/check}}) identity))
        "shared bare identity blocks when any contributing group blocks")))

(deftest invalid-fail-level-hints-match-input-source
  (doseq [[config options expected] [[{:fail-level :warn} {} ":error, :info, :warning"]
                                     [{} {:fail-level :warn} "error, info, warning"]]]
    (let [message (try (resolved config options false)
                       nil
                       (catch clojure.lang.ExceptionInfo e (ex-message e)))]
      (is (= expected (second (str/split message #"Valid values: ")))
          "fail-level alternatives match config or cli syntax"))))

(deftest invalid-disabled-rule-hints-match-input-source
  (doseq [[config options expected unknown] [[{:disabled-rules #{:unused-style}} {} ":unused-styles" ":unused-style"]
                                             [{} {:disabled-rules #{:unused-style}} "unused-styles" "unused-style"]]]
    (let [message (try (resolved config options false)
                       nil
                       (catch clojure.lang.ExceptionInfo e (ex-message e)))]
      (is (str/includes? message (str "Unknown disabled rule ids: " unknown))
          "unknown disabled id matches input syntax")
      (is (str/includes? (second (str/split message #"Known rule ids: ")) expected)
          "disabled-rule hints retain catalog and input syntax"))))
