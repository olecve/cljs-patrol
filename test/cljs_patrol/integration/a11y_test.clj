(ns cljs-patrol.integration.a11y-test
  (:require
   [cljs-patrol.baseline :as baseline]
   [cljs-patrol.core :as core]
   [cljs-patrol.disk :as disk]
   [cljs-patrol.groups.a11y :as a11y]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]))

(def ^:private fixture-dir "test-projects/a11y-app/src/blogapp")

(defn- rows [items]
  (->> items
       (map :row)
       frequencies))

(deftest img-alt-missing-fixture-test
  (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir) [a11y/group])
        {:keys [img-alt-missing]} (first group-results)
        by-row (rows img-alt-missing)]

    (testing "flags [:img] with no attrs"
      (is (contains? by-row 28)
          "bad-no-attrs case — [:img] with no attrs slot"))

    (testing "flags [:img {...}] literal map without :alt"
      (is (contains? by-row 31)
          "bad-attrs-without-alt case — literal attrs map missing :alt key"))

    (testing "flags Hiccup .class shorthand without :alt"
      (is (contains? by-row 34)
          "bad-hiccup-class-without-alt case — :img.thumb with no :alt"))

    (testing "flags empty literal attrs map"
      (is (contains? by-row 38)
          "bad-empty-attrs case — [:img {}] literal empty map"))

    (testing "flags every :img on a line that has multiple siblings"
      (is (= 2 (get by-row 43))
          "bad-two-on-same-line case — two [:img] on row 43 both flagged"))

    (testing "flags [:img {::alt \"...\"}] — ::alt is not the HTML :alt attribute"
      (is (contains? by-row 47)
          "ok-namespaced-alt-key-does-not-satisfy case — ::foo/alt ≠ :alt"))

    (testing "does not flag [:img {:alt \"...\"}]"
      (is (not (contains? by-row 4))
          "ok-with-alt case — [:img {:src ... :alt \"Blogapp logo\"}]")
      (is (not (contains? by-row 12))
          "ok-hiccup-class-with-alt case — :img.hero with :alt")
      (is (not (contains? by-row 16))
          "ok-hiccup-id-with-alt case — :img#avatar with :alt"))

    (testing "does not flag decorative :alt \"\""
      (is (not (contains? by-row 8))
          "ok-decorative case — :alt \"\" is valid per WCAG for decorative images"))

    (testing "does not flag quoted-vector Hiccup"
      (is (not (contains? by-row 21))
          "ok-quoted-vector-skipped case — '[:img] is data, not a live Hiccup form"))

    (testing "does not flag meta-wrapped attrs (conservative)"
      (is (not (contains? by-row 25))
          "ok-meta-wrapped-attrs case — [:img ^:foo {...}] treated as :dynamic"))

    (testing "does not flag when attrs are a non-literal form (conservative)"
      (is (not (contains? by-row 51))
          "dynamic-attrs-skipped case — [:img (merge ...)] non-literal attrs"))

    (testing "every finding carries the :img tag as :kw"
      (is (every? #(= :img (:kw %)) img-alt-missing)))

    (testing "every finding has :bugs tier"
      (is (every? #(= :bugs (:tier %)) img-alt-missing)))

    (testing "every finding carries a :col so same-line siblings differ"
      (is (every? #(pos? (:col %)) img-alt-missing))
      (let [same-row-findings (filter #(= 43 (:row %)) img-alt-missing)
            same-row-cols (->> same-row-findings
                               (map :col)
                               set)]
        (is (= 2 (count same-row-cols))
            "the two [:img] on row 43 have distinct :col values")))

    (testing "every finding carries a :form snippet showing the actual Hiccup vector"
      (is (every? #(re-find #"^\[:img" (:form %)) img-alt-missing)
          "every finding's :form starts with [:img"))))

(deftest invalid-tabindex-fixture-test
  (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir) [a11y/group])
        {:keys [invalid-tabindex]} (first group-results)
        by-row (->> invalid-tabindex
                    (filter #(str/ends-with? (:file %) "focus.cljs"))
                    rows)]

    (testing "flags positive integer tabindex"
      (is (contains? by-row 17)
          "bad-positive-tabindex case — {:tabIndex 1}")
      (is (contains? by-row 20)
          "bad-large-positive-tabindex case — {:tabIndex 100} on :button"))

    (testing "flags kebab-case :tab-index with positive value"
      (is (contains? by-row 33)
          "bad-kebab-positive-tabindex case — {:tab-index 5}"))

    (testing "flags string tabindex value"
      (is (contains? by-row 23)
          "bad-string-tabindex case — {:tabIndex \"1\"} is not an int"))

    (testing "flags float tabindex value"
      (is (contains? by-row 26)
          "bad-float-tabindex case — {:tabIndex 1.5} is not an int"))

    (testing "flags keyword tabindex value"
      (is (contains? by-row 29)
          "bad-keyword-tabindex case — {:tabIndex :something} is not an int"))

    (testing "does not flag :tabIndex 0 (in tab order — correct)"
      (is (not (contains? by-row 4))
          "ok-tabindex-zero case — 0 is a valid tabindex"))

    (testing "does not flag :tabIndex -1 (programmatic focus — correct)"
      (is (not (contains? by-row 7))
          "ok-tabindex-negative case — -1 is a valid tabindex"))

    (testing "does not flag kebab-case with 0"
      (is (not (contains? by-row 10))
          "ok-tab-index-kebab-zero case — kebab-case with 0 is valid"))

    (testing "does not flag non-literal tabindex value (conservative)"
      (is (not (contains? by-row 14))
          "ok-dynamic-tabindex case — {:tabIndex n} value is a symbol"))

    (testing "finding carries the element tag (not always :img)"
      (let [tags (->> invalid-tabindex
                      (map :kw)
                      set)]
        (is (contains? tags :div))
        (is (contains? tags :button))))

    (testing "every finding has :bugs tier"
      (is (every? #(= :bugs (:tier %)) invalid-tabindex)))

    (testing "every finding carries a :form snippet showing the vector"
      (is (every? #(re-find #"^\[:(?:div|button)" (:form %)) invalid-tabindex)
          "every finding's :form starts with the tag"))))

(deftest on-click-on-non-interactive-fixture-test
  (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir) [a11y/group])
        {:keys [on-click-on-non-interactive]} (first group-results)
        by-row (rows on-click-on-non-interactive)]

    (testing "flags [:div {:on-click ...}] without role or keyboard handler"
      (is (contains? by-row 34)
          "bad-clickable-div case"))

    (testing "flags [:span {:on-click ...}]"
      (is (contains? by-row 37)
          "bad-clickable-span case"))

    (testing "flags [:li {:on-click ...}]"
      (is (contains? by-row 40)
          "bad-clickable-li case"))

    (testing "flags camelCase :onClick on non-interactive tag"
      (is (contains? by-row 46)
          "bad-camelcase-onclick-on-section case — :onClick on :section"))

    (testing "flags Hiccup class shorthand [:.card ...] (treated as :div)"
      (is (contains? by-row 57)
          "bad-clickable-class-shorthand case — :.card is :div.card"))

    (testing "flags Hiccup id shorthand [:#header ...] (treated as :div)"
      (is (contains? by-row 61)
          "bad-clickable-id-shorthand case — :#header is :div#header"))

    (testing "flags :role nil (not a real role at runtime)"
      (is (contains? by-row 65)
          "bad-role-nil-does-not-count case"))

    (testing "flags :role \"\" (empty string not a real role)"
      (is (contains? by-row 70)
          "bad-role-empty-string case"))

    (testing "flags :role \"presentation\" (explicitly removes semantics)"
      (is (contains? by-row 76)
          "bad-role-presentation case — role=\"presentation\" is worse than no role"))

    (testing "flags :role \"none\" (ARIA 1.1 synonym for presentation)"
      (is (contains? by-row 82)
          "bad-role-none case"))

    (testing "flags :on-key-down nil (no-op handler)"
      (is (contains? by-row 88)
          "bad-keyboard-handler-nil case"))

    (testing "flags :on-mouse-down on a non-interactive tag"
      (is (contains? by-row 94)
          "bad-mouse-down-on-div case"))

    (testing "flags :on-touch-start on a non-interactive tag"
      (is (contains? by-row 97)
          "bad-touch-start-on-div case"))

    (testing "flags :on-pointer-down on a non-interactive tag"
      (is (contains? by-row 100)
          "bad-pointer-down-on-span case"))

    (testing "does not flag :on-mouse-down + :on-key-down together"
      (is (not (contains? by-row 103))
          "ok-mouse-down-with-keydown case — keyboard handler is the escape hatch"))

    (testing "does not flag natively interactive :button with :on-click"
      (is (not (contains? by-row 5))
          "ok-button-click case — :button is inherently keyboard-accessible"))

    (testing "does not flag natively interactive :a with :on-click"
      (is (not (contains? by-row 10))
          "ok-anchor-click case — :a is inherently keyboard-accessible"))

    (testing "does not flag :div with :role + keyboard handler"
      (is (not (contains? by-row 14))
          "ok-div-with-role-and-keydown case"))

    (testing "does not flag :div with camelCase :onKeyDown"
      (is (not (contains? by-row 21))
          "ok-div-with-camelcase-onkeydown case — :onKeyDown counts as keyboard handler"))

    (testing "does not flag :div without any :on-click"
      (is (not (contains? by-row 27))
          "ok-div-without-onclick case"))

    (testing "does not flag :div with :role alone (lenient escape hatch)"
      (is (not (contains? by-row 51))
          "ok-clickable-div-with-role-only case"))

    (testing "does not flag when attrs are non-literal"
      (is (not (contains? by-row 31))
          "ok-dynamic-attrs case — [:div (merge ...)]"))

    (testing "every finding carries the offending tag as :kw"
      (is (every? #(contains? #{:div :span :li :section :svg} (:kw %)) on-click-on-non-interactive)
          "fixture only exercises this 5-tag subset of non-interactive-tags"))

    (testing "every finding has :bugs tier"
      (is (every? #(= :bugs (:tier %)) on-click-on-non-interactive)))

    (testing "every finding carries a :form snippet"
      (is (every? #(re-find #"^\[:" (:form %)) on-click-on-non-interactive)))))

(deftest empty-interactive-element-fixture-test
  (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir) [a11y/group])
        {:keys [empty-interactive-element]} (first group-results)
        by-file (group-by :file empty-interactive-element)
        rows-in-file (fn [path]
                       (->> (get by-file (str fixture-dir "/" path))
                            (map :row)
                            set))
        rows (rows-in-file "interactive_content.cljs")]

    (testing "flags [:button] with no children"
      (is (contains? rows 32)
          "bad-empty-button — no attrs, no children"))

    (testing "flags [:button {…}] with attrs but no children"
      (is (contains? rows 35)
          "bad-empty-button-attrs — attrs but no children"))

    (testing "flags [:a {:href …}] with no children"
      (is (contains? rows 38)
          "bad-empty-anchor — href but no accessible name"))

    (testing "flags bare [:a]"
      (is (contains? rows 41)
          "bad-empty-anchor-no-attrs"))

    (testing "flags [:button {:aria-label \"\"}] — empty string is no name"
      (is (contains? rows 45)
          "bad-button-empty-aria-label"))

    (testing "flags [:a {:aria-label nil}] — nil is no name"
      (is (contains? rows 50)
          "bad-anchor-nil-aria-label"))

    (testing "flags [:div {:role \"button\"}] with no body"
      (is (contains? rows 71)
          "bad-empty-div-role-button"))

    (testing "flags [:span {:role \"link\"}] with no body"
      (is (contains? rows 76)
          "bad-empty-span-role-link"))

    (testing "flags [:div {:role \"button\" :aria-label \"\"}] — empty name still fails"
      (is (contains? rows 82)
          "bad-empty-div-role-button-empty-aria-label"))

    (testing "flags [:div {:role :button}] — keyword form of role also counts"
      (is (contains? rows 89)
          "bad-empty-div-role-kw-button"))

    (testing "flags icon-only [:button [:svg]] — no visible text or aria-label"
      (is (contains? rows 99)
          "bad-icon-only-button"))

    (testing "flags icon-only [:a [:svg]] — no visible text or aria-label"
      (is (contains? rows 103)
          "bad-icon-only-anchor"))

    (testing "flags nested icon-only [:button [:span [:svg]]]"
      (is (contains? rows 108)
          "bad-nested-icon-only-button"))

    (testing "does not flag when the vector has text content"
      (is (not (contains? rows 4))
          "ok-button-with-text"))

    (testing "does not flag when a child vector is present"
      (is (not (contains? rows 7))
          "ok-button-with-child-vector"))

    (testing "does not flag icon-only :button with :aria-label"
      (is (not (contains? rows 12))
          "ok-icon-button-with-aria-label"))

    (testing "does not flag icon-only :a with :title"
      (is (not (contains? rows 17))
          "ok-icon-anchor-with-title"))

    (testing "does not flag :a with :aria-labelledby"
      (is (not (contains? rows 22))
          "ok-anchor-with-aria-labelledby"))

    (testing "does not flag :button whose body is a dynamic expression (conservative)"
      (is (not (contains? rows 28))
          "ok-button-with-dynamic-child"))

    (testing "does not flag [:div {:role \"button\"}] with body text"
      (is (not (contains? rows 54))
          "ok-div-role-button-with-text"))

    (testing "does not flag [:span {:role \"link\" :aria-label \"…\"}]"
      (is (not (contains? rows 58))
          "ok-span-role-link-with-aria-label"))

    (testing "does not flag [:div {:role \"presentation\"}] — non-interactive role"
      (is (not (contains? rows 64))
          "ok-div-role-presentation-empty"))

    (testing "does not flag [:div {:role dynamic}] (conservative)"
      (is (not (contains? rows 68))
          "ok-div-role-dynamic-empty"))

    (testing "does not flag [:div {:role :link}] with body text"
      (is (not (contains? rows 94))
          "ok-div-role-kw-link-with-text"))

    (testing "does not flag [:button [:svg {:aria-label \"…\"}]] — labelled icon"
      (is (not (contains? rows 113))
          "ok-button-icon-with-own-aria-label"))

    (testing "does not flag [:button [:svg] \"text\"] — icon + visible text"
      (is (not (contains? rows 117))
          "ok-button-with-text-and-icon"))

    (testing "every finding has :bugs tier"
      (is (every? #(= :bugs (:tier %)) empty-interactive-element)))

    (testing "every finding carries the offending tag as :kw"
      (is (every? #(contains? #{:a :button :div :span} (:kw %)) empty-interactive-element)))))

(deftest missing-accessible-name-fixture-test
  (testing "without :component-aliases config: only native :textarea is checked"
    (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir) [a11y/group])
          {:keys [missing-accessible-name]} (first group-results)
          by-row (->> missing-accessible-name
                      (filter #(str/ends-with? (:file %) "forms.cljs"))
                      rows)]

      (testing "flags [:textarea {:placeholder ...}] with no aria-label / aria-labelledby"
        (is (contains? by-row 7)
            "bad-native-placeholder-only"))

      (testing "flags [:textarea] with no attrs"
        (is (contains? by-row 12)
            "bad-native-no-attrs"))

      (testing "does not flag [:textarea {:aria-label ...}]"
        (is (not (contains? by-row 16))
            "ok-native-aria-label"))

      (testing "does not flag [:textarea {:aria-labelledby ...}]"
        (is (not (contains? by-row 23))
            "ok-native-aria-labelledby"))

      (testing "does not flag dynamic :aria-label — optimistically accepted"
        (is (not (contains? by-row 28))
            "ok-native-dynamic-aria-label"))

      (testing "does not flag [ui/textarea ...] wrapper — no config"
        (is (not (contains? by-row 34))
            "bad-wrapper-alias-placeholder-only"))

      (testing "does not flag [textarea ...] refer'd wrapper — no config"
        (is (not (contains? by-row 44))
            "bad-wrapper-refer-placeholder-only"))

      (testing "flags [:div {:role \"dialog\"}] without an accessible name"
        (is (contains? by-row 51)
            "bad-native-dialog-role"))

      (testing "flags [:div {:role :dialog}] — Reagent stringifies keyword values"
        (is (contains? by-row 56)
            "bad-native-dialog-role-keyword"))

      (testing "flags [:section {:aria-modal true}] as a dialog"
        (is (contains? by-row 61)
            "bad-native-aria-modal"))

      (testing "flags native [:dialog {...}] element"
        (is (contains? by-row 66)
            "bad-native-dialog-tag"))

      (testing "does not flag dialogs that supply an accessible name"
        (is (not (contains? by-row 70))
            "ok-native-dialog-with-aria-label")
        (is (not (contains? by-row 75))
            "ok-native-dialog-with-aria-labelledby"))

      (testing "does not flag [:div {:role role-var}] — dynamic role skipped"
        (is (not (contains? by-row 82))
            "ok-native-dynamic-role"))

      (testing "does not flag [ui/dialog-root ...] wrapper — no config"
        (is (not (contains? by-row 87))
            "bad-wrapper-dialog"))

      (testing "every finding has :bugs tier"
        (is (every? #(= :bugs (:tier %)) missing-accessible-name)))))

  (testing "with :component-aliases config: wrapper calls also participate"
    (let [configured (a11y/make-group
                      {:component-aliases {'blogapp.ui/textarea :textarea
                                           'blogapp.ui/dialog-root :dialog}})
          {:keys [group-results]} (core/run (disk/typed-path fixture-dir) [configured])
          {:keys [missing-accessible-name]} (first group-results)
          by-row (->> missing-accessible-name
                      (filter #(str/ends-with? (:file %) "forms.cljs"))
                      rows)]

      (testing "flags [ui/textarea {:placeholder ...}] once the wrapper is mapped"
        (is (contains? by-row 34)
            "bad-wrapper-alias-placeholder-only"))

      (testing "flags [textarea {:placeholder ...}] via :refer resolution"
        (is (contains? by-row 44)
            "bad-wrapper-refer-placeholder-only"))

      (testing "flags [ui/dialog-root {...}] wrapper mapped to :dialog"
        (is (contains? by-row 87)
            "bad-wrapper-dialog"))

      (testing "still does not flag [ui/textarea {:aria-label ...}]"
        (is (not (contains? by-row 39))
            "ok-wrapper-alias-aria-label"))

      (testing "still does not flag [ui/dialog-root {:aria-label ...}]"
        (is (not (contains? by-row 91))
            "ok-wrapper-dialog-with-aria-label"))

      (testing "still flags native cases"
        (is (contains? by-row 7))
        (is (contains? by-row 12))
        (is (contains? by-row 51))
        (is (contains? by-row 66))))))

(deftest button-wrapper-fixture-test
  (let [buttons-file (str fixture-dir "/buttons.cljs")]
    (testing "without :component-aliases config: wrapper buttons are inert"
      (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir) [a11y/group])
            {:keys [empty-interactive-element]} (first group-results)]
        (is (empty? (filter #(= buttons-file (:file %)) empty-interactive-element))
            "no wrapper is mapped — buttons.cljs contributes no findings")))

    (testing "with :component-aliases {blogapp.ui/button :button}"
      (let [configured (a11y/make-group
                        {:component-aliases {'blogapp.ui/button :button}})
            {:keys [group-results]} (core/run (disk/typed-path fixture-dir) [configured])
            {:keys [empty-interactive-element]} (first group-results)
            in-buttons (filter #(= buttons-file (:file %)) empty-interactive-element)
            rows (->> in-buttons
                      (map :row)
                      set)]

        (testing "flags [ui/button {:icon …}] — icon-only wrapper, no accessible name"
          (is (contains? rows 6)
              "bad-icon-only-wrapper"))

        (testing "flags [button {:icon …}] via :refer resolution"
          (is (contains? rows 11)
              "bad-icon-only-wrapper-refer"))

        (testing "does not flag icon wrapper carrying :aria-label"
          (is (not (contains? rows 15))
              "ok-icon-with-aria-label"))

        (testing "does not flag icon wrapper with visible text child"
          (is (not (contains? rows 20))
              "ok-icon-with-visible-child"))

        (testing "does not flag wrapper with only text (no :icon)"
          (is (not (contains? rows 25))
              "ok-text-only"))

        (testing "does not flag wrapper with both :icon and visible text child"
          (is (not (contains? rows 29))
              "ok-icon-and-text"))

        (testing "every wrapper finding carries :kw :button and :bugs tier"
          (is (every? #(= :button (:kw %)) in-buttons))
          (is (every? #(= :bugs (:tier %)) in-buttons)))))))

(deftest aria-live-contradicts-role-fixture-test
  (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir) [a11y/group])
        {:keys [aria-live-contradicts-role]} (first group-results)
        by-row (rows aria-live-contradicts-role)]

    (testing "flags an :aria-live that sets a different politeness than the role implies"
      (is (contains? by-row 63)
          "bad-alert-downgraded-to-polite case — \"alert\" implies \"assertive\"")
      (is (contains? by-row 68)
          "bad-status-upgraded-to-assertive case — \"status\" implies \"polite\"")
      (is (contains? by-row 73)
          "bad-log-upgraded-to-assertive case — \"log\" implies \"polite\""))

    (testing "flags the keyword spelling of both role and value"
      (is (contains? by-row 78)
          "bad-keyword-value-mismatch case — :alert with :polite, stringified by Reagent"))

    (testing "does not flag an :aria-live that agrees with the role"
      (is (not (contains? by-row 4))
          "ok-status-with-polite case")
      (is (not (contains? by-row 9))
          "ok-alert-with-assertive case")
      (is (not (contains? by-row 14))
          "ok-log-with-polite case")
      (is (not (contains? by-row 19))
          "ok-keyword-spellings case — :status with :polite"))

    (testing "does not flag a role carrying no :aria-live at all"
      (is (not (contains? by-row 25))
          "ok-status-role-only case — the role implies \"polite\" on its own")
      (is (not (contains? by-row 30))
          "ok-alert-role-only case — the redundant attribute double-speaks in iOS VoiceOver"))

    (testing "does not flag :aria-live \"off\", which is a deliberate opt-out"
      (is (not (contains? by-row 35))
          "ok-status-silenced-on-purpose case"))

    (testing "does not flag a role that is not a live region"
      (is (not (contains? by-row 40))
          "ok-not-a-live-region case — :role \"navigation\" implies no politeness"))

    (testing "does not flag non-literal values (conservative)"
      (is (not (contains? by-row 46))
          "ok-dynamic-role case — role is a symbol")
      (is (not (contains? by-row 52))
          "ok-dynamic-aria-live case — :aria-live is a symbol")
      (is (not (contains? by-row 58))
          "ok-computed-aria-live case — :aria-live is an (if ...) form"))

    (testing "flags exactly the bad- cases in the fixture"
      (is (= 4 (->> aria-live-contradicts-role
                    (filter #(str/ends-with? (:file %) "live_regions.cljs"))
                    count))
          "four bad- cases, no more"))

    (testing "each finding carries a hint naming the value the role implies"
      (let [hint-at (fn [row] (->> aria-live-contradicts-role (filter #(= row (:row %))) first :hint))]
        (is (= ":role \"alert\" implies \"assertive\", not \"polite\" — drop :aria-live, or set it to \"assertive\"."
               (hint-at 63))
            "names the role, both values, and the two ways out")
        (is (= ":role \"status\" implies \"polite\", not \"assertive\" — drop :aria-live, or set it to \"polite\"."
               (hint-at 68))
            "the fix differs per role, which is why it is per-finding")
        (is (= ":role :alert implies \"assertive\", not \"polite\" — drop :aria-live, or set it to \"assertive\"."
               (hint-at 78))
            "echoes the author's keyword spelling of the role")))))

(deftest svg-on-click-fixture-test
  (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir) [a11y/group])
        {:keys [on-click-on-non-interactive]} (first group-results)
        by-row (rows on-click-on-non-interactive)]

    (testing "flags a click handler on a bare svg"
      (is (contains? by-row 109)
          "bad-svg-with-on-click — svg carries no click or keyboard semantics"))

    (testing "leaves an svg with no handler alone"
      (is (not (contains? by-row 112))
          "ok-svg-without-handler"))

    (testing "leaves an svg given a role and a keyboard path alone"
      (is (not (contains? by-row 116))
          "ok-svg-made-interactive"))))

(deftest namespace-glob-component-alias-fixture-test
  (testing "without the alias, an icon call resolves to no tag and is inert"
    (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir) [a11y/group])
          {:keys [on-click-on-non-interactive]} (first group-results)]
      (is (empty? (filter #(str/ends-with? (:file %) "icon_controls.cljs")
                          on-click-on-non-interactive))
          "an unmapped component namespace stays invisible to the a11y rules")))

  (testing "a `ns/*` alias maps every var in that namespace"
    (let [configured (a11y/make-group {:component-aliases {'blogapp.icons/* :svg}})
          {:keys [group-results]} (core/run (disk/typed-path fixture-dir) [configured])
          {:keys [on-click-on-non-interactive]} (first group-results)
          in-icons (filter #(str/ends-with? (:file %) "icon_controls.cljs")
                           on-click-on-non-interactive)
          by-row (rows in-icons)]

      (testing "flags an icon carrying its own :on-click"
        (is (contains? by-row 7)
            "bad-icon-as-its-own-control — not focusable, no button semantics"))

      (testing "leaves an icon with no handler alone"
        (is (not (contains? by-row 10))
            "ok-icon-without-handler"))

      (testing "leaves an icon inside a named button alone"
        (is (not (contains? by-row 15))
            "ok-icon-inside-a-named-button — the button is the control"))

      (testing "flags exactly the icon calls carrying a handler"
        (is (= #{7 68 71} (->> in-icons
                               (map :row)
                               set))
            "the literal-map case and the two built through assoc / merge"))))

  (testing "an exact symbol alias still wins over the namespace glob"
    (let [configured (a11y/make-group
                      {:component-aliases {'blogapp.icons/* :svg
                                           'blogapp.icons/square :button}})
          {:keys [group-results]} (core/run (disk/typed-path fixture-dir) [configured])
          {:keys [on-click-on-non-interactive empty-interactive-element]} (first group-results)]
      (is (empty? (filter #(str/ends-with? (:file %) "icon_controls.cljs")
                          on-click-on-non-interactive))
          "mapped to :button, it is interactive, so the non-interactive rule is silent")
      (is (seq (filter #(and (str/ends-with? (:file %) "icon_controls.cljs")
                             (= 7 (:row %)))
                       empty-interactive-element))
          "and it is judged as a nameless button instead"))))

(deftest icon-only-button-fixture-test
  (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir) [a11y/group])
        {:keys [empty-interactive-element]} (first group-results)
        in-icons (filter #(str/ends-with? (:file %) "icon_controls.cljs")
                         empty-interactive-element)
        by-row (rows in-icons)]

    (testing "flags a button whose every branch renders an icon"
      (is (contains? by-row 19)
          "bad-icon-only-button-cond — three cond branches, all icons")
      (is (contains? by-row 26)
          "bad-icon-only-button-if — both if branches are icons"))

    (testing "leaves a button that names itself alone"
      (is (not (contains? by-row 32))
          "ok-icon-only-button-with-label")
      (is (not (contains? by-row 13))
          "ok-icon-inside-a-named-button"))

    (testing "leaves a stateful widget alone"
      (is (not (contains? by-row 39))
          "ok-icon-only-button-with-state — :aria-checked and :role \"checkbox\""))

    (testing "leaves a button with visible text alone"
      (is (not (contains? by-row 47))
          "ok-button-with-text-and-icon"))

    (testing "leaves a branch that might render text alone"
      (is (not (contains? by-row 53))
          "ok-button-with-branch-producing-text — a call is opaque, so the form is too"))

    (testing "leaves a button named by its image's alt text alone"
      (is (not (contains? by-row 60))
          "ok-button-named-by-image-alt — alt text is announced, so it names the button"))

    (testing "flags exactly the bad- cases"
      (is (= 2 (count in-icons))
          "two bad- buttons in the fixture, no more"))))

(deftest attr-construction-forms-fixture-test
  (let [configured (a11y/make-group {:component-aliases {'blogapp.icons/* :svg}})
        {:keys [group-results]} (core/run (disk/typed-path fixture-dir) [configured])
        {:keys [on-click-on-non-interactive empty-interactive-element]} (first group-results)
        in-icons (filter #(str/ends-with? (:file %) "icon_controls.cljs")
                         on-click-on-non-interactive)
        by-row (rows in-icons)]

    (testing "reads a handler through (assoc base …)"
      (is (contains? by-row 68)
          "bad-icon-handler-via-assoc — the base is opaque, the :on-click is not"))

    (testing "reads a handler through (merge base {…})"
      (is (contains? by-row 71)
          "bad-icon-handler-via-merge"))

    (testing "honours a role and keyboard handler supplied in the same call"
      (is (not (contains? by-row 74))
          "ok-icon-given-role-and-keyboard-in-the-assoc"))

    (testing "claims nothing about a wholly opaque props symbol"
      (is (not (contains? by-row 82))
          "ok-icon-with-opaque-props — no construction call, so no literal keys"))

    (testing "reads a base the file itself defines, and honours what it carries"
      (is (not (contains? by-row 92))
          "ok-icon-role-and-keyboard-from-a-def — the def supplies role and keyboard"))

    (testing "a partial view never drives a rule that asserts something is missing"
      (is (empty? (filter #(and (str/ends-with? (:file %) "icon_controls.cljs")
                                (contains? #{68 71 74 82} (:row %)))
                          empty-interactive-element))
          "constructed attrs cannot show a name is absent, only that a key is present"))))

(deftest name-required-role-fixture-test
  (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir) [a11y/group])
        {:keys [missing-accessible-name]} (first group-results)
        in-roles (filter #(str/ends-with? (:file %) "named_roles.cljs")
                         missing-accessible-name)
        by-row (rows in-roles)]

    (testing "flags :role \"img\" with no name of its own"
      (is (contains? by-row 28)
          "bad-img-role-unnamed — the role announces nothing without a name"))

    (testing "flags the keyword spelling of the role"
      (is (contains? by-row 31)
          "bad-img-role-keyword-spelling — Reagent stringifies :img"))

    (testing "treats an empty :aria-label as no name"
      (is (contains? by-row 34)
          "bad-img-role-empty-label"))

    (testing "leaves a named :role \"img\" alone"
      (is (not (contains? by-row 4))
          "ok-img-role-with-aria-label")
      (is (not (contains? by-row 8))
          "ok-img-role-with-labelledby")
      (is (not (contains? by-row 12))
          "ok-img-role-with-title — :title is a last-resort name, but a real one"))

    (testing "leaves a decorative icon that opts out alone"
      (is (not (contains? by-row 17))
          "ok-decorative-icon-hidden — :aria-hidden true, no role at all"))

    (testing "leaves non-literal values alone (conservative)"
      (is (not (contains? by-row 21))
          "ok-dynamic-role — role is a symbol")
      (is (not (contains? by-row 25))
          "ok-computed-attrs — the attrs map is a call"))

    (testing "flags exactly the bad- cases"
      (is (= 3 (count in-roles))
          "three bad- cases in the fixture, no more"))))

(deftest repeated-accessible-name-fixture-test
  (testing "without :component-aliases config: only native tags are checked"
    (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir) [a11y/group])
          {:keys [repeated-accessible-name]} (first group-results)
          in-lists (filter #(str/ends-with? (:file %) "lists.cljs") repeated-accessible-name)
          by-row (rows in-lists)]

      (testing "flags a literal :aria-label repeated by every item"
        (is (contains? by-row 8)
            "bad-button-in-for")
        (is (contains? by-row 15)
            "bad-link-in-map"))

      (testing "flags a nested repeat reached through keep"
        (is (contains? by-row 56)
            "bad-nested-in-keep"))

      (testing "flags :alt only when it names a control that has no name of its own"
        (is (contains? by-row 31)
            "bad-img-naming-a-link")
        (is (not (contains? by-row 38))
            "ok-img-badge-in-row, the image names nothing so repeating its alt is correct")
        (is (not (contains? by-row 74))
            "ok-alt-inside-named-control, the button name wins and the alt is never announced"))

      (testing "flags Hiccup in a for :let, which is re-evaluated every iteration"
        (is (contains? by-row 85)
            "bad-name-in-for-let"))

      (testing "leaves the one expression a for evaluates once"
        (is (not (contains? by-row 90))
            "ok-name-in-first-binding-collection"))

      (testing "leaves a built attrs map alone, since it is only a partial view"
        (is (not (contains? by-row 50))
            "ok-built-attrs-in-for, base may still supply a per-item name"))

      (testing "leaves a name that already varies per item"
        (is (not (contains? by-row 62))
            "ok-computed-name"))

      (testing "leaves a decorative image alone"
        (is (not (contains? by-row 68))
            "ok-decorative-alt"))

      (testing "leaves repeated visible body text alone"
        (is (not (contains? by-row 79))
            "ok-visible-text-only, WCAG lets a control take its purpose from context"))

      (testing "leaves a control rendered once alone"
        (is (not (contains? by-row 99))
            "ok-single-control, outside any repeating form"))

      (testing "leaves non-literal attrs alone"
        (is (not (contains? by-row 105))
            "ok-dynamic-attrs"))

      (testing "leaves an unmapped wrapper component alone"
        (is (not (contains? by-row 44))
            "bad-aliased-button-in-for needs :component-aliases to be seen"))

      (testing "flags a control in a branch, including where only one arm renders"
        (is (contains? by-row 124)
            "bad-branch-with-one-name, the empty arm names nothing so the repeat stands")
        (is (contains? by-row 114)
            "known-limit-branch-arms-named-differently, a distinct name per arm is flagged anyway")
        (is (contains? by-row 116)
            "known-limit-branch-arms-named-differently, the other arm"))

      (testing "reads a control with no attrs slot as having no name of its own"
        (is (contains? by-row 146)
            "bad-img-in-a-link-with-no-attrs, nothing there can hide an :aria-label"))

      (testing "treats an unclassifiable attrs map as unknown rather than unnamed"
        (is (not (contains? by-row 154))
            "ok-img-in-a-control-with-unclassifiable-attrs, a non-keyword key makes it unreadable"))

      (testing "leaves the collection argument of a map alone"
        (is (not (contains? by-row 126))
            "ok-map-collection-argument, only the function repeats"))

      (testing "an empty :alt is what spares a decorative image inside an unnamed link"
        (is (not (contains? by-row 132))
            "ok-decorative-alt-in-a-link"))

      (testing "an enclosing control with built attrs is unknown, not unnamed"
        (is (not (contains? by-row 139))
            "ok-img-in-a-built-attrs-control, base may already carry :aria-label"))

      (testing "each finding names the constant it found"
        (is (= "Every item announces \"Remove post\". Fold the item into the name."
               (->> in-lists (filter #(= 8 (:row %))) first :hint))
            "the hint quotes the repeated name"))

      (testing "leaves a name that something else overrides"
        (is (not (contains? by-row 159))
            "ok-labelledby-wins-over-label, aria-labelledby wins the name computation")
        (is (not (contains? by-row 166))
            "ok-hidden-from-assistive-tech, nothing is announced at all"))

      (testing "flags exactly the bad- cases"
        (is (= #{8 15 22 31 56 85 114 116 124 146 180} (->> in-lists
                                                            (map :row)
                                                            set))
            "every bad- case and nothing else"))))

  (testing "with :component-aliases config: wrapper calls also participate"
    (let [configured (a11y/make-group {:component-aliases {'blogapp.ui/button :button}})
          {:keys [group-results]} (core/run (disk/typed-path fixture-dir) [configured])
          {:keys [repeated-accessible-name]} (first group-results)
          by-row (->> repeated-accessible-name
                      (filter #(str/ends-with? (:file %) "lists.cljs"))
                      rows)]

      (testing "flags [ui/button {:aria-label \"...\"}] once the wrapper is mapped"
        (is (contains? by-row 44)
            "bad-aliased-button-in-for")))))

(deftest let-bound-attrs-fixture-test
  (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir) [a11y/group])
        {:keys [missing-accessible-name]} (first group-results)
        by-row (->> missing-accessible-name
                    (filter #(str/ends-with? (:file %) "forms.cljs"))
                    rows)]

    (testing "does not flag a name reached through a let-bound map literal"
      (is (not (contains? by-row 98))
          "ok-let-bound-props")
      (is (not (contains? by-row 106))
          "ok-let-bound-props-reused, first site")
      (is (not (contains? by-row 107))
          "ok-let-bound-props-reused, second site"))

    (testing "when-let and if-let bind the same way"
      (is (not (contains? by-row 118))
          "ok-when-let-bound-props")
      (is (not (contains? by-row 122))
          "ok-if-let-bound-props"))

    (testing "the innermost binding answers"
      (is (not (contains? by-row 131))
          "ok-shadowing-let-bound-props, the inner map carries the name the outer one lacks"))

    (testing "flags a let-bound map literal that carries no name"
      (is (contains? by-row 112)
          "bad-let-bound-props, resolved and found unnamed"))

    (testing "a def in the same file names a map the way a let does"
      (is (not (contains? by-row 166))
          "ok-def-bound-props")
      (is (contains? by-row 172)
          "bad-def-bound-props, the def holds no name"))

    (testing "an attrs symbol is the attrs slot, not a body child"
      (let [{:keys [empty-interactive-element]} (first group-results)
            empty-rows (->> empty-interactive-element
                            (filter #(str/ends-with? (:file %) "interactive_content.cljs"))
                            rows)]
        (is (contains? empty-rows 124)
            "bad-let-bound-props-no-body, a button whose only child is its own props")
        (is (not (contains? empty-rows 129))
            "ok-let-bound-props-with-name, the bound map names it")))

    (testing "reads the keys a bound map-building call names"
      (is (not (contains? by-row 153))
          "ok-let-bound-construction, (merge base {:aria-label …}) names the key")
      (is (not (contains? by-row 158))
          "ok-let-bound-opaque-merge, a call naming no key holds an unknown map"))

    (testing "leaves a binding whose value cannot be read alone"
      (is (not (contains? by-row 136))
          "ok-let-bound-call, an opaque call may return a name")
      (is (not (contains? by-row 141))
          "ok-let-bound-symbol, another symbol may hold one"))

    (testing "a parameter of the same name shadows the enclosing binding"
      (is (not (contains? by-row 147))
          "ok-parameter-shadows-let-bound-props, the fn parameter is what the body sees, and it may hold a name"))))

(deftest aria-hidden-focusable-fixture-test
  (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir) [a11y/group])
        {:keys [aria-hidden-focusable]} (first group-results)
        in-hidden (filter #(str/ends-with? (:file %) "hidden_focus.cljs") aria-hidden-focusable)
        by-row (rows in-hidden)]

    (testing "flags natively focusable tags hidden from assistive tech"
      (is (contains? by-row 42)
          "bad-hidden-button")
      (is (contains? by-row 47)
          "bad-hidden-link — an :a with :href is focusable")
      (is (contains? by-row 52)
          "bad-hidden-input")
      (is (contains? by-row 56)
          "bad-hidden-select"))

    (testing "flags a widget role and an author-given tab stop"
      (is (contains? by-row 60)
          "bad-hidden-role-widget — :role \"switch\"")
      (is (contains? by-row 67)
          "bad-hidden-tabbable-div — :tab-index 0 puts it in the tab order"))

    (testing "reads every spelling Reagent sends to the DOM as aria-hidden=\"true\""
      (is (contains? by-row 72)
          "bad-hidden-string-true")
      (is (contains? by-row 75)
          "bad-hidden-keyword-true"))

    (testing "a negative tabindex is the escape hatch"
      (is (not (contains? by-row 14))
          "ok-mouse-only-affordance — :tab-index -1 plus a preventDefault on mouse down")
      (is (not (contains? by-row 21))
          "ok-camel-case-escape-hatch — :tabIndex spelling counts too"))

    (testing "leaves elements nothing can focus alone"
      (is (not (contains? by-row 5))
          "ok-decorative-icon — an :svg with no role and no tab stop")
      (is (not (contains? by-row 9))
          "ok-hidden-wrapper — a plain :div")
      (is (not (contains? by-row 39))
          "ok-link-without-href — an :a with no :href is not focusable"))

    (testing "leaves values it cannot read alone"
      (is (not (contains? by-row 27))
          "ok-aria-hidden-false")
      (is (not (contains? by-row 31))
          "ok-computed-aria-hidden — the value is a symbol")
      (is (not (contains? by-row 35))
          "ok-built-attrs — a negative tabindex may sit in the unreadable part"))

    (testing "abstains when the way out cannot be read"
      (is (not (contains? by-row 80))
          "ok-roving-tabindex — :tab-index (if active? 0 -1) is unreadable, not absent")
      (is (not (contains? by-row 86))
          "ok-symbol-tabindex — a bound tabindex is unreadable the same way")
      (is (not (contains? by-row 92))
          "ok-disabled-control — a disabled control is out of the tab order")
      (is (not (contains? by-row 98))
          "ok-nil-href — Reagent omits a nil attribute, so this <a> has no href"))

    (testing "reads a built map every part of which is readable"
      (is (contains? by-row 104)
          "bad-complete-built-attrs — the call states its whole key set"))

    (testing "reads a way out only where it is really a way out"
      (is (contains? by-row 108)
          "bad-disabled-non-form-tag — `disabled` is inert on a :div")
      (is (contains? by-row 116)
          "bad-disabled-anchor — and on an :a")
      (is (contains? by-row 123)
          "bad-tabindex-false — React drops a boolean from a numeric attribute"))

    (testing "reads a hidden wrapper through to what it hides"
      (is (contains? by-row 139)
          "bad-hidden-wrapper — aria-hidden applies to the subtree, the button keeps its tab stop")
      (is (contains? by-row 143)
          "bad-hidden-wrapper-deep — the focusable element is two levels down")
      (is (not (contains? by-row 128))
          "ok-hidden-wrapper-child-removed — the child is out of the tab order")
      (is (not (contains? by-row 134))
          "ok-hidden-wrapper-opaque-child — the child's way out cannot be called missing")
      (is (not (contains? by-row 9))
          "ok-hidden-wrapper — nothing inside it can take focus"))

    (testing "names the hidden element that still takes focus"
      (is (= ":button on line 140 is hidden with it and still takes focus."
             (->> in-hidden (filter #(= 139 (:row %))) first :hint))))

    (testing "does not follow a hidden wrapper into what cannot take focus"
      (is (not (contains? by-row 150))
          "ok-hidden-wrapper-hidden-input — an input of type hidden renders nothing")
      (is (not (contains? by-row 156))
          "ok-hidden-wrapper-descendant-prop — the :tooltip button is the span's to place")
      (is (not (contains? by-row 161))
          "ok-hidden-wrapper-disabled-fieldset — the fieldset empties the tab order below it"))

    (testing "stacked hidden wrappers report once, on the innermost"
      (is (not (contains? by-row 167))
          "ok-outer-of-stacked-hidden-wrappers — the outer defers")
      (is (contains? by-row 168)
          "the inner wrapper is the one that answers"))

    (testing "flags exactly the bad- cases"
      (is (= 15 (count in-hidden))
          "fifteen bad- cases in the fixture, no more"))))

(deftest nested-interactive-element-fixture-test
  (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir) [a11y/group])
        {:keys [nested-interactive-element]} (first group-results)
        in-nesting (filter #(str/ends-with? (:file %) "nesting.cljs") nested-interactive-element)
        by-row (rows in-nesting)]

    (testing "flags what the HTML content model forbids"
      (is (contains? by-row 29)
          "bad-button-in-button")
      (is (contains? by-row 41)
          "bad-link-in-link")
      (is (contains? by-row 46)
          "bad-button-in-link"))

    (testing "finds a control nested below layout markup or built by a for"
      (is (contains? by-row 34)
          "bad-button-under-layout-divs — two :divs and a for in between"))

    (testing "flags the ARIA form of the same mistake"
      (is (contains? by-row 51)
          "bad-role-button-wrapper — :role \"button\" holding real buttons")
      (is (contains? by-row 58)
          "bad-role-link-inside-button — :role \"link\" nested in a :button"))

    (testing "names the nested control and the line it sits on"
      (is (= ":button on line 31 is nested inside it."
             (->> in-nesting (filter #(= 29 (:row %))) first :hint))))

    (testing "leaves correct structures alone"
      (is (not (contains? by-row 5))
          "ok-siblings-in-wrapper — the controls are siblings, not nested")
      (is (not (contains? by-row 10))
          "ok-button-with-icon-markup — a :span is not a control")
      (is (not (contains? by-row 16))
          "ok-anchor-without-href — an :a with no :href is not interactive")
      (is (not (contains? by-row 20))
          "ok-presentational-role-wrapper — :role \"presentation\" confers nothing")
      (is (not (contains? by-row 25))
          "ok-computed-wrapper-attrs — the wrapper's role cannot be read"))

    (testing "searches the body, not the props the element is handed"
      (is (not (contains? by-row 66))
          "ok-hiccup-passed-as-prop — a :tooltip vector is markup passed on, not nested")
      (is (not (contains? by-row 72))
          "ok-quoted-child — quoted hiccup is data, not something that renders")
      (is (not (contains? by-row 76))
          "ok-nil-href-container — an :a whose :href is nil is not a container"))

    (testing "reads props the element is handed, written out or built by a call"
      (is (not (contains? by-row 82))
          "ok-props-built-by-a-call — the markup goes to the props, not the body")
      (is (not (contains? by-row 85))
          "ok-discarded-child — #_ markup renders even less than quoted markup")
      (is (not (contains? by-row 91))
          "ok-hidden-input — an input of type hidden is not interactive content"))

    (testing "covers the rest of the interactive-content category"
      (is (contains? by-row 97)
          "bad-input-in-button")
      (is (contains? by-row 102)
          "bad-select-in-link")
      (is (contains? by-row 107)
          "bad-label-in-button"))

    (testing "reads a call in the props slot by what it yields"
      (is (contains? by-row 120)
          "bad-conditional-first-child — (when open? [:a …]) yields the anchor, so it is body")
      (is (contains? by-row 123)
          "bad-if-branches-first-child — both arms are results")
      (is (not (contains? by-row 112))
          "ok-conditional-props-map — the branch yields a map, so it is props"))

    (testing "does not search a descendant's props either"
      (is (not (contains? by-row 116))
          "ok-markup-in-a-descendant-prop — the :tooltip vector is the span's to place"))

    (testing "flags exactly the bad- cases"
      (is (= 11 (count in-nesting))
          "eleven bad- cases in the fixture, no more"))))

(deftest name-required-container-role-fixture-test
  (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir) [a11y/group])
        {:keys [missing-accessible-name]} (first group-results)
        in-containers (filter #(str/ends-with? (:file %) "containers.cljs")
                              missing-accessible-name)
        by-row (rows in-containers)]

    (testing "flags the container roles WAI-ARIA marks name-required"
      (is (contains? by-row 34)
          "bad-listbox-unnamed")
      (is (contains? by-row 39)
          "bad-grid-unnamed")
      (is (contains? by-row 42)
          "bad-tree-unnamed")
      (is (contains? by-row 45)
          "bad-alertdialog-unnamed"))

    (testing "reads the keyword spelling and an empty name"
      (is (contains? by-row 48)
          "bad-listbox-keyword-spelling")
      (is (contains? by-row 51)
          "bad-listbox-empty-label"))

    (testing "leaves named containers alone"
      (is (not (contains? by-row 4))
          "ok-listbox-with-label")
      (is (not (contains? by-row 10))
          "ok-grid-with-labelledby")
      (is (not (contains? by-row 14))
          "ok-tree-with-title")
      (is (not (contains? by-row 18))
          "ok-alertdialog-with-label"))

    (testing "asks a name of the container roles the spec permits none on"
      (is (contains? by-row 23)
          "bad-tablist-unnamed — stricter than WAI-ARIA, and said to be")
      (is (contains? by-row 27)
          "bad-menu-unnamed")
      (is (not (contains? by-row 82))
          "ok-tablist-with-label")
      (is (not (contains? by-row 86))
          "ok-menubar-with-label"))

    (testing "leaves a non-literal role alone"
      (is (not (contains? by-row 31))
          "ok-dynamic-container-role"))

    (testing "reads a native caption as the table's name"
      (is (not (contains? by-row 56))
          "ok-grid-table-named-by-caption — HTML-AAM names a <table> from its caption"))

    (testing "survives a child with no head to read"
      (is (contains? by-row 62)
          "bad-grid-empty-child — an empty [] child must not end the run"))

    (testing "reads a caption the way an aria name is read"
      (is (not (contains? by-row 67))
          "ok-caption-carrying-metadata — Reagent metadata on the caption is read through")
      (is (contains? by-row 73)
          "bad-caption-under-dialog — nothing but a <table> is named by a caption")
      (is (contains? by-row 77)
          "bad-empty-caption — an empty caption names no more than :aria-label \"\" does"))

    (testing "flags exactly the bad- cases"
      (is (= 11 (count in-containers))
          "eleven bad- cases in the fixture, no more"))))

(deftest unrendered-markup-fixture-test
  (testing "nothing inside a quoted or discarded form is reported, at any depth"
    (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir) [a11y/group])
          result (first group-results)
          in-unrendered (->> (vals result)
                             (filter sequential?)
                             (apply concat)
                             (filter #(str/ends-with? (:file %) "unrendered.cljs")))]
      (is (empty? in-unrendered)
          (str "every rule skips markup that never reaches the DOM; reported: "
               (pr-str (map (juxt :type :row) in-unrendered)))))))

(deftest label-not-associated-fixture-test
  (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir) [a11y/group])
        {:keys [label-not-associated]} (first group-results)
        in-labels (filter #(str/ends-with? (:file %) "labels.cljs") label-not-associated)
        by-row (rows in-labels)]

    (testing "flags a label that labels nothing"
      (is (contains? by-row 52)
          "bad-label-beside-its-field — the field is a sibling, not a descendant")
      (is (contains? by-row 60)
          "bad-label-plain-text")
      (is (contains? by-row 63)
          "bad-label-around-non-controls — a :span and a :strong are not labelable"))

    (testing "reads props it cannot see through"
      (is (contains? by-row 57)
          "bad-label-with-style-call-props — `for` names one control, so a shared call cannot supply it")
      (is (not (contains? by-row 39))
          "ok-label-with-built-for — (assoc base :for …) names one readably"))

    (testing "a hidden input is not the control a label labels"
      (is (contains? by-row 69)
          "bad-label-wrapping-a-hidden-input — it renders nothing"))

    (testing "leaves every way a label is associated alone"
      (is (not (contains? by-row 6))
          "ok-label-with-for")
      (is (not (contains? by-row 9))
          "ok-label-camel-case-for — Reagent sends :htmlFor as for")
      (is (not (contains? by-row 12))
          "ok-label-wrapping-its-input")
      (is (not (contains? by-row 18))
          "ok-label-wrapping-a-deep-control — the :select is two levels down")
      (is (not (contains? by-row 25))
          "ok-label-wrapping-a-mapped-control — the control is produced by a for"))

    (testing "ends the question rather than answering it"
      (is (not (contains? by-row 34))
          "ok-label-holding-a-component — the wrapper may render the control"))

    (testing "tells markup from a schema entry"
      (is (not (contains? by-row 44))
          "ok-label-schema-entry — [:label string?] in a Malli map")
      (is (not (contains? by-row 49))
          "ok-label-naming-a-symbol — one bare symbol reads the same as the schema entry"))

    (testing "matches an id both sides compute, not only a literal one"
      (is (not (contains? by-row 76))
          "ok-label-with-computed-id — (str field-id \"-label\") on the label and the control")
      (is (not (contains? by-row 82))
          "ok-label-with-id-shorthand — :label#notes-label carries the id in the tag"))

    (testing "abstains where the props could carry a for it cannot read"
      (is (not (contains? by-row 87))
          "ok-label-with-opaque-props — a symbol names a map per call site")
      (is (not (contains? by-row 90))
          "ok-label-with-computed-props-key — a computed key leaves the map unreadable"))

    (testing "abstains where the body could render the control"
      (is (not (contains? by-row 94))
          "ok-label-with-a-call-in-its-body — the call may render it"))

    (testing "reads a Malli entry as data however it is written"
      (is (not (contains? by-row 98))
          "ok-label-schema-entry-with-properties — {:optional true} is not a DOM attribute")
      (is (not (contains? by-row 104))
          "ok-label-schema-entry-computed — a computed schema renders nothing"))

    (testing "aria-describedby is a description, not a name"
      (is (contains? by-row 109)
          "bad-label-referenced-only-by-describedby"))

    (testing "a label a control points aria-labelledby at is doing its job"
      (is (empty? (filter #(str/ends-with? (:file %) "forms.cljs") label-not-associated))
          "forms.cljs ok-native-aria-labelledby — the textarea references the label's id"))

    (testing "flags exactly the bad- cases"
      (is (= 6 (count in-labels))
          "six bad- cases in the fixture, no more"))))

(def ^:private widgets-file (str fixture-dir "/widgets.cljs"))

(defn- fn-names-in
  "Name the fixture function each finding in a file sits in, by the last defn above its row."
  [file findings]
  (let [defn-rows (->> (slurp file)
                       str/split-lines
                       (keep-indexed (fn [index line]
                                       (when-let [[_ fn-name] (re-find #"^\(defn-? (?:\^\S+ )*(\S+)" line)]
                                         [(inc index) fn-name]))))]
    (->> findings
         (filter #(= file (:file %)))
         (map (fn [{:keys [row]}]
                (->> defn-rows
                     (take-while #(<= (first %) row))
                     last
                     second)))
         set)))

(defn- fn-names [findings] (fn-names-in widgets-file findings))

(def ^:private widget-aliases
  {'blogapp.ui/range-slider :slider
   'blogapp.ui/resize-handle :separator
   'blogapp.ui/search-field :searchbox
   'blogapp.ui/select :combobox
   'blogapp.ui/stepper :spinbutton
   'blogapp.ui/switch :switch})

(defn- widget-findings [rule component-aliases]
  (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir)
                                          [(a11y/make-group {:component-aliases component-aliases})])]
    (get (first group-results) rule)))

(deftest missing-accessible-name-widget-fixture-test
  (is (= #{"bad-switch-unnamed"
           "bad-refer-switch-no-attrs"
           "bad-select-unnamed"
           "bad-search-field-placeholder-only"
           "bad-stepper-unnamed"
           "bad-slider-unnamed"
           "bad-switch-beside-its-label"
           "bad-textarea-id-nil"
           "bad-textarea-under-label-key"
           "bad-dialog-in-label"
           "bad-select-with-children"
           "bad-switch-in-interop-div"
           "bad-textarea-string-child"
           "bad-textarea-keyword-child"
           "bad-textarea-vector-child"
           "bad-dialog-with-id"
           "bad-separator-unnamed"
           "bad-native-separator-unnamed"
           "bad-focusable-hr-unnamed"}
         (fn-names (widget-findings :missing-accessible-name widget-aliases)))
      "every widget alias, and only an unnamed one, is reported")
  (is (= #{"bad-textarea-id-nil"
           "bad-textarea-under-label-key"
           "bad-dialog-in-label"
           "bad-textarea-string-child"
           "bad-textarea-keyword-child"
           "bad-textarea-vector-child"
           "bad-dialog-with-id"
           "bad-native-separator-unnamed"
           "bad-focusable-hr-unnamed"}
         (fn-names (widget-findings :missing-accessible-name {})))
      "unmapped wrappers stay inert")
  (is (= #{:combobox :searchbox :separator :slider :spinbutton :switch :textarea :dialog}
         (->> (widget-findings :missing-accessible-name widget-aliases)
              (filter #(= widgets-file (:file %)))
              (map :kw)
              set))
      "each finding names the widget role its wrapper is mapped to"))

(def ^:private ids-project "test-projects/a11y-ids")

(def ^:private ids-file (str ids-project "/app/idsapp/ids.cljs"))

(defn- run-ids-project
  ([dirs] (run-ids-project dirs {}))
  ([dirs component-aliases]
   (mapcat #(-> % :group-results first :missing-accessible-name) (core/run-all (mapv #(disk/typed-path ids-project %) dirs)
                                                                               [(a11y/make-group
                                                                                 {:component-aliases component-aliases})]))))

(defn- ids-project-fn-names [file findings]
  (set (fn-names-in (str ids-project "/" file) findings)))

(deftest missing-accessible-name-unreferenced-id-fixture-test
  (let [findings (run-ids-project ["app"] widget-aliases)]
    (is (= ["bad-dialog-orphan-id"
            "bad-select-orphan-id"
            "bad-textarea-orphan-id"
            "bad-textarea-orphan-shorthand"]
           (sort (fn-names-in ids-file findings)))
        "only id no other string writes is reported, once")
    (is (= (->> findings
                (filter #(= ids-file (:file %)))
                (sort-by :row))
           (filter #(= ids-file (:file %)) findings))
        "findings keep source order")
    (is (= #{"orphan-select" "orphan-notes" "orphan-shorthand"}
           (->> findings
                (filter #(= ids-file (:file %)))
                (keep :hint)
                (map #(second (re-find #"contains the id \"([^\"]+)\", so no label points at it" %)))
                set))
        "each finding names its id")))

(deftest missing-accessible-name-unreferenced-id-across-directories-test
  (is (= #{"bad-orphan-id"}
         (ids-project-fn-names "app/idsapp/form.cljs" (run-ids-project ["app" "shared"])))
      "label in another directory of run points at id")
  (is (= #{"bad-orphan-id" "ok-labelled-from-shared-dir"}
         (ids-project-fn-names "app/idsapp/form.cljs" (run-ids-project ["app"])))
      "label outside run is not seen")
  (is (empty? (ids-project-fn-names "cljc/idsapp/form.cljs" (run-ids-project ["cljc"])))
      "label inside reader conditional points at id")
  (is (empty? (ids-project-fn-names "cljc/idsapp/form.cljs" (run-ids-project ["cljc"])))
      "file opening on reader conditional is read again on second run"))

(deftest missing-accessible-name-unreferenced-id-label-component-test
  (let [findings (fn [config]
                   (ids-project-fn-names
                    "app/idsapp/field_ids.cljs"
                    (mapcat #(-> % :group-results first :missing-accessible-name)
                            (core/run-all [(disk/typed-path ids-project "app")] [(a11y/make-group config)]))))]
    (is (= #{"textarea-in-labelled-field"} (findings {}))
        "id in field wrapper no label points at is reported without config")
    (is (empty? (findings {:label-components {'blogapp.ui/field :label}}))
        "label component points its label at id it gives control")))

(deftest missing-accessible-name-unreferenced-id-computed-reference-test
  (is (= #{"bad-id-no-literal-contains"}
         (ids-project-fn-names "computed/idsapp/field.cljs" (run-ids-project ["computed"])))
      "computed for may be built from any literal id contains")
  (is (= #{"bad-id-no-literal-contains"}
         (ids-project-fn-names "computed-js/idsapp/field.cljs" (run-ids-project ["computed-js"])))
      "string key names computed reference")
  (is (= #{"bad-id-no-literal-contains"}
         (ids-project-fn-names "computed-prop/idsapp/field.cljs" (run-ids-project ["computed-prop"])))
      "dom property names computed reference")
  (is (= #{"bad-id-no-literal-contains"}
         (ids-project-fn-names "computed-interop/idsapp/field.cljs" (run-ids-project ["computed-interop"])))
      "interop property names computed reference")
  (is (= #{"bad-id-no-literal-contains"}
         (ids-project-fn-names "computed-prop/idsapp/field.cljs" (run-ids-project ["computed-prop"])))
      "same file analyzed twice in a row is read again"))

(deftest label-not-associated-widget-fixture-test
  (is (= #{"bad-dialog-in-label"
           "bad-label-around-literal-switch"
           "bad-label-around-separator"}
         (fn-names (widget-findings :label-not-associated widget-aliases)))
      "label around aliased widget labels it"))

(def ^:private label-schemas-file (str fixture-dir "/label_schemas.cljc"))

(deftest label-not-associated-malli-entry-test
  (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir) [a11y/group])
        reported (fn-names-in label-schemas-file (:label-not-associated (first group-results)))]
    (is (= #{"bad-label-entry-with-a-title-property"
             "bad-label-around-a-span"
             "bad-label-around-a-strong-with-props"
             "bad-label-around-a-span-with-metadata"
             "bad-label-with-nil-for"
             "bad-label-around-interop"
             "bad-label-text-beside-a-schema-head"
             "bad-label-with-a-dom-attr-over-a-schema-head"
             "bad-label-around-an-svg-symbol-with-text"
             "bad-label-around-an-svg-symbol-beside-a-caption"
             "bad-label-around-an-empty-svg-symbol"
             "bad-label-around-an-image-map-beside-a-caption"
             "bad-label-around-an-image-map"
             "bad-label-around-a-map-with-text"
             "bad-label-around-a-maybe-with-text"
             "bad-label-with-called-properties-and-a-quoted-element"
             "bad-label-with-called-properties-and-a-quoted-symbol"}
           reported)
        "Malli schemas all through mark entries in a function body and in a call def; markup stays reported")))

(def ^:private label-props-file (str fixture-dir "/label_props.cljs"))

(def ^:private label-props-aliases
  {'blogapp.ui/icon-button {:label-props #{:label}
                            :tag :button}
   'blogapp.ui/switch :switch
   'blogapp.ui/toggle {:label-props [:label :label-text]
                       :tag :switch}})

(deftest label-props-fixture-test
  (let [results (first (:group-results (core/run (disk/typed-path fixture-dir) [(a11y/make-group
                                                                                 {:component-aliases label-props-aliases})])))]
    (is (= #{"bad-toggle-unlabeled"
             "bad-toggle-blank-label"
             "bad-toggle-blank-label-beside-blank-aria-label"
             "bad-switch-label-prop-not-listed"}
           (fn-names-in label-props-file (:missing-accessible-name results)))
        "label prop listed on alias names wrapper, and only non-blank one")
    (is (= #{"bad-icon-button-unlabeled"}
           (fn-names-in label-props-file (:empty-interactive-element results)))
        "label prop names aliased button too")
    (is (= #{"bad-repeated-literal-label"}
           (fn-names-in label-props-file (:repeated-accessible-name results)))
        "label prop alone is read as name text, never beside aria-label, and alt inside button it names names nothing")))

(deftest label-props-glob-fixture-test
  (let [glob-aliases {'blogapp.ui/* {:label-props :label
                                     :tag :switch}}
        findings (fn-names-in
                  label-props-file
                  (-> (core/run (disk/typed-path fixture-dir) [(a11y/make-group {:component-aliases glob-aliases})])
                      :group-results
                      first
                      :missing-accessible-name))]
    (is (contains? findings "bad-toggle-unlabeled")
        "glob key maps every var to its map value")
    (is (not (contains? findings "ok-toggle-label"))
        "single keyword reads as one label prop")))

(defn- separator-findings [& dirs]
  (mapcat
   #(-> % :group-results first :missing-accessible-name)
   (core/run-all (mapv #(disk/typed-path
                         "test-projects/a11y-separator" %) dirs) [(a11y/make-group {})])))

(defn- separator-fn-names [file findings]
  (set (fn-names-in (str "test-projects/a11y-separator/" file) findings)))

(deftest missing-accessible-name-separator-count-test
  (is (empty? (separator-findings "one-a"))
      "one focusable separator in run needs no name")
  (is (= #{"bad-first-separator" "bad-second-separator"}
         (separator-fn-names "pair/sepapp/split.cljs" (separator-findings "pair")))
      "two focusable separators each need name")
  (is (= #{"bad-unnamed-separator"}
         (separator-fn-names "one-a/sepapp/layout.cljs" (separator-findings "one-a" "one-b")))
      "separators in other directories of run count"))

(deftest missing-accessible-name-separator-hint-test
  (is (= #{(str "One of 8 focusable separators in the run, and WAI-ARIA asks each to be named. "
                "Add :aria-labelledby with the id of the resized pane's heading, or :aria-label.")}
         (->> (widget-findings :missing-accessible-name widget-aliases)
              (filter #(= :separator (:kw %)))
              (map :hint)
              set))
      "hint counts focusable separators in run"))

(def ^:private interop-file (str fixture-dir "/interop.cljs"))

(def ^:private interop-aliases
  {'react-resizable-panels/PanelResizeHandle :separator
   "@acme/ui-kit/Button" :button
   "@acme/ui-kit/Icon" :svg
   "@acme/ui-kit/Input" :input
   "@acme/ui-kit/Switch" :switch
   "@acme/ui-kit/TextArea" :textarea})

(deftest missing-accessible-name-interop-fixture-test
  (let [findings (widget-findings :missing-accessible-name interop-aliases)]
    (is (= #{"bad-interop-handle-unnamed"
             "bad-interop-aliased-ns-handle-unnamed"
             "bad-interop-switch-unnamed"}
           (set (fn-names-in interop-file findings)))
        "interop component mapped by alias is checked like wrapper call")
    (is (contains? (->> findings
                        (map :form)
                        set) "[:> PanelResizeHandle {:class \"handle\"}]")
        "finding shows form as written")
    (is (empty? (fn-names-in interop-file (widget-findings :missing-accessible-name {})))
        "unmapped interop component stays inert")))

(deftest empty-interactive-element-interop-fixture-test
  (is (= #{"bad-button-holding-a-component-rendering-an-interop-icon"}
         (fn-names-in interop-file (widget-findings :empty-interactive-element interop-aliases)))
      "local component is read with its interop calls unwrapped"))

(deftest label-not-associated-interop-fixture-test
  (is (empty? (fn-names-in interop-file (widget-findings :label-not-associated interop-aliases)))
      "label around interop textarea labels it"))

(deftest interop-parent-and-child-read-as-calls-test
  (is (empty? (fn-names-in interop-file (widget-findings :repeated-accessible-name interop-aliases)))
      "interop parent named per item names its image")
  (let [nested (filter #(= interop-file (:file %)) (widget-findings :nested-interactive-element interop-aliases))]
    (is (= #{"bad-interop-button-holding-button" "bad-button-holding-interop-button"}
           (set (fn-names-in interop-file nested)))
        "hidden interop input is no interactive content")
    (is (= [45 "[:> Button {:aria-label \"Outer\"} [:div [:button \"Inner\"]]]"]
           ((juxt :row :form) (->> nested
                                   (filter #(= 45 (:row %)))
                                   first)))
        "finding keeps row and form as written")
    (is (contains? (->> nested
                        (map :inner-form)
                        set) "[:> Button {:aria-label \"More\"}]")
        "nested interop element shows as written")
    (is (re-find #"line 48" (->> nested (filter #(= 45 (:row %))) first :hint))
        "inner element keeps its own line")))

(def ^:private field-captions-file (str fixture-dir "/field_captions.cljs"))

(def ^:private field-caption-aliases
  {'blogapp.ui/button :button
   'blogapp.ui/select :combobox
   'blogapp.ui/switch :switch})

(defn- field-caption-findings [label-styles]
  (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir)
                                          [(a11y/make-group {:component-aliases field-caption-aliases
                                                             :label-styles label-styles})])]
    (:aria-label-beside-visible-label (first group-results))))

(deftest aria-label-beside-visible-label-fixture-test
  (is (= #{"bad-input-after-label"
           "bad-label-class-in-props-map"
           "bad-textarea-after-label"
           "bad-select-after-label"
           "bad-aliased-combobox-after-label"
           "bad-role-combobox-after-label"
           "bad-both-sides-wrapped"
           "bad-field-yielded-by-let"
           "bad-field-in-branch-inside-wrapper"
           "bad-field-with-key-metadata"
           "bad-label-styled-by-own-namespace"
           "bad-label-and-field-two-wrappers-deep"
           "bad-field-in-row-beside-label"
           "bad-flat-form-label-per-field"
           "bad-field-before-plain-component"
           "bad-field-with-hiccup-in-its-own-props"
           "bad-field-before-non-fields"}
         (set (fn-names-in field-captions-file
                           (field-caption-findings #{'blogapp.styles/field-label 'blogapp.field-captions/caption}))))
      "flags exactly the bad- cases")
  (let [counts (->> (field-caption-findings
                     #{'blogapp.styles/field-label})
                    (map #(first (fn-names-in field-captions-file [%])))
                    frequencies)]
    (is (= 2 (get counts "bad-flat-form-label-per-field"))
        "each label in a flat form names the field after it")
    (is (= 1 (get counts "bad-field-in-row-beside-label"))
        "label in previous row names only its own field"))
  (is (empty? (field-caption-findings nil))
      "no label styles configured flags nothing"))

(def ^:private data-vectors-file (str fixture-dir "/data_vectors.cljs"))

(deftest data-vectors-fixture-test
  (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir) [a11y/group])]
    (is (= #{"bad-bound-whole-shell"
             "bad-conj-child-shell"
             "bad-shell-after-sibling-child"
             "bad-shell-also-rendered"
             "bad-shell-filled-only-in-dead-code"
             "bad-shell-filled-only-in-other-namespace"
             "bad-shell-shadowed-by-local"
             "bad-shell-passed-as-value"
             "bad-shell-filled-with-icon-by-into"
             "bad-shell-filled-with-icon-by-conj"
             "bad-shell-rebuilt-without-child"
             "bad-multi-arity-shell"
             "bad-button-holding-a-local-component"
             "bad-button-holding-an-icon-prop"
             "bad-button-holding-an-icon-component"
             "bad-button-holding-a-referred-icon"
             "bad-unreturned-button"
             "bad-shell-in-for-binding"
             "bad-shell-in-let-body"
             "bad-shell-rebuilt-inside-other-element"
             "bad-shell-rebuilt-only-in-bindings"
             "bad-shell-applied"
             "bad-public-shell"
             "bad-shell-rebuilt-with-icon"
             "bad-shell-rebuilt-empty-in-one-branch"}
           (fn-names-in data-vectors-file (:empty-interactive-element (first group-results))))
        "shell every live caller fills is left alone, any other empty control is flagged")))

(def ^:private local-components-file (str fixture-dir "/local_components.cljs"))

(deftest local-components-fixture-test
  (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir) [a11y/group])]
    (is (= #{"bad-button-holding-a-component-rendering-an-icon"
             "bad-button-holding-a-component-rendering-a-decorative-image"
             "bad-button-holding-an-external-component"
             "bad-button-holding-a-self-rendering-component"
             "bad-button-holding-a-component-cycle"
             "bad-button-holding-text-past-the-depth-limit"
             "bad-button-holding-a-shadowed-component"
             "bad-button-holding-a-component-returning-a-var"
             "bad-button-holding-an-icon-through-a-parameter"
             "bad-button-holding-an-icon-through-a-destructured-key"
             "bad-button-holding-an-icon-through-a-renamed-key"
             "bad-button-holding-an-icon-through-the-matching-arity"
             "bad-button-holding-an-icon-through-a-variadic-component"
             "bad-button-holding-an-icon-through-a-branch"
             "bad-button-holding-an-icon-through-a-let-bound-map"
             "bad-button-holding-an-icon-through-a-def-map"
             "bad-button-holding-text-a-component-hides"
             "bad-button-holding-a-symbol-a-component-hides"
             "bad-button-holding-text-a-component-drops"
             "bad-button-holding-a-map-a-component-drops"
             "bad-button-holding-an-icon-through-a-fixed-arity"
             "bad-button-holding-a-component-with-an-empty-alt-argument"}
           (fn-names-in local-components-file (:empty-interactive-element (first group-results))))
        "control named by text a same-file component renders is left alone, any other empty control is flagged")))

(def ^:private hidden-text-file (str fixture-dir "/hidden_text.cljs"))

(deftest hidden-text-fixture-test
  (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir) [a11y/group])]
    (is (= #{"bad-button-holding-only-hidden-text"
             "bad-button-holding-text-hidden-with-a-string"
             "bad-button-holding-text-hidden-with-a-keyword"
             "bad-button-holding-a-component-rendering-hidden-text"}
           (fn-names-in hidden-text-file (:empty-interactive-element (first group-results))))
        "text inside an aria-hidden element names nothing")))

(def ^:private field-wrappers-file (str fixture-dir "/field_wrappers.cljs"))

(defn- field-wrapper-findings [label-components]
  (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir)
                                          [(a11y/make-group {:component-aliases {'blogapp.ui/select :combobox}
                                                             :label-components label-components})])]
    (fn-names-in field-wrappers-file (:missing-accessible-name (first group-results)))))

(deftest missing-accessible-name-label-component-fixture-test
  (is (= #{"bad-select-in-field-without-label"
           "bad-select-in-field-with-nil-label"
           "bad-select-in-field-without-props"
           "bad-select-after-keyword-argument"
           "bad-textarea-inside-div-in-field"
           "bad-second-control-in-field"
           "bad-select-in-other-prop-of-field"
           "bad-dialog-in-labelled-field"
           "bad-div-with-metadata-in-field"
           "bad-second-control-of-inner-field"
           "bad-second-control-below-layout"
           "bad-field-with-bound-hint"
           "bad-field-with-bound-string"
           "bad-props-after-discarded-form"
           "bad-div-in-conditional-control"
           "bad-div-with-metadata-in-conditional-control"}
         (field-wrapper-findings {'blogapp.ui/field #{:label}}))
      "flags exactly the bad- cases")
  (is (= #{"ok-select-in-labelled-field"
           "ok-textarea-in-referred-field"
           "ok-field-with-computed-label"
           "ok-field-with-opaque-props"
           "ok-field-with-computed-key"
           "ok-select-through-component"
           "ok-select-in-conditional-control"
           "bad-select-in-field-without-label"
           "bad-select-in-field-with-nil-label"
           "bad-select-in-field-without-props"
           "bad-select-after-keyword-argument"
           "bad-textarea-inside-div-in-field"
           "bad-second-control-in-field"
           "bad-select-in-other-prop-of-field"
           "bad-dialog-in-labelled-field"
           "bad-div-with-metadata-in-field"
           "bad-second-control-of-inner-field"
           "bad-second-control-below-layout"
           "bad-field-with-bound-hint"
           "bad-field-with-bound-string"
           "ok-control-after-discarded-form"
           "ok-props-after-discarded-form"
           "ok-control-with-metadata"
           "ok-field-with-built-props"
           "ok-control-through-unlabelled-field"
           "bad-props-after-discarded-form"
           "bad-div-in-conditional-control"
           "bad-div-with-metadata-in-conditional-control"
           "ok-control-through-interop"
           "ok-control-bound-in-control-form"}
         (field-wrapper-findings nil))
      "no label components configured leaves every field unlabelled")
  (is (= (field-wrapper-findings {'blogapp.ui/field #{:label}})
         (field-wrapper-findings {'blogapp.ui/field :label}))
      "one keyword reads as set of one prop")
  (is (= (field-wrapper-findings {'blogapp.ui/field #{:label}})
         (field-wrapper-findings {'blogapp.ui/* #{:label}}))
      "namespace glob lists every var there")
  (is (= (field-wrapper-findings {'blogapp.ui/field #{:label}})
         (field-wrapper-findings {'blogapp.ui/* #{:hint-text}
                                  'blogapp.ui/field #{:label}}))
      "exact key wins over namespace glob"))

(def ^:private built-attrs-file (str fixture-dir "/built_attrs.cljc"))

(deftest attribute-rules-read-final-keys-of-built-maps-test
  (let [result (first (:group-results (core/run (disk/typed-path fixture-dir) [a11y/group])))
        reported (fn [rule] (fn-names-in built-attrs-file (get result rule)))]
    (is (= #{"bad-built-positive-tabindex" "bad-built-positive-tabindex-merged-last"}
           (reported :invalid-tabindex))
        "tab index written after the base")
    (is (= #{"bad-built-alert-downgraded-to-polite"}
           (reported :aria-live-contradicts-role))
        "role and aria-live written after the base")
    (is (= #{"bad-built-hidden-wrapper" "bad-built-wrapper-inside-hidden-wrapper"}
           (reported :aria-hidden-focusable))
        "aria-hidden written after the base, over a focusable child")
    (is (= 2 (->> result :aria-hidden-focusable (filter #(= built-attrs-file (:file %))) count))
        "hidden wrapper inside another reported once")
    (is (= #{"bad-img-alt-behind-discarded-key"}
           (reported :img-alt-missing))
        "map built without the discarded key")))

(defn- definitions-by-row
  "Map each row of `file` that opens a top-level definition to that definition's name."
  [file]
  (into {}
        (keep-indexed (fn [i line]
                        (when-let [[_ definition] (re-find #"^\((?:defn-?|def) (\S+)" line)]
                          [(inc i) definition])))
        (str/split-lines (slurp file))))

(defn- flagged-definitions [found]
  (let [names (definitions-by-row "test-projects/a11y-app/src/blogapp/button_types.cljs")]
    (->> found
         (map #(get names (:row %)))
         set)))

(deftest button-missing-type-fixture-test
  (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir) [a11y/group])
        found (->> (first group-results)
                   :button-missing-type
                   (filter #(str/ends-with? (:file %) "button_types.cljs")))
        flagged (flagged-definitions found)]

    (testing "flags a button that submits by default"
      (doseq [[definition shape] [["no-props" "a text child and no props"]
                                  ["no-type" "a literal map with no :type"]
                                  ["class-shorthand" "a :button.class tag"]
                                  ["id-shorthand" "a :button#id tag"]
                                  ["nil-type" ":type nil, which Reagent omits"]
                                  ["false-type" ":type false, which Reagent omits"]
                                  ["let-bound-props" "a let-bound map with no :type"]
                                  ["def-bound-props" "a def-bound map with no :type"]
                                  ["complete-built" "a fully readable built map with no :type"]
                                  ["label-symbol" "a symbol that names a string, so no props"]]]
        (is (contains? flagged definition)
            shape)))

    (testing "flags a literal type that is not a button type"
      (doseq [[definition shape] [["invalid-string" "a string"]
                                  ["invalid-keyword" "a keyword"]
                                  ["built-invalid" "a value set last on a built map"]
                                  ["numeric-type" "a number"]
                                  ["number-before-label" "a symbol bound to a number holds no props"]
                                  ["multi-line-symbol-label" "a symbol bound to a multi-line string"]
                                  ["malli-title" "a Malli entry with a :title, which reads as markup as for a label"]
                                  ["keyed-in-for" "a :key and a computed label"]
                                  ["id-only" "an :id and a label parameter"]
                                  ["style-only" "a :style and a text parameter"]
                                  ["reset-markup" "markup that reset! stores"]
                                  ["assoc-markup" "markup that assoc stores"]
                                  ["swap-assoc-markup" "markup that assoc stores through swap!"]
                                  ["get-default-markup" "markup given as the default of get"]
                                  ["swap-path-past-value" "markup assoc stores through swap!, not an assoc-in path"]
                                  ["swap-assoc-in-value" "markup assoc-in stores through swap!, after the path"]
                                  ["swap-conj-markup" "markup conj appends through swap!"]]]
        (is (contains? flagged definition)
            shape)))

    (testing "leaves a button whose type is written or may be, and vectors that are not buttons"
      (doseq [[definition shape] [["typed-button" "type button"]
                                  ["submit-button" "type submit"]
                                  ["reset-button" "type reset as a keyword"]
                                  ["upper-case-type" "\"Button\", which HTML reads as button"]
                                  ["upper-case-keyword-type" ":Submit, which HTML reads as submit"]
                                  ["symbol-type" "a type held in a symbol"]
                                  ["opaque-props" "props held in a symbol"]
                                  ["discarded-before-props" "props held in a symbol after #_"]
                                  ["call-props" "props from a call"]
                                  ["built-unknown" "a built map whose unread part may set the type"]
                                  ["merged-type" "a type the merged props may replace"]
                                  ["string-keys" "a map with string keys"]
                                  ["component-button" "a component with no alias"]
                                  ["not-a-button" "a div with a button role"]
                                  ["text-input" "an input, whose :type is not a button type"]
                                  ["data-path" "a [:button :primary] data path"]
                                  ["selector" "a Garden selector with a nested [:& …] block"]
                                  ["button-shell" "a shell its caller fills with a type"]
                                  ["bare-button" "no children, which a [:button] data path shares"]
                                  ["symbol-bound-props" "a symbol bound to another symbol"]
                                  ["chained-props" "a symbol bound to a symbol that names a typed map"]
                                  ["discarded-before-map" "a typed map after #_"]
                                  ["malli-entry" "a Malli entry with properties"]
                                  ["malli-nested" "a Malli entry with a nested schema"]
                                  ["plain-selector" "a Garden rule with only CSS properties"]
                                  ["one-key-path" "a one-key data path"]
                                  ["computed-type" "a type an if computes"]
                                  ["named-type" "a type a call computes"]
                                  ["conditional-type" "a type in a reader conditional"]
                                  ["built-computed-type" "a computed type set last on a built map"]
                                  ["keyword-path-with-text" "a keyword after the tag, then text"]
                                  ["nested-path" "a keyword after the tag, then a vector"]
                                  ["string-key-path" "a get-in path whose key names a string"]
                                  ["string-assoc-path" "an assoc-in path with a string key"]
                                  ["threaded-path" "an update-in path in a some-> thread"]
                                  ["thread-first-path" "a get-in path in a -> thread"]
                                  ["swap-path" "an assoc-in path passed through swap!"]
                                  ["dispatched-event" "a dispatched event"]
                                  ["get-key" "a vector key passed to get"]]]
        (is (not (contains? flagged definition))
            shape)))

    (testing "flags exactly those"
      (is (= 29 (count found))))

    (testing "leaves other rules quiet on props a symbol passes on"
      (let [result (first group-results)
            in-fixture (fn [k] (->> (get result k)
                                    (filter #(str/ends-with? (:file %) "button_types.cljs"))
                                    flagged-definitions))]
        (is (not (contains? (in-fixture :label-not-associated) "symbol-bound-label"))
            "label-not-associated")
        (is (not (contains? (in-fixture :aria-hidden-focusable) "symbol-bound-hidden"))
            "aria-hidden-focusable")
        (is (not (contains? (in-fixture :label-not-associated) "garden-label"))
            "a Garden [:label …] rule is no label")
        (is (contains? (in-fixture :missing-accessible-name) "discarded-before-text")
            "a #_ props map names nothing, so the text after it is read")
        (is (contains? (in-fixture :missing-accessible-name) "symbol-text-area")
            "a symbol bound to text holds no props, so it names nothing")
        (is (not (contains? (in-fixture :label-not-associated) "label-path"))
            "an assoc-in path is no label")
        (is (contains? (in-fixture :label-not-associated) "reset-label")
            "a label that reset! stores is markup")))

    (testing "keeps two buttons that differ only past the snippet cut apart"
      (let [names (definitions-by-row "test-projects/a11y-app/src/blogapp/button_types.cljs")
            identity-of (fn [definition]
                          (some #(when (= definition (get names (:row %)))
                                   (baseline/issue->identity :button-missing-type %))
                                found))]
        (is (= (:form (identity-of "long-save")) (:form (identity-of "long-delete")))
            "both snippets run past the cut")
        (is (not= (identity-of "long-save") (identity-of "long-delete"))
            "the label snippet tells them apart")))))

(deftest button-missing-type-alias-fixture-test
  (let [group (a11y/make-group {:component-aliases {'blogapp.ui/button :button}})
        {:keys [group-results]} (core/run (disk/typed-path fixture-dir) [group])
        found (->> (first group-results)
                   :button-missing-type
                   (filter #(str/ends-with? (:file %) "button_types.cljs")))
        flagged (flagged-definitions found)]

    (testing "flags a styling keyword in the :type of an aliased button"
      (doseq [[definition shape] [["component-styling-type" "a literal :type :primary"]
                                  ["component-built-styling-type" "a :type :secondary set last on a built map"]]]
        (is (contains? flagged definition)
            shape)))

    (testing "leaves an aliased button that sets its own default type"
      (doseq [[definition shape] [["component-button" "no :type"]
                                  ["component-html-type" "an HTML type"]
                                  ["component-computed-type" "a computed type"]]]
        (is (not (contains? flagged definition))
            shape)))

    (testing "adds only those to the keyword-tag findings"
      (is (= 31 (count found))))))
