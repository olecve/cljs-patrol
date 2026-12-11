(ns cljs-patrol.integration.analysis-test
  (:require
   [cljs-patrol.core :as core]
   [cljs-patrol.disk :as disk]
   [cljs-patrol.group :as group]
   [cljs-patrol.groups.re-frame :as re-frame]
   [cljs-patrol.groups.reagent :as reagent]
   [cljs-patrol.groups.spade :as spade]
   [clojure.test :refer [deftest is testing]]))

(def ^:private fixture-dir "test-projects/re-frame-spade-app/src/webapp")
(def ^:private all-groups [re-frame/group spade/group reagent/group])

(deftest spade-handler-shared-by-groups-runs-once
  (let [handle-list (:handle-list (group/parse-handlers spade/group))]
    (with-redefs [spade/handle-list (fn [& args] (apply handle-list args))]
      (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir) all-groups)]
        (is (= [:webapp.styles/merged-attrs]
               (->> (nth group-results 1)
                    :defattrs-as-data
                    (map :kw)))
            "spade declarations collected once when spade handler is replaced after load")))))

(deftest full-analysis-test
  (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir) all-groups)
        re-frame-result (nth group-results 0)
        spade-result (nth group-results 1)
        reagent-result (nth group-results 2)]

    (testing "detects unused re-frame subscription"
      (is (= 1 (count (:unused-subs re-frame-result))))
      (is (= #{:webapp.subs/unused-sub}
             (->> re-frame-result :unused-subs (map :kw) set))))

    (testing "detects unused re-frame event"
      (is (= 1 (count (:unused-events re-frame-result))))
      (is (= #{:webapp.events/unused-event}
             (->> re-frame-result :unused-events (map :kw) set))))

    (testing "detects phantom subscription"
      (is (= 1 (count (:phantom-subs re-frame-result))))
      (is (= #{:webapp.phantom/ghost-sub}
             (->> re-frame-result :phantom-subs (map :kw) set))))

    (testing "does not flag used subscription as unused"
      (is (not (contains? (->> re-frame-result :unused-subs (map :kw) set)
                          :webapp.subs/used-sub))))

    (testing "detects unused Spade styles"
      (is (= 2 (count (:unused-styles spade-result))))
      (is (= #{:webapp.styles/unused-style :webapp.styles/unused-attrs}
             (->> spade-result :unused-styles (map :kw) set))))

    (testing "does not flag used style as unused"
      (is (not (contains? (->> spade-result :unused-styles (map :kw) set)
                          :webapp.styles/container-style))))

    (testing "detects defattrs read as data"
      (is (= 1 (count (:defattrs-as-data spade-result))))
      (is (= #{:webapp.styles/merged-attrs}
             (->> spade-result :defattrs-as-data (map :kw) set))))

    (testing "detects pseudo-selectors misplaced inside the main style map"
      (let [findings (:pseudo-in-main-map spade-result)]
        (is (= 5 (count findings)))
        (is (= #{[:webapp.pseudo-styles/menu-item-style ":&:hover" ""]
                 [:webapp.pseudo-styles/menu-item-style ":&:focus" ":.icon"]
                 [:webapp.pseudo-styles/card-section-attrs ":&:first-child" ""]
                 [:webapp.pseudo-styles/card-section-attrs ":&:last-child" ""]
                 [:webapp.pseudo-styles/tab-style ":&:focus-visible>svg" ""]}
               (->> findings
                    (map (juxt :kw :selector :block))
                    set))
            "the map of a nested selector block carries the same fault as the base map")))

    (testing "reads a style declaration whose name carries metadata"
      (is (contains? (->> spade-result :pseudo-in-main-map (map :kw) set)
                     :webapp.pseudo-styles/tab-style)
          "(defclass ^:private tab-style …) — the name sits behind a meta node"))

    (testing "does not flag pseudo-selectors placed correctly in their own vector"
      (is (not (contains? (->> spade-result :pseudo-in-main-map (map :kw) set)
                          :webapp.pseudo-styles/icon-button-style))))

    (testing "detects consecutive self-selectors in a sibling vector"
      (let [findings (:consecutive-self-selectors spade-result)]
        (is (= 3 (count findings)))
        (is (= #{[:webapp.pseudo-styles/badge-marker-attrs [":&:before" ":&:after"] ""]
                 [:webapp.pseudo-styles/menu-item-style [":&:before" ":&:after"] ":.icon"]
                 [:webapp.pseudo-styles/callout-style [":&:hover" ":&:focus" ":&:focus-visible"] ""]}
               (->> findings
                    (map (juxt :kw :selectors :block))
                    set))
            "a self-pseudo chain nested under another selector is the same defect")))

    (testing "does not flag a self-selector chained with a descendant class"
      (is (not (contains? (->> spade-result :consecutive-self-selectors (map :kw) set)
                          :webapp.pseudo-styles/panel-style))))

    (testing "detects defclass used as sole attr"
      (is (= 3 (count (:defclass-as-sole-attr reagent-result))))
      (is (= #{:webapp.styles/sole-attr-style
               :webapp.styles/vector-sole-attr-style
               :webapp.local-styles/local-panel-style}
             (->> reagent-result :defclass-as-sole-attr (map :kw) set))))

    (testing "does not flag defclass in multi-element :class vector"
      (is (not (contains? (->> reagent-result :defclass-as-sole-attr (map :kw) set)
                          :webapp.styles/vector-multi-class-style))))

    (testing "detects redundant `into` around a keyed mapping body"
      (let [findings (:redundant-into-hiccup reagent-result)]
        (is (= 7 (count findings)))
        (is (= #{:ul :<> :p :tbody (symbol "card-body") (symbol "pseudo-styles/panel-style")}
               (->> findings
                    (map :kw)
                    set)))))

    (testing "does not flag plain-Clojure into forms"
      (let [forms (->> reagent-result :redundant-into-hiccup (map :form) set)]
        (is (not-any? #(re-find #"\(into \[\]" %) forms)
            "empty-vec into not flagged")
        (is (not-any? #(re-find #"\(into \[1 2 3\]" %) forms)
            "literal-head into not flagged")
        (is (not-any? #(re-find #"\(into \[:span\]\)" %) forms)
            "arity-1 into not flagged")))

    (testing "does not flag the shapes an into around hiccup is allowed to take"
      (let [forms (->> reagent-result :redundant-into-hiccup (map :form) set)
            flagged? (fn [pattern] (some #(re-find pattern %) forms))]
        (is (not (flagged? #"node->hiccup"))
            "keyless transducer keeps the into that splices its elements in")
        (is (not (flagged? #"\(into \[:ol\]"))
            "keyless for keeps the into that splices its elements in")
        (is (not (flagged? #"\(into \[:enum\]"))
            "malli enum schema is not hiccup")
        (is (not (flagged? #"\(into \[:map "))
            "malli map schema is not hiccup")
        (is (not (flagged? #"\(into \[:cart\]"))
            "re-frame db path is not hiccup")
        (is (not (flagged? #"content-key"))
            "a :key in the container's own props is not a key on the children")
        (is (not (flagged? #"expanded\?"))
            "a deref in the mapping body must not be made lazy")
        (is (not (flagged? #":special\? row"))
            "a body keying only one of its branches still needs the into")
        (is (not (flagged? #"\[:tr \[:td"))
            "a key on an element nested inside the produced one keys nothing")))

    (testing "detects an empty fragment props map"
      (is (= ["[:<> {} [:span \"Saved\"] [accept-button]]"
              "[:<> {} (when unsaved? [:span \"Unsaved\"])]"
              "[:<> {} busy-reason [spinner]]"]
             (->> reagent-result
                  :empty-fragment-props
                  (map :form)))
          "a keyed fragment is left alone"))

    (testing "detects a fragment around a single element"
      (is (= ["[:<> [:ul {:class \"list\"} (for [x items] ^{:key x} [:li x])]]"
              "[:<> [panel {:mode :search}]]"]
             (->> reagent-result
                  :redundant-fragment
                  (map :form)))
          "a fragment handed to a call as data, or one around several children, is left alone"))

    (testing "detects a let binding holding a component written inline"
      (is (= ["actions holds 2 elements with event handlers. Make it a component of its own."]
             (->> reagent-result
                  :inline-component
                  (map :hint)))
          "a binding holding one element with a handler is left alone"))

    (testing "detects duplicate subscription registration"
      (is (= 2 (count (:duplicate-subs re-frame-result))))
      (is (= #{:webapp.subs/used-sub} (->> re-frame-result :duplicate-subs (map :kw) set))))

    (testing "detects deprecated :dispatch-n effect"
      (is (= 1 (count (:deprecated-effects re-frame-result)))))

    (testing "deprecated effect has correct metadata"
      (let [dep (first (:deprecated-effects re-frame-result))]
        (is (= :deprecated (:type dep)))
        (is (= ":dispatch-n" (:effect dep)))))))

(deftest reagent-only-test
  (testing "reagent group works when run without spade group"
    (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir) [reagent/group])
          reagent-result (nth group-results 0)]
      (is (= 3 (count (:defclass-as-sole-attr reagent-result))))
      (is (= #{:webapp.styles/sole-attr-style
               :webapp.styles/vector-sole-attr-style
               :webapp.local-styles/local-panel-style}
             (->> reagent-result :defclass-as-sole-attr (map :kw) set))))))

(deftest issues-carry-tier-test
  (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir) all-groups)
        re-frame-result (nth group-results 0)
        spade-result (nth group-results 1)
        reagent-result (nth group-results 2)]
    (testing "re-frame issues get correct tier"
      (is (every? #(= :bugs (:tier %)) (:duplicate-subs re-frame-result)))
      (is (every? #(= :cleanup (:tier %)) (:unused-subs re-frame-result)))
      (is (every? #(= :cleanup (:tier %)) (:phantom-subs re-frame-result)))
      (is (every? #(= :deprecations (:tier %)) (:deprecated-effects re-frame-result))))

    (testing "info-only rules get :tier nil"
      (is (every? #(nil? (:tier %)) (:dynamic-sites re-frame-result))))

    (testing "spade and reagent issues get correct tier"
      (is (every? #(= :cleanup (:tier %)) (:unused-styles spade-result)))
      (is (every? #(= :deprecations (:tier %)) (:defattrs-as-data spade-result)))
      (is (every? #(= :bugs (:tier %)) (:pseudo-in-main-map spade-result)))
      (is (every? #(= :bugs (:tier %)) (:consecutive-self-selectors spade-result)))
      (is (every? #(= :deprecations (:tier %)) (:defclass-as-sole-attr reagent-result)))
      (is (every? #(= :cleanup (:tier %)) (:redundant-into-hiccup reagent-result)))
      (is (every? #(= :cleanup (:tier %)) (:empty-fragment-props reagent-result)))
      (is (every? #(= :cleanup (:tier %)) (:redundant-fragment reagent-result)))
      (is (every? #(= :cleanup (:tier %)) (:inline-component reagent-result))))))
