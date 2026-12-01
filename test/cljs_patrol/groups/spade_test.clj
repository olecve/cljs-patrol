(ns cljs-patrol.groups.spade-test
  (:require
   [cljs-patrol.group :as group]
   [cljs-patrol.groups.spade :as spade]
   [cljs-patrol.temp-project :as temp-project]
   [clojure.test :refer [deftest is testing]]))

(def ^:private defclass-decl {:kw :webapp.styles/container
                              :type :defclass
                              :file "styles.cljs"
                              :row 1})
(def ^:private defattrs-decl {:kw :webapp.styles/btn-attrs
                              :type :defattrs
                              :file "styles.cljs"
                              :row 5})
(def ^:private style-usage {:kw :webapp.styles/container
                            :type :style-call
                            :file "views.cljs"
                            :row 10})
(def ^:private defattrs-merged {:kw :webapp.styles/merged-attrs
                                :type :defattrs
                                :file "styles.cljs"
                                :row 7})
(def ^:private merge-usage {:kw :webapp.styles/merged-attrs
                            :type :style-call
                            :file "views.cljs"
                            :row 12
                            :context :as-data})
(def ^:private pseudo-hover {:kw :webapp.styles/menu-item-style
                             :type :pseudo-in-main-map
                             :selector ":&:hover"
                             :form ":webapp.styles/menu-item-style :&:hover"
                             :file "pseudo_styles.cljs"
                             :row 8})
(def ^:private pseudo-first-child {:kw :webapp.styles/card-section-attrs
                                   :type :pseudo-in-main-map
                                   :selector ":&:first-child"
                                   :form ":webapp.styles/card-section-attrs :&:first-child"
                                   :file "pseudo_styles.cljs"
                                   :row 14})
(def ^:private consecutive-before-after {:kw :webapp.styles/badge-marker-attrs
                                         :type :consecutive-self-selectors
                                         :selectors [":&:before" ":&:after"]
                                         :form ":webapp.styles/badge-marker-attrs [:&:before :&:after]"
                                         :file "pseudo_styles.cljs"
                                         :row 26})

(def ^:private ampersand-mid {:kw :webapp.styles/focus-within-style
                              :type :spade-ampersand-not-at-start
                              :selector "li:focus-within &"
                              :form ":webapp.styles/focus-within-style \"li:focus-within &\""
                              :file "selector_styles.cljs"
                              :row 8})
(def ^:private keyword-combinator {:kw :webapp.styles/child-combinator-style
                                   :type :spade-keyword-combinator-selector
                                   :selectors [":>" ":span"]
                                   :form ":webapp.styles/child-combinator-style [:> :span]"
                                   :file "selector_styles.cljs"
                                   :row 14})

(deftest analyze-test
  (testing "no styles declared — nothing unused"
    (is (empty? (:unused-styles (group/analyze spade/group {:declarations []
                                                            :usages []})))))

  (testing "declared and used — not unused"
    (let [result (group/analyze spade/group {:declarations [defclass-decl]
                                             :usages [style-usage]})]
      (is (empty? (:unused-styles result)))))

  (testing "declared but not used — unused"
    (let [result (group/analyze spade/group {:declarations [defclass-decl defattrs-decl]
                                             :usages []})]
      (is (= 2 (count (:unused-styles result))))))

  (testing "ignores non-spade declaration types"
    (let [other {:kw :webapp/sub
                 :type :sub
                 :file "f.cljs"
                 :row 1}
          result (group/analyze spade/group {:declarations [defclass-decl other]
                                             :usages []})]
      (is (= 1 (count (:unused-styles result))))))

  (testing "defattrs-as-data: flags defattrs read as data"
    (let [result (group/analyze spade/group
                                {:declarations [defattrs-merged]
                                 :usages [merge-usage]})]
      (is (= 1 (count (:defattrs-as-data result))))
      (is (= :webapp.styles/merged-attrs (-> result :defattrs-as-data first :kw)))))

  (testing "defattrs-as-data: does not flag defattrs passed on whole"
    (let [plain-usage {:kw :webapp.styles/btn-attrs
                       :type :style-call
                       :file "v.cljs"
                       :row 3
                       :context nil}
          result (group/analyze spade/group
                                {:declarations [defattrs-decl]
                                 :usages [plain-usage]})]
      (is (empty? (:defattrs-as-data result)))))

  (testing "pseudo-in-main-map: surfaces findings from declarations"
    (let [result (group/analyze spade/group
                                {:declarations [defclass-decl pseudo-hover pseudo-first-child]
                                 :usages [style-usage]})]
      (is (= 2 (count (:pseudo-in-main-map result))))
      (is (= #{":&:hover" ":&:first-child"}
             (->> result :pseudo-in-main-map (map :selector) set)))))

  (testing "pseudo-in-main-map: does not double-count style as unused"
    (let [result (group/analyze spade/group
                                {:declarations [pseudo-hover]
                                 :usages []})]
      (is (empty? (:unused-styles result)))))

  (testing "consecutive-self-selectors: surfaces findings from declarations"
    (let [result (group/analyze spade/group
                                {:declarations [defclass-decl consecutive-before-after]
                                 :usages [style-usage]})]
      (is (= 1 (count (:consecutive-self-selectors result))))
      (is (= [":&:before" ":&:after"]
             (-> result :consecutive-self-selectors first :selectors)))))

  (testing "spade-ampersand-not-at-start: surfaces findings from declarations"
    (let [result (group/analyze spade/group
                                {:declarations [defclass-decl ampersand-mid]
                                 :usages [style-usage]})]
      (is (= 1 (count (:spade-ampersand-not-at-start result))))
      (is (= "li:focus-within &"
             (-> result :spade-ampersand-not-at-start first :selector)))))

  (testing "spade-keyword-combinator-selector: surfaces findings from declarations"
    (let [result (group/analyze spade/group
                                {:declarations [defclass-decl keyword-combinator]
                                 :usages [style-usage]})]
      (is (= 1 (count (:spade-keyword-combinator-selector result))))
      (is (= [":>" ":span"]
             (-> result :spade-keyword-combinator-selector first :selectors)))))

  (testing "selector findings do not double-count the style as unused"
    (let [result (group/analyze spade/group
                                {:declarations [ampersand-mid keyword-combinator]
                                 :usages []})]
      (is (empty? (:unused-styles result))))))

(deftest failed?-test
  (testing "fails when unused styles exist"
    (is (group/failed? spade/group {:unused-styles [defclass-decl]})))

  (testing "does not fail when no unused styles"
    (is (not (group/failed? spade/group {:unused-styles []}))))

  (testing "does not fail for defattrs-as-data (warning only)"
    (is (not (group/failed? spade/group {:unused-styles []
                                         :defattrs-as-data [defattrs-merged]}))))

  (testing "fails when pseudo-in-main-map findings exist"
    (is (group/failed? spade/group {:unused-styles []
                                    :pseudo-in-main-map [pseudo-hover]})))

  (testing "fails when consecutive-self-selectors findings exist"
    (is (group/failed? spade/group {:unused-styles []
                                    :consecutive-self-selectors [consecutive-before-after]})))

  (testing "fails when spade-ampersand-not-at-start findings exist"
    (is (group/failed? spade/group {:unused-styles []
                                    :spade-ampersand-not-at-start [ampersand-mid]})))

  (testing "fails when spade-keyword-combinator-selector findings exist"
    (is (group/failed? spade/group {:unused-styles []
                                    :spade-keyword-combinator-selector [keyword-combinator]}))))

(deftest summary-lines-test
  (let [lines (group/summary-lines spade/group {:unused-styles [defclass-decl defattrs-decl]
                                                :defattrs-as-data [defattrs-merged]
                                                :pseudo-in-main-map [pseudo-hover pseudo-first-child]
                                                :consecutive-self-selectors [consecutive-before-after]
                                                :spade-ampersand-not-at-start [ampersand-mid]
                                                :spade-keyword-combinator-selector [keyword-combinator]})]
    (is (= 6 (count lines)))
    (is (= 2 (second (nth lines 0))))
    (is (= 1 (second (nth lines 1))))
    (is (= 2 (second (nth lines 2))))
    (is (= 1 (second (nth lines 3))))
    (is (= 1 (second (nth lines 4))))
    (is (= 1 (second (nth lines 5))))))

(deftest metadata-keyed-style-call-is-local
  (let [result (temp-project/run-group
                spade/group
                {"app/view.cljs" "(ns app.view) (defattrs style [] {:color :gray}) (fn [{:keys [^:local style]}] (assoc (style) :title text))"})]
    (is (empty? (get-in result [:results :defattrs-as-data]))
        "metadata wrapped style local is no defattrs read as data")))
