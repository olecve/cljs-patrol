(ns cljs-patrol.groups.spade-test
  (:require
   [cljs-patrol.group :as group]
   [cljs-patrol.groups.spade :as spade]
   [cljs-patrol.severity :as severity]
   [cljs-patrol.temp-project :as temp-project]
   [clojure.test :refer [deftest is testing]]
   [rewrite-clj.zip :as z]))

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
                                                :spade-keyword-combinator-selector [keyword-combinator]
                                                :nested-text-element [{:element "p"}]})]
    (is (= 7 (count lines)))
    (is (= 2 (second (nth lines 0))))
    (is (= 1 (second (nth lines 1))))
    (is (= 2 (second (nth lines 2))))
    (is (= 1 (second (nth lines 3))))
    (is (= 1 (second (nth lines 4))))
    (is (= 1 (second (nth lines 5))))
    (is (= ["Nested text element:" 1] (nth lines 6)))))

(deftest metadata-keyed-style-call-is-local
  (let [result (temp-project/run-group
                spade/group
                {"app/view.cljs" "(ns app.view) (defattrs style [] {:color :gray}) (fn [{:keys [^:local style]}] (assoc (style) :title text))"})]
    (is (empty? (get-in result [:results :defattrs-as-data]))
        "metadata wrapped style local is no defattrs read as data")))

(defn- text-findings
  ([source] (text-findings spade/group source))
  ([rule-group source]
   (let [{:keys [handle-list]} (group/parse-handlers rule-group)
         {:keys [decls]} (handle-list (z/of-string source) {:ns-name "styles"} "styles.cljs")]
     (:nested-text-element (group/analyze rule-group {:declarations decls})))))

(deftest nested-paragraph-reports-block
  (is (= [{:kw :styles/info-body
           :type :nested-text-element
           :elements ["p"]
           :selector ":p"
           :block ""
           :form ":styles/info-body [:p]"
           :file "styles.cljs"
           :row 3}]
         (text-findings "(defclass info-body []
                          {:padding \"8px\"}
                          [:p {:margin 0}])"))))

(deftest nested-span-reports-full-parent-path
  (is (= [[":ul :li" ":styles/info-body :ul :li [:span]"]]
         (->> "(defclass info-body []
                 [:ul {:padding-left \"16px\"}
                  [:li {:margin-bottom \"4px\"}
                   [:span {:color \"red\"}]]])"
              text-findings
              (mapv (juxt :block :form))))))

(deftest mapless-ancestors-report-only-selector-labels
  (is (= [":ul :li"]
         (->> "(defclass info-body [] [:ul [:li [:span {}]]])" text-findings (mapv :block)))))

(deftest conditional-child-retains-enclosing-selector
  (is (= [":ul"]
         (->> "(defclass body [active?] [:ul {} (when active? [:span {}])])" text-findings (mapv :block)))))

(deftest heading-pseudo-class-reports-heading
  (is (= [[["h3"] ":h3:first-child"]]
         (->> "(defattrs title [] [:h3:first-child {:margin 0}])" text-findings (mapv (juxt :elements :selector))))))

(deftest string-descendant-reports-first-element
  (is (= [[["p"] "\"p > a\"" ":styles/title [\"p > a\"]"]]
         (->> "(defattrs title [] [\"p > a\" {:color \"blue\"}])"
              text-findings
              (mapv (juxt :elements :selector :form))))))

(deftest sibling-vectors-report-once-each
  (is (= [[["p" "span"] ":p :span"] [["p"] ":p"]]
         (->> "(defclass title [] [:p :span {}] [:p {}])" text-findings (mapv (juxt :elements :selector))))))

(deftest default-elements-report-every-text-tag
  (let [tags ["p" "span" "div" "h1" "h2" "h3" "h4" "h5" "h6" "label" "a" "strong" "em"]]
    (doseq [tag tags]
      (is (= [[tag]]
             (->> (str "(defclass body [] [:" tag " {}])") text-findings (mapv :elements)))))))

(deftest plain-string-reports-paragraph
  (is (= [["p"]]
         (->> "(defclass body [] [\"p\" {}])" text-findings (mapv :elements)))))

(deftest paragraph-pseudo-class-reports-paragraph
  (is (= [["p"]]
         (->> "(defclass body [] [:p:first-child {}])" text-findings (mapv :elements)))))

(deftest span-class-reports-span
  (is (= [["span"]]
         (->> "(defclass body [] [:span.badge {}])" text-findings (mapv :elements)))))

(deftest id-selector-reports-element
  (is (= [["a"]]
         (->> "(defclass body [] [\"a#anchor\" {}])" text-findings (mapv :elements)))))

(deftest attribute-selector-reports-element
  (is (= [["span"]]
         (->> "(defclass body [] [\"span[title]\" {}])" text-findings (mapv :elements)))))

(deftest table-parts-are-left-alone
  (is (empty? (text-findings "(defclass body [] [:thead [:th {:padding 0}]])"))))

(deftest list-item-is-left-alone
  (is (empty? (text-findings "(defclass body [] [:ul [:li {:margin 0}]])"))))

(deftest svg-icon-is-left-alone
  (is (empty? (text-findings "(defclass body [] [:svg {:width \"16px\"}])"))))

(deftest button-is-left-alone
  (is (empty? (text-findings "(defclass body [] [:button {:pointer-events \"none\"}])"))))

(deftest input-is-left-alone
  (is (empty? (text-findings "(defclass body [] [:input {:margin 0}])"))))

(deftest parent-reference-is-left-alone
  (is (empty? (text-findings "(defclass body [] [:&:hover {:color \"red\"}])"))))

(deftest class-selector-is-left-alone
  (is (empty? (text-findings "(defclass body [] [:.title {:margin 0}])"))))

(deftest preformatted-text-is-left-alone
  (is (empty? (text-findings "(defclass body [] [:pre {:margin 0}])"))))

(deftest path-is-left-alone
  (is (empty? (text-findings "(defclass body [] [:path {}])"))))

(deftest abbreviation-is-left-alone
  (is (empty? (text-findings "(defclass body [] [:abbr {}])"))))

(deftest hyphenated-label-is-left-alone
  (is (empty? (text-findings "(defclass body [] [:label-x {}])"))))

(deftest hyphenated-link-is-left-alone
  (is (empty? (text-findings "(defclass body [] [\"a-b\" {}])"))))

(deftest leading-combinator-is-left-alone
  (is (empty? (text-findings "(defclass body [] [\"> p\" {:margin 0}])"))))

(deftest child-combinator-without-spaces-reports-element
  (is (= [["p"]]
         (->> "(defclass body [] [\"p>a\" {}])" text-findings (mapv :elements)))))

(deftest keyword-child-combinator-reports-element
  (is (= [["p"]]
         (->> "(defclass body [] [:p>a {}])" text-findings (mapv :elements)))))

(deftest adjacent-sibling-combinator-reports-element
  (is (= [["p"]]
         (->> "(defclass body [] [\"p+span\" {}])" text-findings (mapv :elements)))))

(deftest general-sibling-combinator-reports-element
  (is (= [["h2"]]
         (->> "(defclass body [] [\"h2~ul\" {}])" text-findings (mapv :elements)))))

(deftest comma-list-reports-first-element
  (is (= [["p"]]
         (->> "(defclass body [] [\"p, li\" {}])" text-findings (mapv :elements)))))

(deftest uppercase-tag-reports-element
  (is (= [["p"]]
         (->> "(defclass body [] [\"P\" {}])" text-findings (mapv :elements)))))

(deftest later-text-selector-reports-element
  (is (= [["p"]]
         (->> "(defclass body [] [:ul :p {}])" text-findings (mapv :elements)))))

(deftest heading-list-reports-once-with-every-heading
  (is (= [["h1" "h2" "h3"]]
         (->> "(defclass body [] [:h1 :h2 :h3 {}])" text-findings (mapv :elements)))))

(deftest configured-later-element-reports-vector
  (let [configured (spade/make-group {:nested-text-elements #{"h2"}})]
    (is (= [":h1 :h2"]
           (->> "(defclass body [] [:h1 :h2 {}])" (text-findings configured) (mapv :selector))))))

(deftest uppercase-configured-element-matches
  (let [configured (spade/make-group {:nested-text-elements #{"P"}})]
    (is (= 1 (count (text-findings configured "(defclass body [] [:p {}])"))))))

(deftest media-blocks-keep-separate-paths
  (is (= ["at-media {:max-width \"600px\"}" "at-media {:min-width \"900px\"}"]
         (->> "(defclass body []
                 (at-media {:max-width \"600px\"} [:p {}])
                 (at-media {:min-width \"900px\"} [:p {}]))"
              text-findings
              (mapv :block)))))

(deftest discarded-head-leaves-next-selector-first
  (is (= [["span"]]
         (->> "(defclass body [] [#_:ul :span {}])" text-findings (mapv :elements)))))

(deftest symbol-selector-is-left-alone
  (is (empty? (text-findings "(defclass body [] [p {}])"))))

(deftest map-value-is-left-alone
  (is (empty? (text-findings "(defclass body [] {:margin [:p {}]})"))))

(deftest quoted-selector-is-left-alone
  (is (empty? (text-findings "(defclass body [] '[:p {}])"))))

(deftest explicit-quote-is-left-alone
  (is (empty? (text-findings "(defclass body [] (quote [:p {}]))"))))

(deftest discarded-selector-is-left-alone
  (is (empty? (text-findings "(defclass body [] #_[:p {}])"))))

(deftest vector-without-selector-is-left-alone
  (is (empty? (text-findings "(defclass body [] [{}])"))))

(deftest configured-elements-replace-defaults
  (let [configured (spade/make-group {:nested-text-elements #{"p"}})]
    (is (= [["p"]]
           (->> "(defclass body [] [:p {}] [:span {}])" (text-findings configured) (mapv :elements))))))

(deftest configured-element-adds-custom-tag
  (let [configured (spade/make-group {:nested-text-elements #{"article"}})]
    (is (= [["article"]]
           (->> "(defclass body [] [:article.note {}])" (text-findings configured) (mapv :elements))))))

(deftest empty-element-set-leaves-paragraph-alone
  (let [configured (spade/make-group {:nested-text-elements #{}})]
    (is (empty? (text-findings configured "(defclass body [] [:p {}])")))))

(deftest invalid-element-set-reports-option
  (doseq [invalid [#{"p" :span} ["p"]]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":nested-text-elements must be a set of strings"
                          (spade/make-group {:nested-text-elements invalid})))))

(deftest nested-text-element-is-off-by-default
  (is (= :off (:nested-text-element (group/default-levels spade/group)))))

(deftest nested-text-element-requires-its-own-key
  (doseq [[rules expected] [[{:spade/* :warning} :off]
                            [{:tier/cleanup :warning} :off]
                            [{:nested-text-element :info} :info]
                            [{:spade/nested-text-element :warning} :warning]]]
    (is (= expected (-> (severity/policy [spade/group] {:rules rules} {} false) :levels :nested-text-element)))))

(deftest shared-file-reports-only-cljs-selector
  (let [{:keys [results]} (temp-project/run-group spade/group
                                                  {"styles.cljc" "(ns styles)
                                                                  (defclass title [] #?(:clj [:p {}] :cljs [:span {}]))"})]
    (is (= [["span"]] (->> results :nested-text-element (mapv :elements))))))

(deftest supports-block-keeps-its-path
  (is (= ["at-supports {:display \"grid\"}"]
         (->> "(defclass body [] (at-supports {:display \"grid\"} [:p {}]))" text-findings (mapv :block)))))

(deftest repeated-element-is-listed-once
  (is (= [["p"]]
         (->> "(defclass body [] [:p \"p.note\" {}])" text-findings (mapv :elements)))))

(deftest nested-at-rule-keeps-only-its-query-in-path
  (is (= [":td at-media {:print true}"]
         (->> "(defclass body [] [:td (at-media {:print true} [:span {}])])" text-findings (mapv :block)))))

(deftest at-rule-body-map-stays-out-of-path
  (is (= ["at-media narrow"]
         (->> "(defclass body [] (at-media narrow {:padding 0} [:p {}]))" text-findings (mapv :block)))))

(deftest at-rule-query-ignores-layout-and-comments
  (is (= ["at-media {:max-width \"600px\" :min-width \"100px\"}"]
         (->> "(defclass body []
                 (at-media {:max-width \"600px\"
                            ;; wide enough
                            :min-width \"100px\"}
                   [:p {}]))"
              text-findings
              (mapv :block)))))

(deftest let-binding-vector-is-left-alone
  (is (empty? (text-findings "(defclass body [] (let [tag :span base {:x 1}] base))"))))

(deftest for-let-binding-vector-is-left-alone
  (is (empty? (text-findings "(defclass body [] (for [x xs :let [tag \"p\" m {:a 1}]] m))"))))

(deftest vector-inside-let-body-reports-element
  (is (= [["p"]]
         (->> "(defclass body [] (let [m {:x 1}] [:p m {}]))" text-findings (mapv :elements)))))

(deftest function-literal-in-query-keeps-its-source
  (is (= ["at-media {:a #(inc %)}"]
         (->> "(defclass body [] (at-media {:a #(inc %)} [:span {}]))" text-findings (mapv :block)))))

(deftest reader-conditional-in-query-drops-layout-and-comments
  (is (= ["at-media {:max-width #?(:cljs \"600px\" :clj \"1px\")}"]
         (->> "(defclass body []
                 (at-media {:max-width #?(:cljs
                                          ;; narrow
                                          \"600px\" :clj \"1px\")}
                   [:p {}]))"
              text-findings
              (mapv :block)))))

(deftest namespaced-keys-in-query-keep-their-spelling
  (is (= ["at-media {::wide true :screen/b 2}"]
         (->> "(defclass body [] (at-media {::wide true :screen/b 2} [:p {}]))" text-findings (mapv :block)))))

(deftest binding-vector-with-metadata-is-left-alone
  (is (empty? (text-findings "(defclass body [] (let ^:foo [tag :p m {:a 1}] m))"))))
