(ns cljs-patrol.groups.reagent-test
  (:require
   [cljs-patrol.baseline :as baseline]
   [cljs-patrol.group :as group]
   [cljs-patrol.groups.reagent :as reagent]
   [cljs-patrol.parser :as parser]
   [cljs-patrol.temp-project :as temp-project]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [rewrite-clj.zip :as z]))

(def ^:private library-aliases {:aliases {"rf" "re-frame.core"
                                          "r" "reagent.core"
                                          "rum" "rum.core"
                                          "s" "schema.core"}
                                :refers {"dispatch" "re-frame.core"}})

(def ^:private defclass-sole {:kw :webapp.styles/sole-style
                              :type :defclass
                              :file "styles.cljs"
                              :row 9})
(def ^:private class-only-usage {:kw :webapp.styles/sole-style
                                 :type :style-call
                                 :file "views.cljs"
                                 :row 14
                                 :context :class-only-map})

(deftest analyze-test
  (testing "flags defclass used only in class-only-map"
    (let [result (group/analyze reagent/group
                                {:declarations [defclass-sole]
                                 :usages [class-only-usage]})]
      (is (= 1 (count (:defclass-as-sole-attr result))))
      (is (= :webapp.styles/sole-style (-> result :defclass-as-sole-attr first :kw)))))

  (testing "not flagged when any usage is not class-only-map"
    (let [mixed-usage {:kw :webapp.styles/sole-style
                       :type :style-call
                       :file "v.cljs"
                       :row 20
                       :context nil}
          result (group/analyze reagent/group
                                {:declarations [defclass-sole]
                                 :usages [class-only-usage mixed-usage]})]
      (is (empty? (:defclass-as-sole-attr result)))))

  (testing "not flagged when defclass has no usages"
    (let [result (group/analyze reagent/group
                                {:declarations [defclass-sole]
                                 :usages []})]
      (is (empty? (:defclass-as-sole-attr result)))))

  (testing "surfaces redundant-into-hiccup findings from declarations"
    (let [into-finding {:kw :ul
                        :type :redundant-into-hiccup
                        :form "(into [:ul] (for [x xs] [:li x]))"
                        :file "views.cljs"
                        :row 12
                        :col 3}
          result (group/analyze reagent/group
                                {:declarations [into-finding]
                                 :usages []})]
      (is (= [into-finding] (:redundant-into-hiccup result))))))

(deftest failed?-test
  (is (not (group/failed? reagent/group {:defclass-as-sole-attr [defclass-sole]}))
      "cleanup rule alone does not fail")
  (is (group/failed? reagent/group {:discarded-hiccup [{:type :discarded-hiccup}]})
      "discarded hiccup fails"))

(deftest summary-lines-test
  (let [lines (group/summary-lines reagent/group
                                   {:defclass-as-sole-attr [defclass-sole]
                                    :redundant-into-hiccup []
                                    :empty-fragment-props []
                                    :redundant-fragment []
                                    :inline-component []
                                    :discarded-hiccup []
                                    :remounting-branch []
                                    :defattrs-in-class [{:kw :app.views/row-attrs}]})]
    (is (= 13 (count lines)))
    (is (= [["defclass as sole attr:" 1]
            ["defclass in props slot:" 0]
            ["defattrs in class:" 1]
            ["Redundant into-hiccup:" 0]]
           (take 4 lines)))
    (is (= [["Empty fragment props:" 0]
            ["Redundant fragment:" 0]
            ["Inline component:" 0]
            ["Discarded hiccup:" 0]
            ["Remounting branch:" 0]
            ["Controlled input dispatch:" 0]
            ["Inline handler logic:" 0]
            ["Effect returns undefined:" 0]
            ["f> shorthand:" 0]]
           (take-last 9 lines)))))

(defn- vector-findings
  "Walk `lines` the way the parser walks a file, and return the forms `rule` reports."
  [rule lines]
  (let [{:keys [handle-vector]} (group/parse-handlers reagent/group)
        declarations (loop [loc (z/of-string (str/join "\n" lines))
                            found []]
                       (if (z/end? loc)
                         found
                         (recur (z/next loc)
                                (if (= :vector (z/tag loc))
                                  (into found (:decls (handle-vector loc library-aliases "views.cljs")))
                                  found))))]
    (->> (group/analyze reagent/group {:declarations declarations
                                       :usages []})
         rule
         (mapv :form))))

(defn- empty-fragment-props [lines] (vector-findings :empty-fragment-props lines))

(defn- f-shorthands [lines] (vector-findings :f-shorthand lines))

(deftest f-shorthand-reports-component-vector
  (is (= ["[:f> switch-inner props]"] (f-shorthands ["(defn switch [props] [:f> switch-inner props])"]))))

(deftest f-shorthand-reports-nested-vector
  (is (= ["[:f> refresher {:run run}]"] (f-shorthands ["(defn page [run] [:div [:f> refresher {:run run}]])"]))))

(deftest f-shorthand-reports-anonymous-component
  (is (= ["[:f> (fn [] [:p])]"] (f-shorthands ["(defn page [] [:f> (fn [] [:p])])"]))))

(deftest f-shorthand-leaves-quoted-vector-alone
  (is (= [] (f-shorthands ["(def example '[:f> switch-inner {}])"]))))

(deftest f-shorthand-leaves-discarded-vector-alone
  (is (= [] (f-shorthands ["(defn page [] [:div #_[:f> switch-inner {}]])"]))))

(deftest f-shorthand-leaves-other-keyword-alone
  (is (= [] (f-shorthands ["(defn page [] [:> Tooltip {}] [:f switch])"]))))

(deftest f-shorthand-leaves-clj-branch-alone
  (is (= [] (f-shorthands ["(defn page [] #?(:clj [:f> switch-inner {}] :cljs [switch {}]))"]))))

(deftest f-shorthand-reports-cljs-branch
  (is (= ["[:f> switch-inner {}]"] (f-shorthands ["(defn page [] #?(:clj [switch {}] :cljs [:f> switch-inner {}]))"]))))

(deftest f-shorthand-leaves-comment-form-alone
  (is (= [] (f-shorthands ["(comment [:f> switch-inner {}])"]))))

(deftest f-shorthand-leaves-dispatched-event-alone
  (is (= [] (f-shorthands ["(ns demo.views (:require [re-frame.core :as rf]))" "(defn save [] (rf/dispatch [:f> 1]))"]))))

(deftest f-shorthand-leaves-subscription-alone
  (is (= [] (f-shorthands ["(ns demo.views (:require [re-frame.core :as rf]))" "(defn view [] @(rf/subscribe [:f> :x]))"]))))

(deftest f-shorthand-leaves-keyword-pair-alone
  (is (= [] (f-shorthands ["(def path [:f> :id])" "(defn view [] (get-in db [:f> :id]))"]))))

(deftest f-shorthand-leaves-case-constant-alone
  (is (= [] (f-shorthands ["(defn pick [x] (case x [:f> 1] :a :b))"]))))

(deftest f-shorthand-reports-case-branch
  (is (= ["[:f> panel {}]"] (f-shorthands ["(defn view [x] (case x :a [:f> panel {}] [:p]))"]))))

(deftest f-shorthand-reports-snippet-of-long-vector
  (let [[form] (f-shorthands [(str "(defn page [] [:f> (fn [] [:p \"" (apply str (repeat 200 "x")) "\"])])")])]
    (is (< (count form) 200))))

(deftest f-shorthand-reads-cljs-branch-of-cljc-file
  (let [{:keys [results]} (temp-project/run-group reagent/group
                                                  {"views.cljc" (str "(ns demo.views)\n"
                                                                     "(defn page [] #?(:clj [switch {}] :cljs [:f> switch-inner {}]))\n"
                                                                     "(defn other [] #?(:clj [:f> switch-inner {}] :cljs [switch {}]))\n")})]
    (is (= [2] (->> results :f-shorthand (mapv :row))))))

(deftest f-shorthand-leaves-grouped-case-constant-alone
  (is (= [] (f-shorthands ["(defn pick [x] (case x ([:f> a] [:f> b]) [:div] [:p]))"]))))

(deftest f-shorthand-reports-case-default
  (is (= ["[:f> panel {}]"] (f-shorthands ["(defn view [x] (case x :a [:p] [:f> panel {}]))"]))))

(deftest f-shorthand-leaves-condp-test-alone
  (is (= [] (f-shorthands ["(defn pick [x] (condp = x [:f> 1] :a :b))"]))))

(deftest f-shorthand-reports-condp-branches
  (is (= ["[:f> one {}]" "[:f> other {}]"]
         (f-shorthands ["(defn view [x] (condp = x :a [:f> one {}] [:f> other {}]))"]))))

(deftest f-shorthand-reports-condp-arrow-result
  (is (= ["[:f> panel v]"] (f-shorthands ["(defn view [x] (condp get x #{:a} :>> (fn [v] [:f> panel v]) [:p]))"]))))

(deftest f-shorthand-leaves-condp-test-after-arrow-clause-alone
  (is (= [] (f-shorthands ["(defn pick [x] (condp get x #{:a} :>> handle [:f> 1] [:p] [:div]))"]))))

(deftest f-shorthand-leaves-vector-in-condp-tested-call-alone
  (is (= [] (f-shorthands ["(defn pick [x] (condp = (wrap [:f> a]) x :a :b))"]))))

(deftest f-shorthand-is-opt-in
  (is (= :off (:f-shorthand (group/default-levels reagent/group)))))

(defn- redundant-fragments
  "Return the forms the rule reports for `lines`, each written as the body of a function."
  [lines]
  (vector-findings :redundant-fragment (map #(str "(defn view [] " % ")") lines)))

(deftest fragment-with-vector-first-child-is-flagged
  (is (= ["[:<> {} [edit-controls {:editing? false}] [accept-button]]"
          "[:<> {} [] [row]]"
          "[:<> #_old {} [row]]"]
         (empty-fragment-props ["[:<> {}\n [edit-controls {:editing? false}]\n [accept-button]]"
                                "[:<> {} [] [row]]"
                                "[:<> #_old {} [row]]"]))
      "vector first child keeps later children in place"))

(deftest fragment-with-string-first-child-is-flagged
  (is (= ["[:<> {} \"Saved\"]"
          "[:<> {} \"\" [row]]"
          "[:<> {} \"Line one Line two\" [row]]"]
         (empty-fragment-props ["[:<> {} \"Saved\"]"
                                "[:<> {} \"\" [row]]"
                                "[:<> {} \"Line one\nLine two\" [row]]"]))
      "string first child cannot become nil"))

(deftest fragment-with-invalid-string-escape-returns-findings
  (let [{:keys [results errors]}
        (temp-project/run-group reagent/group {"views.cljs" "[:<> {} \"\\q\"]"})]
    (is (not (re-find #"(?i)warn|error" errors))
        "string contents are not decoded during analysis")
    (is (= ["[:<> {} \"\\q\"]"] (->> results :empty-fragment-props (mapv :form)))
        "invalid string escape still produces a fragment props finding")))

(deftest fragment-with-number-first-child-is-flagged
  (let [forms ["[:<> {} 0 [row]]"
               "[:<> {} -1 [row]]"
               "[:<> {} 1.5 [row]]"]]
    (is (= forms (empty-fragment-props forms))
        "number first child cannot become nil")))

(deftest fragment-with-keyword-first-child-is-flagged
  (let [forms ["[:<> {} :saved [row]]"
               "[:<> {} ::saved [row]]"
               "[:<> {} ::status/saved [row]]"]]
    (is (= forms (empty-fragment-props forms))
        "keyword first child cannot become nil")))

(deftest fragment-with-when-first-child-is-left-alone
  (is (empty? (empty-fragment-props ["[:<> {} (when unsaved? [:span \"Unsaved\"])]"
                                     "[:<> {} (when cancel? [cancel-button]) [accept-button]]"]))
      "when may return nil and shift later children without the map"))

(deftest fragment-with-if-first-child-is-left-alone
  (is (empty? (empty-fragment-props ["[:<> {} (if busy? [notice]) [row]]"
                                     "[:<> {} (if busy? [notice] nil) [row]]"
                                     "[:<> {} (if busy? [notice] [badge]) [row]]"]))
      "conditional first child is outside the literal allowlist"))

(deftest fragment-with-symbol-first-child-is-left-alone
  (is (empty? (empty-fragment-props ["[:<> {} busy-reason [spinner]]"]))
      "symbol may be nil and the map keeps the spinner in place"))

(deftest fragment-with-call-first-child-is-left-alone
  (is (empty? (empty-fragment-props ["[:<> {} (render-children items) [row]]"
                                     "[:<> {} (for [x xs] ^{:key x} [row x])]"]))
      "call result is outside the literal allowlist"))

(deftest fragment-with-deref-first-child-is-left-alone
  (is (empty? (empty-fragment-props ["[:<> {} @notice [row]]"
                                     "[:<> {} (deref notice) [row]]"]))
      "dereferenced value may be nil"))

(deftest fragment-with-reader-conditional-first-child-is-left-alone
  (is (empty? (empty-fragment-props ["[:<> {} #?(:cljs [notice]) [row]]"
                                     "[:<> {} #?@(:cljs [[notice]]) [row]]"]))
      "reader conditional is not unwrapped to reach a literal"))

(deftest fragment-with-reader-conditional-first-child-in-cljc-is-flagged
  (let [{:keys [results errors]}
        (temp-project/run-group reagent/group
                                {"views.cljc" "(defn view [] [:<> {} #?(:cljs [notice]) [row]])"})]
    (is (not (re-find #"(?i)warn|error" errors))
        "reader conditional projects without warnings")
    (is (= ["[:<> {} [notice] [row]]"] (->> results :empty-fragment-props (mapv :form)))
        "cljs branch gives a vector first child after projection")))

(deftest fragment-with-discard-first-child-is-left-alone
  (is (empty? (empty-fragment-props ["[:<> {} #_old [row]]"
                                     "[:<> {} #_[notice]]"]))
      "discard is not skipped to reach a later literal"))

(deftest fragment-with-comment-first-child-is-left-alone
  (is (empty? (empty-fragment-props ["[:<> {} ; optional notice\n [row]]"
                                     "[:<> {} (comment [notice]) [row]]"]))
      "comment is not skipped to reach a later literal"))

(deftest fragment-with-metadata-first-child-is-left-alone
  (is (empty? (empty-fragment-props ["[:<> {} ^{:key :notice} [notice] [row]]"
                                     "[:<> {} ^:notice [notice] [row]]"]))
      "metadata is not unwrapped to reach a literal"))

(deftest fragment-without-first-child-is-left-alone
  (is (empty? (empty-fragment-props ["[:<> {}]"]))
      "missing first child gives no safe removal hint"))

(deftest fragment-with-nil-first-child-is-left-alone
  (is (empty? (empty-fragment-props ["[:<> {} nil [row]]"]))
      "nil first child occupies a position only while the map stays"))

(deftest fragment-with-map-first-child-is-left-alone
  (is (empty? (empty-fragment-props ["[:<> {} {:title \"Saved\"} [row]]"
                                     "[:<> {} {} [row]]"]))
      "map first child would become props after removal"))

(deftest fragment-with-boolean-first-child-is-left-alone
  (is (empty? (empty-fragment-props ["[:<> {} true [row]]"
                                     "[:<> {} false [row]]"]))
      "boolean is outside the literal allowlist"))

(deftest fragment-with-character-first-child-is-left-alone
  (is (empty? (empty-fragment-props ["[:<> {} \\a [row]]"]))
      "character is outside the literal allowlist"))

(deftest fragment-with-set-first-child-is-left-alone
  (is (empty? (empty-fragment-props ["[:<> {} #{:saved} [row]]"]))
      "set is outside the literal allowlist"))

(deftest fragment-with-quoted-first-child-is-left-alone
  (is (empty? (empty-fragment-props ["[:<> {} '[notice] [row]]"]))
      "quoted first child is outside the literal allowlist"))

(deftest fragment-props-keep-progress-bar-in-place
  (is (empty? (empty-fragment-props ["(defn transfer-status [stage-note]\n  [:<> {}\n   stage-note\n   [progress-bar]])"]))
      "progress bar keeps its position when stage-note switches between nil and a value"))

(deftest fragment-with-real-or-no-props-is-left-alone
  (is (empty? (empty-fragment-props ["[:<> {:key id} [row item]]"
                                     "[:<> {:title \"Saved\"} [row]]"
                                     "[:<> [row item]]"
                                     "[:<> nil [row]]"
                                     "[:<> ^:x {} [row]]"
                                     "[:div {} [row]]"
                                     "[:> Fragment {} [row]]"]))))

(deftest component-call-with-empty-map-is-left-alone
  (is (empty? (empty-fragment-props ["[my-panel {} [row]]"
                                     "[my-panel {} (when open? [notice]) [row]]"
                                     "[ui/panel {} \"Saved\"]"]))
      "empty map is an argument the component receives"))

(deftest unrendered-fragment-is-left-alone
  (is (empty? (empty-fragment-props ["'[:<> {} [row]]"
                                     "#_[:<> {} [row]]"
                                     "(defclass panel [] [:<> {} [row]])"
                                     "(def schema [:map [:<> {} :int]])"
                                     "(ns app.views (:require [:<> {} [row]]))"]))))

(deftest empty-fragment-props-finding-names-the-fragment-and-where-it-is
  (let [{:keys [handle-vector]} (group/parse-handlers reagent/group)
        loc (-> (z/of-string "(defn f []\n  [:<> {} [row]])") z/down z/rightmost)]
    (is (= {:kw :<>
            :type :empty-fragment-props
            :form "[:<> {} [row]]"
            :file "views.cljs"
            :row 2
            :col 3}
           (first (:decls (handle-vector loc {} "views.cljs")))))))

(deftest empty-fragment-props-baseline-identity-stays-the-same
  (let [{:keys [handle-vector]} (group/parse-handlers reagent/group)
        loc (-> (z/of-string "(defn view []\n  [:<> {}\n   [row]])") z/down z/rightmost)
        finding (first (:decls (handle-vector loc {} "views.cljs")))]
    (is (= {:rule :empty-fragment-props
            :tag :<>
            :file "views.cljs"
            :form "[:<> {} [row]]"}
           (baseline/issue->identity :empty-fragment-props finding))
        "retained finding keeps its tag, file and normalized form identity")))

(deftest unsafe-fragment-props-finding-leaves-baseline-as-fixed
  (let [{:keys [handle-vector]} (group/parse-handlers reagent/group)
        loc (z/of-string "[:<> {} stage-note [progress-bar]]")
        old-identity {:rule :empty-fragment-props
                      :tag :<>
                      :file "views.cljs"
                      :form "[:<> {} stage-note [progress-bar]]"}
        findings (:decls (handle-vector loc {} "views.cljs"))
        found (->> findings
                   (map #(baseline/issue->identity :empty-fragment-props %))
                   set)]
    (is (= {:new #{}
            :present #{}
            :fixed #{old-identity}}
           (baseline/diff-baseline #{old-identity} found))
        "unsafe hint drops out as fixed without changing its source")))

(deftest fragment-around-single-element-is-flagged
  (is (= ["[:<> [:section.company-preferences [:h2 \"Links\"]]]"
          "[:<> [patent-documents-panel {:aria-label label}]]"
          "[:<> [ui/panel]]"
          "[:<> [row] #_[old-row]]"
          "[:<> [:<> [row] [cell]]]"]
         (redundant-fragments ["[:<>\n [:section.company-preferences\n  [:h2 \"Links\"]]]"
                               "[:<> [patent-documents-panel {:aria-label label}]]"
                               "[:<> [ui/panel]]"
                               "[:<> [row] #_[old-row]]"
                               "[:<> [:<> [row] [cell]]]"]))))

(deftest fragment-that-is-not-redundant-is-left-alone
  (is (empty? (redundant-fragments ["[:<> [row] [cell]]"
                                    "[:<> (for [x xs] ^{:key x} [row x])]"
                                    "[:<> (when ready? [row])]"
                                    "[:<> children]"
                                    "[:<> \"Saved\"]"
                                    "[:<>]"
                                    "[:<> ^{:key 1} [row]]"
                                    "[:<> [:path :to :key]]"
                                    "[:<> [1 2]]"
                                    "[:<> #?(:cljs [row])]"
                                    "[:div [row]]"]))
      "a child that may be a map or no element, more than one child, or data"))

(deftest fragment-carrying-a-key-is-left-alone
  (is (empty? (redundant-fragments ["[:<> {:key id} [row]]"
                                    "(for [x xs] ^{:key x} [:<> [row x]])"
                                    "(map #(with-meta [:<> [row %]] {:key %}) xs)"
                                    "(with-meta [:<> [row]] {:key 1})"]))))

(deftest fragment-where-its-value-renders-is-flagged
  (is (= ["[:<> [panel {:mode :search}]]"
          "[:<> [row]]"
          "[:<> [row]]"
          "[:<> [row x]]"
          "[:<> [row %]]"
          "[:<> [row]]"
          "[:<> [row]]"
          "[:<> [:span title]]"
          "[:<> [row]]"
          "[:<> [row]]"
          "[:<> [row]]"
          "[:<> [row]]"]
         (redundant-fragments ["(cond searching? [:<> [panel {:mode :search}]] :else [panel {:mode :empty}])"
                               "(defn view [] [:<> [row]])"
                               "(defn view [] (let [n 1] [:<> [row]] #_old))"
                               "(for [x xs] [:<> [row x]])"
                               "(map (fn [%] [:<> [row %]]) xs)"
                               "(defmethod view :a [_] [:<> [row]])"
                               "(when ready? [:<> [row]])"
                               "[card {:title [:<> [:span title]]}]"
                               "[:div [header] [:<> [row]]]"
                               "(fn [] [:<> [row]] #_old)"
                               "(let [n 1] (cond a [:<> [row]] :else [cell]))"
                               "(r/with-let [n 1] (if a [:<> [row]] [cell]))"]))
      "a branch that yields the child bare remounts it today, which an explicit key should say"))

(deftest fragment-handed-to-a-call-is-left-alone
  (is (empty? (redundant-fragments ["(into [:<> [header]] (for [x xs] ^{:key x} [row x]))"
                                    "(conj [:<> [header]] [footer])"
                                    "(-> [:<> [header]] (conj [footer]))"
                                    "(is (= [:<> [:div \"x\"]] (view)))"
                                    "(defn view [] [:<> [row]] (log))"
                                    "(defn view ([] [:<> [row]]))"
                                    "#{[:<> [row]]}"
                                    "(into (when c [:<> [a]]) rows)"
                                    "(into [:div] (if x [:<> [a]] [[b]]))"
                                    "(with-meta (when c [:<> [a]]) {:key k})"
                                    "(r/as-element (if c [:<> [a]] [b]))"
                                    "(let [content [:<> [panel]]] [:div content])"
                                    "(for [x xs :let [y [:<> [a]]]] y)"
                                    "(rf/dispatch [:open-modal [:<> [modal-body]]])"
                                    "[[:<> [a]] [:<> [b]]]"
                                    "(is (= [:div [:<> [:span \"x\"]]] (view)))"
                                    "{[:<> [x]] 1}"
                                    "(foo {:content [:<> [x]]})"
                                    "(into [:div] (for [x xs] [:<> [row x]]))"
                                    "[:path :to [:<> [row]]]"
                                    "(if (let [x [:<> [row]]] x) [a] [b])"
                                    "(when [:<> [row]] [a])"]))
      "data the call may change, or no value the form returns"))

(deftest fragment-under-rum-defc-is-flagged
  (is (= ["[:<> [row]]"]
         (vector-findings :redundant-fragment ["(rum/defc view [] [:<> [row]])"]))
      "reads rum defc as function body"))

(deftest fragment-under-look-alike-heads-is-left-alone
  (is (empty? (vector-findings :redundant-fragment ["(x/defn view [] [:<> [row]])"
                                                    "(defn view [] (x/when c [:<> [row]]))"
                                                    "(defn view [] (x/if c [:<> [row]] [cell]))"
                                                    "(defn view [] (x/for [x xs] [:<> [row x]]))"
                                                    "(let [defn f] (defn view [] [:<> [row]]))"]))
      "skips heads resolving outside core, reagent and rum"))

(deftest unrendered-redundant-fragment-is-left-alone
  (is (empty? (redundant-fragments ["'[:<> [row]]"
                                    "#_[:<> [row]]"
                                    "(defclass panel [] [:<> [:div]])"
                                    "(ns app.views (:require [:<> [row]]))"]))))

(defn- list-findings
  "Walk `lines` the way the parser walks a file, and return `field` of each finding `rule` gives."
  [rule field ns-info lines]
  (let [handle-lists (:handle-list (group/parse-handlers reagent/group))
        declarations (loop [loc (z/of-string (str/join "\n" lines))
                            found []]
                       (if (z/end? loc)
                         found
                         (recur (z/next loc)
                                (if (#{:list :fn} (z/tag loc))
                                  (->> handle-lists
                                       (mapcat #(:decls (% loc ns-info "views.cljs")))
                                       (into found))
                                  found))))]
    (->> (group/analyze reagent/group {:declarations declarations
                                       :usages []})
         rule
         (mapv field))))

(defn- inline-components [lines] (list-findings :inline-component :hint library-aliases lines))

(defn- discarded-hiccup
  ([lines] (discarded-hiccup {} lines))
  ([ns-info lines] (list-findings :discarded-hiccup :form (merge library-aliases ns-info) lines)))

(deftest let-binding-holding-several-handler-elements-is-flagged
  (is (= ["actions holds 2 elements with event handlers. Make it a component of its own."
          "content holds 3 elements with event handlers. Make it a component of its own."
          "panel holds 2 elements with event handlers. Make it a component of its own."
          "box holds 2 elements with event handlers. Make it a component of its own."
          "controls holds 2 elements with event handlers. Make it a component of its own."
          "row holds 2 elements with event handlers. Make it a component of its own."
          "listed holds 2 elements with event handlers. Make it a component of its own."
          "mapped holds 2 elements with event handlers. Make it a component of its own."
          "kept holds 2 elements with event handlers. Make it a component of its own."
          "maybe holds 2 elements with event handlers. Make it a component of its own."
          "keyed holds 2 elements with event handlers. Make it a component of its own."
          "keyed-row holds 2 elements with event handlers. Make it a component of its own."
          "trailing holds 2 elements with event handlers. Make it a component of its own."]
         (inline-components [(str "(let [actions [:div [button {:on-click save} \"Save\"]"
                                  " [button {:on-click cancel} \"Cancel\"]]] actions)")
                             "(let [content [:<> [a {:on-change f}] [b {:on-change g}] [c {:on-select h}]]] content)"
                             (str "(let [panel [:div [:section [button {:on-click a} \"A\"]]"
                                  " [:footer [:div [:input {:on-change b}]]]]] panel)")
                             "(let [box [:div {:on-click a} [button {:on-click b} \"B\"]]] box)"
                             "(r/with-let [controls [:div [b {:on-click a}] [b {:on-click c}]]] controls)"
                             "(let [row [:div [b {:on-click a}] (when ok? [b {:on-click c}])]] row)"
                             "(let [listed [:div [b {:on-click a}] (for [x xs] [b {:on-click c}])]] listed)"
                             "(let [mapped [:div [b {:on-click a}] (map (fn [x] (prn x) [b {:on-click c}]) xs)]] mapped)"
                             "(let [#_old kept [:div [b {:on-click f}] [b {:on-click g}]]] kept)"
                             "(let [maybe (when ok? [:div [b {:on-click f}] [b {:on-click g}]])] maybe)"
                             "(let [keyed [:ul [b {:on-click a}] (for [i is] ^{:key i} [b {:on-click f}])]] keyed)"
                             "(let [keyed-row ^{:key k} [:div [b {:on-click f}] [b {:on-click g}]]] keyed-row)"
                             "(let [trailing [:div [b {:on-click h}] (for [i is] [b {:on-click f}] #_[b])]] trailing)"]))))

(deftest let-like-look-alikes-are-left-alone
  (is (empty? (inline-components ["(x/let [a [:div [b {:on-click f}] [b {:on-click g}]]] a)"
                                  "(x/with-let [a [:div [b {:on-click f}] [b {:on-click g}]]] a)"
                                  "(let [a [:div [b {:on-click f}] (x/for [i is] [b {:on-click g}])]] a)"
                                  "(let [a (x/when c [:div [b {:on-click f}] [b {:on-click g}]])] a)"]))
      "skips bindings and loops of heads resolving outside core and reagent"))

(deftest let-binding-without-several-handler-elements-is-left-alone
  (is (empty? (inline-components ["(let [launcher [button {:on-click run} \"Run\"]] (if busy? [tooltip launcher] launcher))"
                                  "(let [title [:h2 {:class (heading)} label]] title)"
                                  "(let [cards [:ul (for [item items] [card {:on-open f}])]] cards)"
                                  "(let [hover [:div {:on-mouse-enter a :on-mouse-leave b}]] hover)"
                                  "(let [save [button {:on-click #(dispatch [::open {:on-confirm f}])} \"Save\"]] save)"
                                  "(let [event [::open {:on-success f} [b {:on-click g}]]] event)"
                                  "(let [{:keys [a]} [:div [b {:on-click f}] [b {:on-click g}]]] a)"
                                  "(let [x (render [b {:on-click f}] [b {:on-click g}])] x)"
                                  "(let [x [:div :data [b {:on-click f}] [b {:on-click g}]]] x)"
                                  "(let [x [:div [toggle {:on-label \"On\"}] [toggle {:on-label \"Yes\"}]]] x)"
                                  "(let [x [:div [b {:foo/on-thing f}] [b {:foo/on-other g}]]] x)"
                                  "(let [x [:div [b {:render f}] [b {:handler g}]]] x)"
                                  "(let [x [:div [b {:on-label \"Line\nOne\"}] [b {:on-label \"Line\nTwo\"}]]] x)"
                                  "(let [x [:div (if a [b {:on-click f}] [b {:on-click g}])]] x)"
                                  "(let [x [:div (helper [b {:on-click f}]) [b {:on-click g}]]] x)"
                                  "(let [x [:div #_[b {:on-click f}] [b {:on-click g}]]] x)"
                                  "(when-let [x [:div [b {:on-click f}] [b {:on-click g}]]] x)"
                                  "(binding [x [:div [b {:on-click f}] [b {:on-click g}]]] x)"
                                  "'(let [x [:div [b {:on-click f}] [b {:on-click g}]]] x)"
                                  "#_(let [x [:div [b {:on-click f}] [b {:on-click g}]]] x)"
                                  "(defclass panel [] (let [x [:div [b {:on-click f}] [b {:on-click g}]]] x))"]))
      "one handler element, one per loop or branch, a handler body, data, a destructuring name, or no let"))

(deftest hiccup-before-last-body-form-is-flagged
  (is (= ["[:div \"Shown?\"]"
          "[:p \"Hidden\"]"
          "[:h1 title]"
          "[header]"
          "[nav]"
          "[:a]"
          "[:li x]"
          "[toolbar]"
          "[:dt k]"
          "[ui/panel]"
          "[:<> [row] [cell]]"
          "^{:key 1} [row]"
          "[:a]"
          "[:b]"
          "[:p a]"
          "[:p]"
          "[:p]"
          "[:p]"
          "[:p]"
          "[:p]"
          "[:p]"
          "[:p]"
          "[:p]"
          "[:em]"]
         (discarded-hiccup ["(when open? [:div \"Shown?\"] [:div \"Shown!\"])"
                            "(when-not open? [:p \"Hidden\"] [:p \"Shown\"])"
                            "(defn view \"Doc.\" [title] [:h1 title] [:p title])"
                            "(defn view [] [header] [body])"
                            "(defn- view [] [nav] [body])"
                            "(defn view ([] [:a] [:b]) ([x] [:c x]))"
                            "(fn [x] [:li x] [:li x])"
                            "(rum/defc bar [] [toolbar] [content])"
                            "(defmethod row [:term :def] [[k v]] [:dt k] [:dd v])"
                            "(let [a 1] [ui/panel] [ui/footer])"
                            "(do [:<> [row] [cell]] [footer])"
                            "(when x ^{:key 1} [row] [row])"
                            "(do [:a] [:b] [:c])"
                            "(r/with-let [a 1] [:p a] [:span a] (finally (stop)))"
                            "(when-let [a b] [:p] [:span])"
                            "(when-some [a b] [:p] [:span])"
                            "(when-first [a b] [:p] [:span])"
                            "(letfn [(f [] 1)] [:p] [:span])"
                            "(loop [a 1] [:p] [:span])"
                            "(binding [*a* 1] [:p] [:span])"
                            "(with-redefs [a 1] [:p] [:span])"
                            "(when #_skipped x [:p] [:span])"
                            "(defn view [x] (when x [:em] [:strong]))"]))))

(deftest hiccup-that-is-returned-or-not-in-a-body-is-left-alone
  (is (empty? (discarded-hiccup ["(when x [:div])"
                                 "(when x (prn x) [:div])"
                                 "(when [:a] [:b])"
                                 "(let [a [:div] b [:span]] [:p a b])"
                                 "(do [:db :path] [:x])"
                                 "(do [:dispatch x] [:x])"
                                 "(do [1 2] x)"
                                 "(if x [:a] [:b])"
                                 "(cond x [:a] :else [:b])"
                                 "(defn view [x] {:pre [(pos? x)]} [:div x])"
                                 "(defmethod row [:term :def] [[k v]] [:dt k])"
                                 "(defmethod view [:a :b] [item] [:div item])"
                                 "(r/with-let [a 1] [:p a] (finally (stop)))"
                                 "(when x [:a] #_[:b])"
                                 "(when x #_[:a] [:b])"
                                 "(when #_skipped [:a] [:b])"
                                 "(defn view [] [:a] #_[:b])"
                                 "(defn view ([] [:a]) {:doc [:p] :added \"1.0\"})"
                                 "(fn* [x] [:li x] [:li x])"
                                 "(other [:a] [:b])"
                                 "(s/defn names :- [s/Str] [users] (map :name users))"
                                 "(s/fn :- [s/Int] [xs] (map inc xs))"
                                 "(s/defmethod render :k :- [s/Str] [x] (str x))"]))))

(defn- file-discarded-hiccup
  "Analyze `source` as the only file of a project, and return the forms discarded-hiccup flags."
  [source]
  (->> (temp-project/run-group reagent/group {"core.cljs" source}) :results :discarded-hiccup (mapv :form)))

(defn- redundant-intos [lines] (list-findings :redundant-into-hiccup :form library-aliases lines))

(deftest into-from-keyed-core-mapping-is-flagged
  (is (= ["(into [:ul] (for [i is] ^{:key i} [:li i]))"
          "(into [:ul] (map (fn [i] (with-meta [:li i] {:key i})) is))"
          "(into [:ul] (keep-indexed (fn [n i] ^{:key n} [:li i]) is))"]
         (redundant-intos ["(into [:ul] (for [i is] ^{:key i} [:li i]))"
                           "(into [:ul] (map (fn [i] (with-meta [:li i] {:key i})) is))"
                           "(into [:ul] (keep-indexed (fn [n i] ^{:key n} [:li i]) is))"]))
      "reads core into, for, map, keep-indexed, fn and with-meta"))

(deftest into-inside-non-hiccup-forms-is-left-alone
  (is (empty? (redundant-intos ["'(into [:ul] (for [i is] ^{:key i} [:li i]))"
                                "(defclass c [] (into [:ul] (for [i is] ^{:key i} [:li i])))"
                                "(ns a (:require (into [:ul] (for [i is] ^{:key i} [:li i]))))"]))
      "skips quoted, style-declaration and ns forms"))

(deftest into-through-look-alike-heads-is-left-alone
  (is (empty? (redundant-intos ["(x/into [:ul] (for [i is] ^{:key i} [:li i]))"
                                "(into [:ul] (x/for [i is] ^{:key i} [:li i]))"
                                "(into [:ul] (x/map (fn [i] ^{:key i} [:li i]) is))"
                                "(into [:ul] (map (x/fn [i] ^{:key i} [:li i]) is))"
                                "(into [:ul] (map (fn [i] (x/with-meta [:li i] {:key i})) is))"
                                "(let [into f] (into [:ul] (for [i is] ^{:key i} [:li i])))"
                                "(into [:ul] (for [i is] (x/when i ^{:key i} [:li i])))"
                                "(into [:ul] (for [i is] (if c (x/when c [:li i]) ^{:key i} [:li i])))"
                                "(into [:ul] (for [i is] (cond c (x/if c [:li i] [:li]) :else ^{:key i} [:li i])))"
                                "(into [:ul] (for [i is] (let [when f] (if c (when c [:li i]) ^{:key i} [:li i]))))"]))
      "skips heads resolving outside core"))

(deftest heads-referred-as-macros-are-read
  (is (= ["[:p]"]
         (file-discarded-hiccup "(ns app.core (:require-macros [reagent.core :refer [with-let]]))
(with-let [a 1] [:p] [:span])"))
      "reads head referred through require-macros")
  (is (= ["[:p]"]
         (file-discarded-hiccup "(ns app.core (:require [rum.core :refer-macros [defc]]))
(defc view [] [:p] [:span])"))
      "reads head referred through refer-macros"))

(deftest heads-resolving-outside-core-reagent-and-rum-are-left-alone
  (is (empty? (discarded-hiccup {:refers {"defn" "schema.core"}}
                                ["(defn names :- [s/Str] [people] (map :name people))"]))
      "skips a head referred from another library")
  (is (empty? (discarded-hiccup {:shadowed-core #{"fn"}}
                                ["(fn :- [s/Int] [xs] (map inc xs))"]))
      "skips a head the ns form excludes from core")
  (is (empty? (discarded-hiccup {:shadowed-core :all} ["(when x [:p] [:span])"]))
      "skips every core head when the ns form may shadow any")
  (is (empty? (discarded-hiccup ["(x/defc bar [] [toolbar] [content])"
                                 "(defc bar [] [toolbar] [content])"
                                 "(x/with-let [a 1] [:p] [:span])"
                                 "(x/when a [:p] [:span])"]))
      "skips a head from an unknown library")
  (is (= ["[:p]" "[:em]" "[:b]" "[:i]"]
         (discarded-hiccup {:refers {"with-let" "reagent.core"}
                            :shadowed-core #{"defn"}}
                           ["(when x [:p] [:span])"
                            "(with-let [a 1] [:em] [:strong])"
                            "(clojure.core/when x [:b] [:span])"
                            "(cljs.core/when x [:i] [:span])"]))
      "reads heads resolving to core, Reagent or Rum"))

(deftest data-def-discarded-hiccup-is-left-alone
  (is (empty? (discarded-hiccup ["(def s [:vector {:x (do [:my-a :b] :int)} :int])"
                                 "(def s [:vector {:x (do [:string {:min 1}] :int)} :int])"]))
      "vectors dropped in data def value are data"))

(deftest unrendered-discarded-hiccup-is-left-alone
  (is (empty? (discarded-hiccup ["'(do [:a] [:b])"
                                 "#_(do [:a] [:b])"
                                 "`(do [:a] [:b])"
                                 "(defclass panel [] (do [:a] [:b]))"
                                 "(comment (defn f [] [:div] [:span]))"]))))

(defn- remounting-branches [lines] (list-findings :remounting-branch :hint library-aliases lines))

(defn- wrapped-hint
  ([child wrapper] (wrapped-hint child wrapper (str "Render " wrapper " in both branches, and keep its elements the same when its content is blank.")))
  ([child wrapper fix]
   (str child " renders inside " wrapper " in one branch and bare in the other, so React mounts it again when the"
        " condition flips, and keyboard focus inside it falls to the page. " fix)))

(deftest wrapper-around-focusable-child-in-one-branch-is-flagged
  (is (= [(wrapped-hint "launcher" "blocked-action")
          (wrapped-hint "checkbox" "tooltip")
          (wrapped-hint "[:button \"Go\"]" "tooltip")
          (wrapped-hint "[row {:on-click f}]" ":span")
          (wrapped-hint "[:div [:a {:href h} \"Open\"]]" ":li")
          (wrapped-hint "[:span {:tab-index 0} t]" "tooltip")
          (wrapped-hint "[:div (when y [:button \"Go\"])]" "tooltip")
          (wrapped-hint "b" "tooltip")
          (wrapped-hint "[:select]" "tooltip" "Render the same elements around it, in the same order, in both branches.")
          (wrapped-hint "b" "tooltip")
          (wrapped-hint "b" "tooltip" "Render the same elements around it, in the same order, in both branches.")
          (wrapped-hint "(when y [:input])" ":span")
          (wrapped-hint "[:input]" ":li")
          (wrapped-hint "[:input]" ":li")]
         (remounting-branches
          [(str "(defn a [b r] (let [launcher [button {:on-click go} \"Go\"]]"
                " (if b [blocked-action {:reason r} launcher] launcher)))")
           (str "(defn c [d] (let [checkbox [:input {:type \"checkbox\"}]]"
                " [:div (if d [tooltip {:content \"x\"} checkbox] checkbox)]))")
           "(defn e [d] (if-not d [:button \"Go\"] [tooltip [:button \"Go\"]]))"
           "(defn f [w f] (if-let [y w] [:span {:class y} [row {:on-click f}]] [row {:on-click f}]))"
           "(defn g [w h] (if w [:li [:div [:a {:href h} \"Open\"]]] [:div [:a {:href h} \"Open\"]]))"
           "(defn i [w t] (if-some [_ w] [tooltip [:span {:tab-index 0} t]] [:span {:tab-index 0} t]))"
           "(defn k [x y] (if x [tooltip [:div (when y [:button \"Go\"])]] [:div (when y [:button \"Go\"])]))"
           "(defn l [x y] (let [b (when y [:button \"Go\"])] (if x [tooltip b] b)))"
           "(defn m [x] (if x [tooltip [:b \"Hint\"] [:select]] [:select]))"
           "(defn n [x opts] (let [b [:button \"Go\"]] (if x [tooltip opts b] b)))"
           "(defn o [x icon] (let [b [:button \"Go\"]] (if x [tooltip {:a 1} icon b] b)))"
           "(defn p [x y] (if x [:span (when y [:input])] (when y [:input])))"
           "(defn q [x xs] [:ul (map (fn [i] (if x [:li [:input]] [:input])) xs)])"
           "(defn r [x] (r/create-class {:reagent-render (fn [] (if x [:li [:input]] [:input]))}))"]))))

(deftest remounting-branch-is-keyed-by-wrapped-child
  (is (= ["[row {:on-click f}]"]
         (list-findings :remounting-branch :inner-form library-aliases
                        ["(defn a [w f] (if w [:span [row {:on-click f}]] [row {:on-click f}]))"]))))

(deftest branches-that-keep-focus-are-left-alone
  (is (empty? (remounting-branches
               ["(defn a [b r launcher] (if b [blocked-action {:reason r} launcher] launcher))"
                "(defn c [n] (let [label (str n)] (if n [button {} label] label)))"
                "(defn d [x] (let [t [:b \"t\"]] (if x [:span t] t)))"
                "(defn e [x] (if x [:span \"Saved\"] \"Saved\"))"
                "(defn f [loading? rows] (if loading? [spinner] [table rows]))"
                "(defn g [x a b face] (if x [:button {:class a} face] [:button {:class b} face]))"
                "(defn h [x] [:div (if x [:<> [:input]] [:input])])"
                "(defn i [x] (when x [tooltip [:input]]))"
                "(defn j [x] (if x [:span [:input]] [:div [:input]]))"
                "(defn k [x] (if x (wrap [:input]) [:input]))"
                "(def l (if x [:span [:input]] [:input]))"
                "(defn m [] (let [c [:input]] (if c [:span c])))"
                "(defn n [x f l] (if x [tooltip [:span {:on-click (fn [e] (f e))} l]] [:span {:on-click (fn [e] (f e))} l]))"
                "(defn o [x a c] (if x [:strong [:span (str/join \" \" [a c])]] [:span (str/join \" \" [a c])]))"
                "(defn p [x items] (let [btn [:button \"Go\"]] (for [btn items] (if x [:li btn] btn))))"
                "(defn q [x] (if x [tooltip [:a \"Open\"]] [:a \"Open\"]))"
                "(defn r [x v] (if x [:label [:input {:type \"hidden\" :value v}]] [:input {:type \"hidden\" :value v}]))"
                "(defn s [x f] (if x [:a {:href \"/\"} \"Open\"] [:button {:on-click f} \"Open\"]))"
                "(defn t [x t] (if x [:span [highlight {:text t}]] [highlight {:text t}]))"
                "(defn u [x] (if x [:span [:button {:disabled true} \"Go\"]] [:button {:disabled true} \"Go\"]))"
                "(defn v [x attrs] (if x [tooltip [:button attrs \"Go\"]] [:button attrs \"Go\"]))"
                (str "(defn w [x f] (if x [tooltip [:div {:role \"button\" :on-click f} \"Go\"]]"
                     " [:div {:role \"button\" :on-click f} \"Go\"]))")
                "(defn y [x] (let [b [:button]] (if-let [b (f)] [:span b] b)))"
                "(defn z [x] [:div {:on-click (fn [] (if x [:span [:input]] [:input]))}])"
                "(defn z2 [x xs] (filter (fn [i] (if x [:span [:input]] [:input])) xs))"]))
      (str "child that holds no focus, a parameter, a fragment, unrelated branches, a tag change, one branch, no"
           " rendering, props and call arguments, a name bound again, a component without a handler, a disabled or"
           " hidden control, unreadable props, a role without a tabindex"))
  (is (empty? (remounting-branches ["'(defn a [x] (if x [:span [:input]] [:input]))"
                                    "#_(defn a [x] (if x [:span [:input]] [:input]))"
                                    "(comment (defn a [x] (if x [:span [:input]] [:input])))"
                                    "(defclass panel [] (if x [:span [:input]] [:input]))"]))
      "unrendered code"))

(defn- controlled-inputs [source]
  (let [{:keys [results errors]}
        (temp-project/run-group reagent/group
                                {"views.cljs" (if (str/starts-with? source "(ns ")
                                                source
                                                (str "(ns demo.views (:require [re-frame.core :as events :refer [dispatch]]"
                                                     " [reagent.core :as r] [other.events :as other]))\n" source))})]
    (is (not (re-find #"(?i)warn|error" errors)))
    (:controlled-input-dispatch results)))

(deftest controlled-input-dispatches-are-flagged
  (doseq [form ["[:input {:value text :on-change #(events/dispatch [::text %])}]"
                "[:textarea {:value text :on-change (fn [e] (dispatch [::text e]))}]"
                "[:input.query#q {:value text :on-change (fn changed [e] (events/dispatch [::text e]))}]"
                "[:textarea {:value text :on-change (fn ([e] (events/dispatch [::text e])))}]"
                "[:input {:value text :on-change (fn [e] (events/dispatch [::text e]) (log e))}]"
                "[:input {:value text :on-change (fn ([e] (events/dispatch [::text e])) ([e v] (log e v)))}]"
                "[:input (assoc {} :value text :on-change #(events/dispatch [::text %]))]"
                "[:input (merge {:value text} {:on-change #(events/dispatch [::text %])})]"
                "[:input (assoc-in {:value text} [:on-change] #(events/dispatch [::text %]))]"
                "(let [props {:value text :on-change #(events/dispatch [::text %])}] [:input props])"
                "[:input {:value text :on-change #(do (log %) (when % (events/dispatch [::text %])))}]"
                "[:input {:value text :on-change #(events/dispatch event)}]"
                "[:input {:value text :on-change #(re-frame.core/dispatch [::text %])}]"
                "[:input {:value text :on-change #(let [draft (other/atom text)] (events/dispatch [::text @draft]))}]"
                "(let [draft (other/atom text)] [:input {:value @draft :on-change #(events/dispatch [::text %])}])"
                "(def draft (r/atom text))\n[:input {:value @draft :on-change #(events/dispatch [::text %])}]"
                "(defn view [draft] [:input {:value @draft :on-change #(events/dispatch [::text %])}])"
                "[:input {:value (deref state) :on-change #(events/dispatch [::text %])}]"
                "[:input {:value (format-text text) :on-change #(events/dispatch [::text %])}]"]]
    (testing form
      (let [findings (controlled-inputs form)]
        (is (= 1 (count findings)))
        (is (= :controlled-input-dispatch (:type (first findings))))
        (is (contains? #{:input :textarea} (:kw (first findings))))
        (is (string? (:form (first findings))))
        (is (str/ends-with? (:file (first findings)) "views.cljs"))
        (is (pos? (:row (first findings))))
        (is (pos? (:col (first findings)))))))
  (doseq [input-type ["text" "search" "email" "url" "tel" "password" "TEXT" :text]]
    (is (= 1 (count (controlled-inputs
                     (str "[:input {:type " (pr-str input-type)
                          " :value text :on-change #(events/dispatch [::text %])}]")))))))

(deftest controlled-input-helper-calls-are-followed
  (doseq [source ["(defn save! [e] (events/dispatch [::text e]))\n[:input {:value text :on-change save!}]"
                  (str "(defn save! [e] (events/dispatch [::text e]))\n"
                       "[:input {:value text :on-change #(save! %)}]")
                  (str "(defn save! [e] (events/dispatch [::text e]) (log e))\n"
                       "(defn changed! [e] (save! e))\n"
                       "[:input {:value text :on-change (fn [e] (changed! e))}]")
                  (str "(defn save! ([e] (events/dispatch [::text e])) ([e v] (log e v)))\n"
                       "[:input {:value text :on-change save!}]")
                  "(def save! #(events/dispatch [::text %]))\n[:input {:value text :on-change save!}]"
                  "(let [save! (fn [e] (events/dispatch [::text e]))] [:input {:value text :on-change save!}])"
                  "(let [save! #(events/dispatch [::text %])] [:input {:value text :on-change #(save! %)}])"
                  "(let [a b b a] [:input {:value text :on-change #(do (a %) (events/dispatch [::text %]))}])"
                  (str "(defn a [e] (b e))\n(defn b [e] (a e) (events/dispatch [::text e]))\n"
                       "[:input {:value text :on-change a}]")]]
    (testing source
      (is (= 1 (count (controlled-inputs source)))))))

(deftest controlled-input-branching-helpers-finish-fast
  (doseq [definition ["(defn helper-%d [e] %s)\n" "(def helper-%d (fn [e] %s))\n"]
          [leaf expected] [["nil" 0] ["(events/dispatch [::text e])" 1] ["(helper-29 e)" 0]]]
    (testing (str definition " ending in " leaf)
      (let [source (str (apply str (for [i (range 30)]
                                     (let [call (if (zero? i) leaf (str "(helper-" (dec i) " e)"))]
                                       (format definition i (str "(if flag " call " " call ")")))))
                        "[:input {:value text :on-change helper-29}]")
            result (promise)]
        (doto (Thread. #(deliver result (count (controlled-inputs source))))
          (.setDaemon true)
          (.start))
        (is (= expected (deref result 10000 ::timed-out))
            "a chain of helpers that branch is read once per helper, so it finishes")))))

(deftest controlled-input-helper-tracking-is-per-handler
  (is (= 2 (count (controlled-inputs
                   (str "(defn save! [e] (events/dispatch [::text e]))\n"
                        "[:div [:input {:value text :on-change save!}]"
                        " [:textarea {:value text :on-change save!}]]"))))))

(deftest controlled-input-helper-tracking-respects-bindings
  (is (= 1 (count (controlled-inputs
                   (str "[:input {:value text :on-change (fn [e]"
                        " (let [emit! log change! (fn [e] (emit! e))] (change! e))"
                        " (let [emit! #(events/dispatch [::text %]) change! (fn [e] (emit! e))] (change! e)))}]"))))))

(deftest controlled-input-safe-and-unreadable-cases-are-left-alone
  (doseq [source ["[:input {:default-value text :on-change #(events/dispatch [::text %])}]"
                  "[:input {:on-change #(events/dispatch [::text %])}]"
                  "[:input {:value text}]"
                  "[:input {:value text :on-change nil}]"
                  "[:input {:value text :on-change 42}]"
                  "[:input {:value text :on-change #(reset! draft (.. % -target -value))}]"
                  "[:input {:value text :on-change #(events/dispatch-sync [::text %])}]"
                  "[:input {:value text :on-change (fn [e] (other/dispatch [::text e]))}]"
                  "[:input {:value text :on-change #(dispatch-sync [::text %])}]"
                  "[text-field {:value text :on-change #(events/dispatch [::text %])}]"
                  "[:div {:value text :on-change #(events/dispatch [::text %])}]"
                  "[:ui/input {:value text :on-change #(events/dispatch [::text %])}]"
                  "[:input (build-props text)]"
                  "[:input props]"
                  "[:input (assoc props :value text :on-change #(events/dispatch [::text %]))]"
                  "[:input (merge {:value text :on-change #(events/dispatch [::text %])} props)]"
                  "[:input {:value text k v :on-change #(events/dispatch [::text %])}]"
                  "[:input {:type input-type :value text :on-change #(events/dispatch [::text %])}]"
                  "[:input {:type (input-type) :value text :on-change #(events/dispatch [::text %])}]"
                  "[:input {:type #js {} :value text :on-change #(events/dispatch [::text %])}]"
                  "[:input {:type nil :value text :on-change #(events/dispatch [::text %])}]"
                  "[:input {:value text :on-change [events/dispatch]}]"
                  "[:input {:value text :on-change #(log events/dispatch)}]"
                  "[:input {:value text :on-change #(fn [] (events/dispatch [::text]))}]"
                  "[:input {:value text :on-change #(log (fn [] (events/dispatch [::text])))}]"
                  "[:input {:value text :on-change #(log '(events/dispatch [::text]))}]"
                  "[:input {:value text :on-change #(log (quote (events/dispatch [::text])))}]"
                  "[:input {:value text :on-change #(comment (events/dispatch [::text]))}]"
                  "[:input {:value text :on-change #(var (events/dispatch [::text]))}]"
                  "[:input {:value text :on-change #(do #_(events/dispatch [::text]) (log %))}]"
                  "(let [dispatch log] [:input {:value text :on-change #(dispatch [::text %])}])"
                  "[:input {:value text :on-change (fn [dispatch] (dispatch [::text]))}]"
                  "(defn save! [e] (events/dispatch-sync [::text e]))\n[:input {:value text :on-change save!}]"
                  "(defn save! [e] (log e))\n[:input {:value text :on-change #(save! %)}]"
                  "(defn a [e] (b e))\n(defn b [e] (a e))\n[:input {:value text :on-change a}]"
                  "(def a b)\n(def b a)\n[:input {:value text :on-change a}]"
                  (str "(defn save! [e] (events/dispatch [::text e]))\n"
                       "(defn view [save!] [:input {:value text :on-change #(save! %)}])")
                  (str "(defn save! [e] (events/dispatch [::text e]))\n(defn save! [e] (log e))\n"
                       "[:input {:value text :on-change save!}]")
                  (str "(let [draft (r/atom text)] (fn [] [:input {:value @draft :on-change "
                       "#(do (reset! draft (.. % -target -value)) (events/dispatch [::text @draft]))}]))")
                  (str "(let [draft (r/atom text)] [:input {:value (deref draft)"
                       " :on-change #(events/dispatch [::text %])}])")
                  "'[:input {:value text :on-change #(events/dispatch [::text %])}]"
                  "#_[:input {:value text :on-change #(events/dispatch [::text %])}]"
                  "(comment [:input {:value text :on-change #(events/dispatch [::text %])}])"
                  (str "(defn save! [e] (events/dispatch [::text e]))\n"
                       "(def schema [:map [:input {:value text :on-change save!} :string]])")]]
    (testing source
      (is (empty? (controlled-inputs source)))))
  (doseq [input-type ["checkbox" "radio" "range" "file" "number" "date" "hidden" "color" "button" "submit"]]
    (is (empty? (controlled-inputs
                 (str "[:input {:type " (pr-str input-type)
                      " :value text :on-change #(events/dispatch [::text %])}]"))))))

(deftest controlled-input-empty-handler-calls-are-left-alone
  (doseq [handler ["(fn [_] ())" "#()" "(fn [_] (do ()))" "(fn [_] (#_ignored))"]]
    (testing handler
      (is (empty? (controlled-inputs (str "[:input {:value text :on-change " handler "}]")))))))

(deftest controlled-input-with-let-atoms-are-local-state
  (doseq [source ["(r/with-let [draft (r/atom \"\")] [:input {:value @draft :on-change #(events/dispatch [::text %])}])"
                  (str "(reagent.core/with-let [draft (reagent.core/atom \"\")]"
                       " [:input {:value (deref draft) :on-change #(events/dispatch [::text %])}])")
                  (str "(ns demo.views (:require [reagent.core :refer [with-let atom]] [re-frame.core :as events]))\n"
                       "(with-let [draft (atom \"\")] [:input {:value @draft :on-change #(events/dispatch [::text %])}])")
                  (str "(ns demo.views (:require [reagent.core :as r] [re-frame.core :as events])"
                       " (:require-macros [reagent.core :refer [with-let]]))\n"
                       "(with-let [draft (r/atom \"\")] [:input {:value @draft :on-change #(events/dispatch [::text %])}])")
                  (str "(r/with-let [draft (r/atom \"\")] (let [other 1]"
                       " [:input {:value @draft :on-change #(events/dispatch [::text %])}]))")]]
    (testing source
      (is (empty? (controlled-inputs source))))))

(deftest controlled-input-with-let-exemption-respects-binding-and-initializer
  (doseq [source ["(x/with-let [draft (r/atom \"\")] [:input {:value @draft :on-change #(events/dispatch [::text %])}])"
                  (str "(ns demo.views (:require [other.state :as x] [reagent.core :as r] [re-frame.core :as events]))\n"
                       "(x/with-let [draft (r/atom \"\")] [:input {:value @draft :on-change #(events/dispatch [::text %])}])")
                  "(r/with-let [draft (other/atom \"\")] [:input {:value @draft :on-change #(events/dispatch [::text %])}])"
                  "(r/with-let [draft state] [:input {:value @draft :on-change #(events/dispatch [::text %])}])"
                  (str "(r/with-let [draft (r/atom \"\")] (let [draft state]"
                       " [:input {:value @draft :on-change #(events/dispatch [::text %])}]))")
                  (str "(r/with-let [draft (r/atom \"\")] (fn [draft]"
                       " [:input {:value @draft :on-change #(events/dispatch [::text %])}]))")
                  (str "(let [draft (r/atom \"\")] (x/with-let [draft state]"
                       " [:input {:value @draft :on-change #(events/dispatch [::text %])}]))")]]
    (testing source
      (is (= 1 (count (controlled-inputs source)))))))

(deftest controlled-input-rule-is-registered
  (let [finding {:kw :input
                 :type :controlled-input-dispatch
                 :form "[:input]"}
        result (group/analyze reagent/group {:declarations [finding {:type :other}]})]
    (is (= [finding] (:controlled-input-dispatch result)))
    (is (= ["Controlled input dispatch:" 1] (some #(when (= "Controlled input dispatch:" (first %)) %)
                                                  (group/summary-lines reagent/group result))))
    (is (= :bugs (get (group/rule->tier reagent/group) :controlled-input-dispatch)))
    (is (= "controlled-input-dispatch" (get (group/docs-anchors reagent/group) :controlled-input-dispatch)))
    (is (= (str "This controlled text input dispatches a re-frame event on change. The queued update can reset its value "
                "during CJK IME composition and lose characters. Keep the text in local state and commit on blur, "
                "or use an uncontrolled input with :default-value.")
           (get (group/suggestions reagent/group) :controlled-input-dispatch)))))

(deftest metadata-keyed-dispatch-is-local
  (is (empty? (controlled-inputs "(fn [{:keys [^:local dispatch]}] [:input {:value text :on-change #(dispatch [::text %])}])"))
      "metadata wrapped dispatch local is no re-frame dispatch"))

(deftest metadata-keyed-handler-hides-file-function
  (is (empty? (controlled-inputs "(defn changed [e] (events/dispatch [::text e])) (fn [{:keys [^:local changed]}] [:input {:value text :on-change changed}])"))
      "metadata wrapped handler local hides same file dispatching function"))

(deftest metadata-keyed-locals-hide-reagent-core-patterns
  (doseq [[rule local code]
          [[:redundant-into-hiccup "into" "(into [:ul] (for [x xs] ^{:key x} [:li x]))"]
           [:inline-component "let" "(let [actions [:div [b {:on-click f}] [b {:on-click g}]]] actions)"]
           [:discarded-hiccup "when" "(when ready [:p] [:span])"]
           [:remounting-branch "if-not" "(if-not ready [:button \"Go\"] [tooltip [:button \"Go\"]])"]]]
    (is (= 1 (count (list-findings rule :form library-aliases [(str "(defn view [] " code ")")])))
        "unshadowed core pattern produces its finding")
    (is (empty? (list-findings rule :form library-aliases
                               [(str "(fn [{:keys [^:local " local "]}] " code ")")]))
        "metadata wrapped keyed local prevents core pattern inference")))

(defn- inline-handlers [source]
  (let [{:keys [results errors]}
        (temp-project/run-group reagent/group
                                {"views.cljs" (str "(ns demo.views (:require [reagent.core :as r]"
                                                   " [re-frame.core :as rf] [ui.controls :as ui]))\n" source)})]
    (is (not (re-find #"(?i)warn|error" errors))
        "source parses without warnings")
    (:inline-handler-logic results)))

(deftest inline-handler-let-is-flagged
  (is (= 1 (count (inline-handlers "[:button {:on-click #(let [id (:id item)] (select id))}]")))
      "let in shorthand handler is flagged"))

(deftest inline-handler-when-let-is-flagged
  (is (= 1 (count (inline-handlers "[:button {:on-click (fn [] (when-let [id selected] (select id)))}]")))
      "when-let is flagged"))

(deftest inline-handler-if-let-is-flagged
  (is (= 1 (count (inline-handlers "[:button {:on-click #(if-let [id selected] (select id) (clear))}]")))
      "if-let is flagged"))

(deftest inline-handler-when-some-is-flagged
  (is (= 1 (count (inline-handlers "[:button {:on-click #(when-some [id selected] (select id))}]")))
      "when-some is flagged"))

(deftest inline-handler-if-some-is-flagged
  (is (= 1 (count (inline-handlers "[:button {:on-click #(if-some [id selected] (select id) (clear))}]")))
      "if-some is flagged"))

(deftest inline-handler-letfn-is-flagged
  (is (= 1 (count (inline-handlers "[:button {:on-click #(letfn [(save [] (submit))] (save))}]")))
      "letfn is flagged"))

(deftest inline-handler-with-let-is-flagged
  (is (= 1 (count (inline-handlers "[:button {:on-click #(r/with-let [id selected] (select id))}]")))
      "reagent binding alias is resolved"))

(deftest inline-handler-nested-binding-is-flagged
  (is (= 1 (count (inline-handlers "[:button {:on-click #(submit {:id (let [id selected] id)})}]")))
      "binding inside map argument is flagged"))

(deftest inline-handler-nested-fn-is-flagged
  (is (= 1 (count (inline-handlers "[:button {:on-click #(submit (fn [] selected))}]")))
      "nested fn is flagged"))

(deftest inline-handler-nested-shorthand-is-flagged
  (is (= 1 (count (inline-handlers "[:button {:on-click (fn [] (submit #(select id)))}]")))
      "nested shorthand function is flagged"))

(deftest inline-handler-nested-function-in-returned-data-is-flagged
  (is (= 1 (count (inline-handlers "[:button {:on-click (fn [] {:after #(submit)})}]")))
      "function in returned map is flagged"))

(deftest inline-handler-several-body-forms-are-flagged
  (is (= 1 (count (inline-handlers "[:button {:on-click (fn [] (save) (close))}]")))
      "two body forms are flagged"))

(deftest inline-handler-several-shorthand-do-forms-are-flagged
  (is (= 1 (count (inline-handlers "[:button {:on-click #(do (save) (close))}]")))
      "shorthand do holds two body forms"))

(deftest inline-handler-several-fn-do-forms-are-flagged
  (is (= 1 (count (inline-handlers "[:button {:on-click (fn [] (do (save) (close)))}]")))
      "explicit do holds two body forms"))

(deftest inline-handler-fourth-call-level-is-flagged
  (is (= 1 (count (inline-handlers "[:button {:on-click #(submit (prepare (normalize (:id item))))}]")))
      "fourth call level is flagged"))

(deftest inline-handler-depth-through-data-is-flagged
  (is (= 1 (count (inline-handlers "[:button {:on-click #(rf/dispatch [::select {:id (prepare (normalize (:id item)))}])}]")))
      "vectors and maps preserve call depth"))

(deftest inline-handler-component-props-are-read
  (is (= 1 (count (inline-handlers "[ui/button {:on-click (fn [] (save) (close))}]")))
      "aliased component props are read"))

(deftest inline-handler-each-event-prop-is-reported
  (is (= [:on-click :on-key-down]
         (mapv :kw (inline-handlers "[:button {:on-click #(let [x id] (save x)) :on-key-down #(let [x id] (save x))}]")))
      "each event gets its own finding"))

(deftest inline-handler-multi-arity-body-is-read
  (is (= 1 (count (inline-handlers "[:button {:on-click (fn clicked ([] (save)) ([e] (save e) (close)))}]")))
      "each arity is checked without counting arities as body forms"))

(deftest inline-handler-multi-arity-forwarding-is-left-alone
  (is (empty? (inline-handlers "[:button {:on-click (fn clicked ([] (save)) ([e] (save e)))}]"))
      "one action per arity is left alone"))

(deftest inline-handler-plain-arguments-are-left-alone
  (is (empty? (inline-handlers "[:button {:on-click #(select id :active 1 true nil \"x\" [id :x] {:id id})}]"))
      "plain values in call arguments are left alone"))

(deftest inline-handler-second-call-level-is-left-alone
  (is (empty? (inline-handlers "[:button {:on-click #(rf/dispatch [::select (:id item)])}]"))
      "one nested lookup is left alone"))

(deftest inline-handler-sibling-calls-are-left-alone
  (is (empty? (inline-handlers "[:button {:on-click (fn [] (submit (:id item) (name item)))}]"))
      "depth measures nesting rather than total calls"))

(deftest inline-handler-symbol-is-left-alone
  (is (empty? (inline-handlers "(defn handle-save-click [] (save) (close)) [:button {:on-click handle-save-click}]"))
      "named handler body is left alone"))

(deftest inline-handler-external-let-binding-is-left-alone
  (is (empty? (inline-handlers "(let [handle-save-click #(do (save) (close))] [:button {:on-click handle-save-click}])"))
      "handler bound outside props is left alone"))

(deftest inline-handler-leading-event-methods-are-left-alone
  (is (empty? (inline-handlers "[:button {:on-click (fn [e] (.preventDefault e) (.stopPropagation e) (submit))}]"))
      "leading event methods and one action are left alone"))

(deftest inline-handler-shorthand-event-methods-are-left-alone
  (is (empty? (inline-handlers "[:button {:on-click #(do (.preventDefault %) (submit))}]"))
      "shorthand event method and one action are left alone"))

(deftest inline-handler-trailing-event-method-is-flagged
  (is (= 1 (count (inline-handlers "[:button {:on-click (fn [e] (submit) (.stopPropagation e))}]")))
      "allowance applies only before action"))

(deftest inline-handler-event-methods-do-not-exempt-several-actions
  (is (= 1 (count (inline-handlers "[:button {:on-click (fn [e] (.preventDefault e) (save) (close))}]")))
      "event method allowance still permits only one action"))

(deftest inline-handler-event-methods-do-not-exempt-deep-calls
  (is (= 1 (count (inline-handlers
                   (str "[:button {:on-click (fn [e] (.preventDefault e) "
                        "(submit (prepare (normalize (:id item)))))}]"))))
      "event method allowance preserves depth limit"))

(deftest inline-handler-other-methods-count-as-actions
  (is (= 1 (count (inline-handlers "[:button {:on-click (fn [e] (.focus e) (submit))}]")))
      "other methods count as body forms"))

(deftest inline-handler-event-method-with-extra-arguments-is-flagged
  (is (= 1 (count (inline-handlers "[:button {:on-click (fn [e] (.preventDefault e extra) (submit))}]")))
      "only zero-argument event methods qualify"))

(deftest inline-handler-event-method-with-computed-target-is-flagged
  (is (= 1 (count (inline-handlers "[:button {:on-click (fn [e] (.preventDefault (event e)) (submit))}]")))
      "computed method target counts as logic"))

(deftest inline-handler-data-vectors-are-left-alone
  (is (empty? (inline-handlers "[::event {:on-click #(let [x id] (save x))}]"))
      "event vector is data"))

(deftest inline-handler-non-event-props-are-left-alone
  (is (empty? (inline-handlers "[:button {:render #(let [x id] (save x)) :app/on-click #(do (save) (close))}]"))
      "only unqualified on- props are event handlers"))

(deftest inline-handler-quoted-code-is-left-alone
  (is (empty? (inline-handlers "'[:button {:on-click #(do (save) (close))}]"))
      "quoted hiccup is left alone"))

(deftest inline-handler-discarded-code-is-left-alone
  (is (empty? (inline-handlers "#_[:button {:on-click #(do (save) (close))}]"))
      "discarded hiccup is left alone"))

(deftest inline-handler-comment-code-is-left-alone
  (is (empty? (inline-handlers "(comment [:button {:on-click #(do (save) (close))}])"))
      "comment block is left alone"))

(deftest inline-handler-quoted-arguments-are-left-alone
  (is (empty? (inline-handlers "[:button {:on-click #(submit '(let [x id] (save x)))}]"))
      "quoted arguments are data"))

(deftest inline-handler-list-quoted-arguments-are-left-alone
  (is (empty? (inline-handlers "[:button {:on-click #(submit (quote (let [x id] (save x))))}]"))
      "explicit quote is data"))

(deftest inline-handler-lookalike-binding-head-is-left-alone
  (is (empty? (inline-handlers "[:button {:on-click #(other/let [x id] x)}]"))
      "unrelated library head is left alone"))

(deftest inline-handler-shadowed-binding-head-is-left-alone
  (is (empty? (inline-handlers "(let [let custom] [:button {:on-click #(let [x id] x)}])"))
      "local head is left alone"))

(deftest inline-handler-empty-body-is-left-alone
  (is (empty? (inline-handlers "[:button {:on-click (fn [])}]"))
      "empty body has no logic"))

(deftest inline-handler-single-do-action-is-left-alone
  (is (empty? (inline-handlers "[:button {:on-click #(do (submit (:id item)))}]"))
      "do does not increase call depth"))

(deftest inline-handler-cljc-projects-cljs-branch
  (let [{:keys [results errors]}
        (temp-project/run-group reagent/group
                                {"views.cljc" (str "(ns demo.views)\n"
                                                   "#?(:clj [:button {:on-click #(do (save) (close))}]\n"
                                                   "   :cljs [:button {:on-blur #(let [id selected] (save id))}])")})]
    (is (not (re-find #"(?i)warn|error" errors))
        "reader conditional parses without warnings")
    (is (= [:on-blur] (->> results
                           :inline-handler-logic
                           (mapv :kw)))
        "only cljs event is reported")))

(deftest inline-handler-finding-and-hint-identify-event
  (let [finding (first (inline-handlers "[:button {:on-key-down (fn [] (save) (close))}]"))]
    (is (= {:kw :on-key-down
            :type :inline-handler-logic
            :form "(fn [] (save) (close))"
            :row 2
            :col 24
            :hint "Move the body to a named handler in the component's let or a defn-: handle-<thing>-key-down."}
           (dissoc finding :file :tier))
        "hint derives event from prop and keeps thing placeholder")
    (is (str/ends-with? (:file finding) "/views.cljs")
        "finding includes source file")))

(deftest inline-handler-coexists-with-controlled-input-finding
  (let [{:keys [results]}
        (temp-project/run-group reagent/group
                                {"views.cljs" (str "(ns demo.views (:require [re-frame.core :as rf]))\n"
                                                   "[:input {:value text :on-change #(let [v %] (rf/dispatch [::text v]))}]")})]
    (is (= 1 (count (:controlled-input-dispatch results)))
        "controlled input rule still reports")
    (is (= 1 (count (:inline-handler-logic results)))
        "inline handler rule also reports")))

(deftest inline-handler-rule-is-registered
  (let [finding {:kw :on-click
                 :type :inline-handler-logic
                 :file "views.cljs"
                 :row 1
                 :col 21}
        result (group/analyze reagent/group {:declarations [finding]
                                             :usages []})]
    (is (= [finding] (:inline-handler-logic result))
        "analysis keeps inline handler findings")
    (is (= ["Inline handler logic:" 1] (->> (group/summary-lines reagent/group result)
                                            (filter #(= "Inline handler logic:" (first %)))
                                            first))
        "summary includes inline handler count")
    (is (not (group/failed? reagent/group result))
        "cleanup rule does not fail by default")
    (is (= :cleanup (get (group/rule->tier reagent/group) :inline-handler-logic))
        "rule belongs to cleanup tier")
    (is (= "inline-handler-logic" (get (group/docs-anchors reagent/group) :inline-handler-logic))
        "rule has documentation anchor")
    (is (= #{:cljs} (group/platforms reagent/group))
        "rule inherits cljs platform")
    (is (= (str "This inline event handler contains logic. Move the body to a named handler in the component's let "
                "or a defn-, named handle-<thing>-<event>.")
           (get (group/suggestions reagent/group) :inline-handler-logic))
        "message explains extraction and handler naming")))

(deftest inline-handler-third-call-level-is-left-alone
  (is (empty? (inline-handlers "[:select {:on-change #(select-value (keyword (.. % -target -value)))}]"))
      "three call levels allow event value conversion"))

(deftest inline-handler-binding-vector-is-left-alone
  (is (empty? (inline-handlers "(let [callbacks {:on-click #(do (save) (close))}] (register callbacks))"))
      "binding vector does not render callbacks"))

(deftest inline-handler-bound-props-are-reported-once
  (is (= 1 (count (inline-handlers "(let [props {:on-click #(do (save) (close))}] [button props])")))
      "bound props are reported only at their hiccup use"))

(deftest inline-handler-parameter-vector-is-left-alone
  (is (empty? (inline-handlers "(fn [callbacks {:on-click #(do (save) (close))}] (register callbacks))"))
      "fn parameters bind names instead of rendering a component"))

(deftest inline-handler-multi-arity-parameters-are-left-alone
  (is (empty? (inline-handlers "(defn view ([callbacks {:on-click #(do (save) (close))}] nil) ([callbacks] nil))"))
      "multi arity parameters bind names"))

(deftest inline-handler-method-parameters-are-left-alone
  (is (empty? (inline-handlers "(reify View (render [callbacks {:on-click #(do (save) (close))}] nil))"))
      "method parameters bind names"))

(deftest inline-handler-letfn-parameters-are-left-alone
  (is (empty? (inline-handlers "(letfn [(view [callbacks {:on-click #(do (save) (close))}] nil)] (view))"))
      "letfn parameters bind names"))

(deftest inline-handler-defmethod-parameters-are-left-alone
  (is (empty? (inline-handlers "(defmethod view :card [callbacks {:on-click #(do (save) (close))}] nil)"))
      "defmethod parameters follow dispatch value"))

(deftest inline-handler-props-used-in-two-branches-are-reported-once
  (is (= 1 (count (inline-handlers "(let [props {:on-click #(do (save) (close))}] (if done [button props] [link props]))")))
      "one handler is one finding however often its props render"))

(deftest inline-handler-hiccup-in-binding-initializer-is-reported
  (is (= 1 (count (inline-handlers "(let [view [button {:on-click #(do (save) (close))}]] view)")))
      "hiccup initializer still renders an inline handler"))

(deftest inline-handler-hiccup-call-argument-is-reported
  (is (= 1 (count (inline-handlers "(register [button {:on-click #(do (save) (close))}])")))
      "call argument remains hiccup"))

(deftest inline-handler-comprehension-let-vector-is-left-alone
  (is (empty? (inline-handlers "(for [item items :let [callbacks {:on-click #(do (save item) (close))}]] (register callbacks))"))
      "comprehension let modifier binds callbacks without rendering hiccup"))

(deftest inline-handler-let-keyword-child-does-not-hide-hiccup
  (is (= 1 (count (inline-handlers "[:div :let [button {:on-click #(do (save) (close))}]]")))
      "let keyword child does not introduce bindings"))

(deftest inline-handler-discarded-body-form-is-left-alone
  (is (empty? (inline-handlers "[:button {:on-click (fn [] #_(log) (save))}]"))
      "discarded form does not add an action"))

(deftest inline-handler-comment-body-form-is-left-alone
  (is (empty? (inline-handlers "[:button {:on-click (fn [] (comment (log)) (save))}]"))
      "comment block does not add an action"))

(deftest inline-handler-discarded-logic-does-not-count-as-calls
  (is (empty? (inline-handlers "[:button {:on-click (fn [] #_(let [x (prepare (normalize (value)))] (save x)) (save))}]"))
      "discarded binding and deep calls do not add logic"))

(deftest inline-handler-comment-logic-does-not-count-as-calls
  (is (empty? (inline-handlers "[:button {:on-click (fn [] (comment (let [x (prepare (normalize (value)))] (save x))) (save))}]"))
      "commented binding and deep calls do not add logic"))

(deftest inline-handler-ignored-forms-preserve-leading-event-methods
  (is (empty? (inline-handlers "[:button {:on-click (fn [e] #_(log) (.preventDefault e) (comment (log)) (.stopPropagation e) (save))}]"))
      "ignored forms do not interrupt leading event methods"))

(deftest inline-handler-ignored-forms-in-do-are-left-alone
  (is (empty? (inline-handlers "[:button {:on-click #(do #_(log) (comment (log)) (save))}]"))
      "shorthand do ignores discarded and commented forms"))

(deftest inline-handler-shadowed-comment-counts-as-action
  (is (= 1 (count (inline-handlers "(let [comment log] [:button {:on-click (fn [] (comment) (save))}])")))
      "local comment function remains an action"))

(deftest inline-handler-explicitly-quoted-hiccup-is-left-alone
  (is (empty? (inline-handlers "(quote [:button {:on-click #(do (save) (close))}])"))
      "explicit quote keeps hiccup as data"))

(deftest inline-handler-qualified-quote-is-left-alone
  (is (empty? (inline-handlers "(cljs.core/quote (list [:button {:on-click #(do (save) (close))}]))"))
      "qualified quote protects nested hiccup"))

(deftest inline-handler-lookalike-quote-keeps-hiccup
  (is (= 1 (count (inline-handlers "(data/quote [:button {:on-click #(do (save) (close))}])")))
      "library quote name does not hide executable hiccup"))

(deftest inline-handler-baseline-survives-long-handler-reformatting
  (let [handler "(fn [] (let [selected-item-id (:id selected-item)] (rf/dispatch [::save {:item-id selected-item-id :label (:label selected-item) :mode :draft}])))"
        reformatted (str/replace handler "(:id selected-item)" "(:id selected-item\n)")
        finding (first (inline-handlers (str "[:button {:on-click " handler "}]")))
        formatted-finding (first (inline-handlers (str "[:button {:on-click " reformatted "}]")))]
    (is (= (parser/normalize-form handler)
           (:form (baseline/issue->identity :inline-handler-logic finding)))
        "baseline retains full normalized handler source")
    (is (= (baseline/issue->identity :inline-handler-logic finding)
           (baseline/issue->identity :inline-handler-logic (assoc formatted-finding :file (:file finding))))
        "line break before closing parenthesis preserves identity")))

(deftest inline-handler-baseline-distinguishes-long-handler-suffixes
  (let [handler "(fn [] (let [selected-item-id (:id selected-item)] (rf/dispatch [::save {:item-id selected-item-id :label (:label selected-item) :mode :draft}])))"
        changed (str/replace handler ":draft" ":published")
        finding (first (inline-handlers (str "[:button {:on-click " handler "}]")))
        changed-finding (first (inline-handlers (str "[:button {:on-click " changed "}]")))]
    (is (not= (baseline/issue->identity :inline-handler-logic finding)
              (baseline/issue->identity :inline-handler-logic (assoc changed-finding :file (:file finding))))
        "change beyond display limit changes identity")))

(deftest inline-handler-shorthand-comment-root-is-left-alone
  (is (empty? (inline-handlers "(defn view [item] [:button {:on-click #(comment (let [id (:id item)] (save id)))}])"))
      "shorthand comment root holds no logic"))

(deftest inline-handler-shorthand-quote-root-is-left-alone
  (is (empty? (inline-handlers "(defn view [] [:button {:on-click #(quote (let [id 1] (save id)))}])"))
      "shorthand quote root holds no logic"))

(deftest inline-handler-shorthand-nested-fn-root-is-flagged
  (is (= 1 (count (inline-handlers "(defn view [] [:button {:on-click #(fn [] (save))}])")))
      "shorthand returning nested function is reported"))

(deftest inline-handler-hinted-event-method-is-left-alone
  (is (empty? (inline-handlers "(defn view [] [:form {:on-submit (fn [e] (.preventDefault ^js e) (submit))}])"))
      "type hint on event receiver keeps event method allowance"))

(deftest inline-handler-dispatched-event-vector-is-left-alone
  (is (empty? (inline-handlers "(defn save! [] (rf/dispatch [:select {:on-success (fn [] (save) (close))}]))"))
      "dispatched event vector is data, not hiccup"))

(deftest inline-handler-effect-event-vector-is-left-alone
  (is (empty? (inline-handlers "(rf/reg-event-fx ::pick (fn [_ _] {:dispatch [:select {:on-success (fn [] (save) (close))}]}))"))
      "dispatch effect vector is data, not hiccup"))

(deftest inline-handler-metadata-fn-is-flagged
  (is (= 1 (count (inline-handlers "(defn view [] [:button {:on-click ^:once (fn [] (save) (close))}])")))
      "metadata on fn keeps handler inline"))

(deftest inline-handler-metadata-shorthand-is-flagged
  (is (= 1 (count (inline-handlers "(defn view [] [:button {:on-click ^:once #(do (save) (close))}])")))
      "metadata on shorthand keeps handler inline"))

(deftest inline-handler-let-bound-event-is-left-alone
  (is (empty? (inline-handlers "(let [event [:select {:on-success (fn [] (save) (close))}]] (rf/dispatch event))"))
      "let-bound event callbacks are data"))

(deftest inline-handler-let-bound-event-also-rendered-is-flagged
  (is (= 1 (count (inline-handlers
                   "(let [event [:select {:on-success (fn [] (save) (close))}]] (rf/dispatch event) [:div event])")))
      "rendered event keeps handler finding"))

(deftest shadowed-loop-keeps-inline-handler-finding
  (is (= 1 (count (inline-handlers
                   (str "(let [loop (fn [xs] (into [:div] xs)) element [:button {:on-click (fn [] (save) "
                        "(close))}]] (rf/dispatch element) (loop [element nil]))"))))
      "local loop call preserves rendered use"))

(deftest shadowed-loop-single-argument-keeps-inline-handler-finding
  (is (= 1 (count (inline-handlers
                   (str "(let [loop (fn [xs] (into [:div] xs)) element [:button {:on-click (fn [] (save) "
                        "(close))}]] (rf/dispatch element) (loop [element]))"))))
      "local loop call preserves rendered use"))

(deftest atom-refer-resolves-in-own-initializer
  (is (empty? (controlled-inputs
               "(ns app (:require [reagent.core :refer [atom]] [re-frame.core :as rf]))
                (let [atom (atom \"\")]
                  [:input {:value @atom :on-change #(rf/dispatch [::text %])}])"))
      "atom initializer supplies reagent local state"))

(deftest renamed-atom-local-keeps-controlled-dispatch-finding
  (is (= 1 (count (controlled-inputs
                   "(ns app.views
                      (:require [reagent.core :refer [atom] :rename {atom ratom}]
                                [re-frame.core :as rf]))
                    (defn editor []
                      (let [ratom cljs.core/atom draft (ratom \"\")]
                        [:input {:value @draft :on-change #(rf/dispatch [::text %])}]))")))
      "local constructor cannot resolve to renamed reagent atom"))

(defn- undefined-effects [source]
  (let [{:keys [results errors]}
        (temp-project/run-group reagent/group
                                {"views.cljs" (if (str/starts-with? source "(ns ")
                                                source
                                                (str "(ns demo.view)" source))})]
    (is (not (re-find #"(?i)warn|error" errors))
        "source parses without warnings")
    (:effect-returns-undefined results)))

(deftest effect-undefined-fn-body-is-flagged
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-effect (fn [] (start) js/undefined) [])")))
      "fn body is reported"))

(deftest effect-undefined-fn-only-undefined-is-flagged
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-effect (fn [] js/undefined) [])")))
      "fn only undefined is reported"))

(deftest effect-undefined-layout-effect-is-flagged
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-layout-effect (fn [] (measure) js/undefined) [])")))
      "layout effect is reported"))

(deftest effect-undefined-shorthand-do-is-flagged
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-effect #(do (start) js/undefined) [])")))
      "shorthand do is reported"))

(deftest effect-undefined-shorthand-only-undefined-is-flagged
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-effect #(do js/undefined) [])")))
      "shorthand only undefined is reported"))

(deftest effect-undefined-named-fn-is-flagged
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-effect (fn setup [] (start) js/undefined) [])")))
      "unused setup name permits replacement"))

(deftest effect-undefined-alias-is-flagged
  (is (= 1 (count (undefined-effects
                   "(ns demo.view (:require [reagent.hooks :as lifecycle])) (lifecycle/use-effect (fn [] js/undefined) [])")))
      "alias is reported"))

(deftest effect-undefined-layout-alias-is-flagged
  (is (= 1 (count (undefined-effects
                   (str "(ns demo.view (:require [reagent.hooks :as lifecycle]))"
                        " (lifecycle/use-layout-effect (fn [] js/undefined) [])"))))
      "layout alias is reported"))

(deftest effect-undefined-refer-is-flagged
  (is (= 1 (count (undefined-effects
                   "(ns demo.view (:require [reagent.hooks :refer [use-effect]])) (use-effect (fn [] js/undefined) [])")))
      "refer is reported"))

(deftest effect-undefined-layout-refer-is-flagged
  (is (= 1 (count (undefined-effects
                   (str "(ns demo.view (:require [reagent.hooks :refer [use-layout-effect]]))"
                        " (use-layout-effect (fn [] js/undefined) [])"))))
      "layout refer is reported"))

(deftest effect-undefined-metadata-fn-is-flagged
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-effect ^:once (fn [] js/undefined) [])")))
      "metadata fn is reported"))

(deftest effect-undefined-discard-after-tail-is-flagged
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-effect (fn [] js/undefined #_(finish)) [])")))
      "discard after tail is reported"))

(deftest effect-undefined-undefined-before-tail-is-flagged
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-effect (fn [] js/undefined (start) js/undefined) [])")))
      "undefined before tail is reported"))

(deftest effect-undefined-lookalike-comment-is-flagged
  (is (= 1 (count (undefined-effects
                   "(other/comment (reagent.hooks/use-effect (fn [] js/undefined) []))")))
      "lookalike comment is reported"))

(deftest effect-undefined-def-initializer-is-flagged
  (is (= 1 (count (undefined-effects
                   "(def result (reagent.hooks/use-effect (fn [] js/undefined) []))")))
      "def initializer is reported"))

(deftest effect-undefined-react-alias-is-left-alone
  (is (empty? (undefined-effects
               "(ns demo.view (:require [\"react\" :as react])) (react/useEffect (fn [] js/undefined) #js [])"))
      "react alias is left alone"))

(deftest effect-undefined-react-method-is-left-alone
  (is (empty? (undefined-effects
               "(.useEffect React (fn [] js/undefined) #js [])"))
      "react method is left alone"))

(deftest effect-undefined-react-layout-is-left-alone
  (is (empty? (undefined-effects
               "(react/useLayoutEffect (fn [] js/undefined) #js [])"))
      "react layout is left alone"))

(deftest effect-undefined-local-hook-is-left-alone
  (is (empty? (undefined-effects
               "(let [use-effect custom] (use-effect (fn [] js/undefined) []))"))
      "local hook is left alone"))

(deftest effect-undefined-shadowed-refer-is-left-alone
  (is (empty? (undefined-effects
               (str "(ns demo.view (:require [reagent.hooks :refer [use-effect]]))"
                    " (fn [use-effect] (use-effect (fn [] js/undefined) []))")))
      "shadowed refer is left alone"))

(deftest effect-undefined-other-namespace-is-left-alone
  (is (empty? (undefined-effects
               "(other/use-effect (fn [] js/undefined) [])"))
      "other namespace is left alone"))

(deftest effect-undefined-other-fn-is-left-alone
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (other/fn [] js/undefined) [])"))
      "other fn is left alone"))

(deftest effect-undefined-nonterminal-undefined-is-left-alone
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] js/undefined (start)) [])"))
      "nonterminal undefined is left alone"))

(deftest effect-undefined-shorthand-nonterminal-is-left-alone
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect #(do js/undefined (start)) [])"))
      "shorthand nonterminal is left alone"))

(deftest effect-undefined-else-branch-is-flagged
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-effect (fn [] (if ready? (start) js/undefined)) [])")))
      "else branch is reported independently"))

(deftest effect-undefined-shorthand-branch-is-left-alone
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect #(if ready? (start) js/undefined) [])"))
      "shorthand branch is left alone"))

(deftest effect-undefined-symbol-setup-is-left-alone
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect setup [])"))
      "symbol setup is left alone"))

(deftest effect-undefined-call-setup-is-left-alone
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (make-setup js/undefined) [])"))
      "call setup is left alone"))

(deftest effect-undefined-cleanup-fn-is-left-alone
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (start) (fn [] (stop))) [])"))
      "cleanup fn is left alone"))

(deftest effect-undefined-empty-fn-is-left-alone
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn []) [])"))
      "empty fn is left alone"))

(deftest effect-undefined-empty-shorthand-is-left-alone
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect #(do) [])"))
      "empty shorthand is left alone"))

(deftest effect-undefined-missing-setup-is-left-alone
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect)"))
      "missing setup is left alone"))

(deftest effect-undefined-quote-is-left-alone
  (is (empty? (undefined-effects
               "'(reagent.hooks/use-effect (fn [] js/undefined) [])"))
      "quote is left alone"))

(deftest effect-undefined-explicit-quote-is-left-alone
  (is (empty? (undefined-effects
               "(quote (reagent.hooks/use-effect (fn [] js/undefined) []))"))
      "explicit quote is left alone"))

(deftest effect-undefined-qualified-quote-is-left-alone
  (is (empty? (undefined-effects
               "(cljs.core/quote (reagent.hooks/use-effect (fn [] js/undefined) []))"))
      "qualified quote is left alone"))

(deftest effect-undefined-syntax-quote-is-left-alone
  (is (empty? (undefined-effects
               "`(reagent.hooks/use-effect (fn [] js/undefined) [])"))
      "syntax quote is left alone"))

(deftest effect-undefined-discard-is-left-alone
  (is (empty? (undefined-effects
               "#_(reagent.hooks/use-effect (fn [] js/undefined) [])"))
      "discard is left alone"))

(deftest effect-undefined-comment-is-left-alone
  (is (empty? (undefined-effects
               "(comment (reagent.hooks/use-effect (fn [] js/undefined) []))"))
      "comment is left alone"))

(deftest effect-undefined-qualified-comment-is-left-alone
  (is (empty? (undefined-effects
               "(cljs.core/comment (reagent.hooks/use-effect (fn [] js/undefined) []))"))
      "qualified comment is left alone"))

(deftest effect-undefined-quoted-setup-is-left-alone
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect '(fn [] js/undefined) [])"))
      "quoted setup is left alone"))

(deftest effect-undefined-discarded-undefined-is-left-alone
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (start) #_js/undefined) [])"))
      "discarded undefined is left alone"))

(deftest effect-undefined-commented-undefined-is-left-alone
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (start) (comment js/undefined)) [])"))
      "commented undefined is left alone"))

(deftest effect-undefined-dependency-fn-is-left-alone
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (start)) [(fn [] js/undefined)])"))
      "dependency fn is left alone"))

(deftest effect-undefined-undefined-string-is-left-alone
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] \"js/undefined\") [])"))
      "undefined string is left alone"))

(deftest effect-undefined-rule-is-registered
  (let [findings (undefined-effects "(reagent.hooks/use-effect (fn [] js/undefined) [])")
        result {:effect-returns-undefined findings}]
    (is (some #{["Effect returns undefined:" 1]} (group/summary-lines reagent/group result))
        "summary includes effect count")
    (is (= :cleanup (:effect-returns-undefined (group/rule->tier reagent/group)))
        "redundant return belongs to cleanup")
    (is (= :warning (:effect-returns-undefined (group/default-levels reagent/group)))
        "cleanup rule defaults to warning")
    (is (= "effect-returns-undefined" (:effect-returns-undefined (group/docs-anchors reagent/group)))
        "rule links to its documentation")
    (is (str/includes? (:effect-returns-undefined (group/suggestions reagent/group))
                       "Replace js/undefined with nil")
        "suggestion preserves non-function return with nil")
    (is (not (group/failed? reagent/group result))
        "cleanup rule does not fail group check")))

(deftest effect-undefined-position-points-at-tail
  (let [finding (first (undefined-effects
                        "(reagent.hooks/use-effect\n (fn []\n   (start)\n   js/undefined) [])"))]
    (is (= [4 4] ((juxt :row :col) finding))
        "position points at undefined")
    (is (= 'reagent.hooks/use-effect (:kw finding))
        "finding identifies resolved hook")
    (is (= :effect-returns-undefined (:type finding))
        "finding identifies rule")))

(deftest effect-undefined-cljc-uses-cljs-branch
  (let [{:keys [results errors]}
        (temp-project/run-group
         reagent/group
         {"view.cljc" (str "(ns demo.view (:require #?(:cljs [reagent.hooks :as hooks] :clj [other :as hooks])))"
                           "(hooks/use-layout-effect (fn [] js/undefined) [])")})]
    (is (not (re-find #"(?i)warn|error" errors))
        "shared source parses without warnings")
    (is (= ['reagent.hooks/use-layout-effect] (->> results :effect-returns-undefined (mapv :kw)))
        "only cljs branch resolves reagent hook")))

(deftest effect-undefined-baseline-preserves-reformatting
  (let [finding (first (undefined-effects "(reagent.hooks/use-effect (fn [] (start) js/undefined) [])"))
        formatted (first (undefined-effects "\n(reagent.hooks/use-effect\n (fn [] (start)\n js/undefined) [])"))
        identity (baseline/issue->identity :effect-returns-undefined finding)]
    (is (= {:rule :effect-returns-undefined
            :kind 'reagent.hooks/use-effect
            :file (:file finding)
            :form "(reagent.hooks/use-effect (fn [] (start) js/undefined) [])"}
           identity)
        "baseline identifies full hook call")
    (is (= identity (baseline/issue->identity :effect-returns-undefined (assoc formatted :file (:file finding))))
        "formatting and position do not change identity")))

(deftest effect-undefined-baseline-distinguishes-long-calls
  (let [prefix (apply str (repeat 30 "(prepare) "))
        finding (first (undefined-effects (str "(reagent.hooks/use-effect (fn [] " prefix "(start) js/undefined) [])")))
        changed (first (undefined-effects (str "(reagent.hooks/use-effect (fn [] " prefix "(stop) js/undefined) [])")))]
    (is (not= (baseline/issue->identity :effect-returns-undefined finding)
              (baseline/issue->identity :effect-returns-undefined (assoc changed :file (:file finding))))
        "suffix beyond snippet limit distinguishes calls")))

(deftest effect-undefined-reset-return-uses-nil-hint
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-effect (fn [] (reset! callback stop!) js/undefined) [])")))
      "function-valued reset result is safe with nil hint")
  (is (= "Reagent treats any non-function return value as no cleanup. Replace js/undefined with nil."
         (:effect-returns-undefined (group/suggestions reagent/group)))
      "hint keeps preceding return value out of cleanup")
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (reset! callback stop!) nil) [])"))
      "nil fix is left alone"))

(deftest effect-undefined-shorthand-reset-return-uses-nil-hint
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-effect #(do (reset! callback stop!) js/undefined) [])")))
      "shorthand reset result is safe with nil hint")
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect #(do (reset! callback stop!) nil) [])"))
      "shorthand nil fix is left alone"))

(deftest effect-undefined-postcondition-is-left-alone
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] {:post [(undefined? %)]} 42 js/undefined) [])"))
      "postcondition keeps observed return value"))

(deftest effect-undefined-precondition-is-left-alone
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] {:pre [ready?]} 42 js/undefined) [])"))
      "condition map is outside simple body shape"))

(deftest effect-undefined-helper-arity-is-left-alone
  (is (empty? (undefined-effects
               (str "(reagent.hooks/use-effect"
                    " (fn setup ([] (js/console.log (setup 1))) ([x] 42 js/undefined)) [])")))
      "helper result remains unchanged"))

(deftest effect-undefined-multi-arity-baseline-input-is-left-alone
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn ([] js/undefined) ([x] js/undefined)) [])"))
      "multi-arity call produces no colliding findings"))

(deftest effect-undefined-parenthesized-single-arity-is-left-alone
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn ([] js/undefined)) [])"))
      "parenthesized arity is outside simple shape"))

(deftest effect-undefined-parameterized-fn-is-left-alone
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [x] 42 js/undefined) [])"))
      "parameterized setup is left alone"))

(deftest effect-undefined-variadic-fn-is-left-alone
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [& xs] 42 js/undefined) [])"))
      "variadic setup is left alone"))

(deftest effect-undefined-parameterized-shorthand-is-left-alone
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect #(do (start %) js/undefined) [])"))
      "implicit parameter is left alone"))

(deftest effect-undefined-variadic-shorthand-is-left-alone
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect #(do (start %&) js/undefined) [])"))
      "implicit rest parameter is left alone"))

(deftest effect-undefined-numbered-shorthand-is-left-alone
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect #(do (start %2) js/undefined) [])"))
      "numbered implicit parameter is left alone"))

(deftest effect-undefined-parenthesized-member-is-left-alone
  (is (empty? (undefined-effects
               (str "(ns demo.view (:require [reagent.hooks :refer [use-effect] :rename {use-effect useEffect}]"
                    " [\"react\" :as react]))"
                    " (. react (useEffect (fn [] 42 js/undefined)))")))
      "method name does not resolve to referred var"))

(deftest effect-undefined-chained-member-is-left-alone
  (is (empty? (undefined-effects
               (str "(ns demo.view (:require [reagent.hooks :refer [use-effect]]))"
                    " (.. react (use-effect (fn [] js/undefined)))")))
      "chained method position is left alone"))

(deftest effect-undefined-redefined-alias-is-left-alone
  (is (empty? (undefined-effects
               (str "(ns demo.view (:require [reagent.hooks :as hooks]))"
                    " (with-redefs [hooks/use-effect (fn [setup] (setup))]"
                    " (hooks/use-effect (fn [] 42 js/undefined)))")))
      "redefined hook may expose setup return value"))

(deftest effect-undefined-redefined-refer-is-left-alone
  (is (empty? (undefined-effects
               (str "(ns demo.view (:require [reagent.hooks :refer [use-effect]]))"
                    " (with-redefs [use-effect custom] (use-effect (fn [] js/undefined)))")))
      "redefined referred hook is left alone"))

(deftest effect-undefined-with-redefs-fn-is-left-alone
  (is (empty? (undefined-effects
               (str "(ns demo.view (:require [reagent.hooks :as hooks]))"
                    " (with-redefs-fn {#'hooks/use-effect custom}"
                    " (fn [] (hooks/use-effect (fn [] 42 js/undefined))))")))
      "var map can replace hook"))

(deftest effect-undefined-bound-hook-is-left-alone
  (is (empty? (undefined-effects
               (str "(binding [reagent.hooks/use-layout-effect custom]"
                    " (reagent.hooks/use-layout-effect (fn [] js/undefined)))")))
      "binding can replace hook"))

(deftest effect-undefined-unknown-redefinitions-are-left-alone
  (is (empty? (undefined-effects
               "(with-redefs-fn replacements (fn [] (reagent.hooks/use-effect (fn [] js/undefined))))"))
      "unknown replacements may include hook"))

(deftest effect-undefined-unrelated-redefinition-is-left-alone
  (is (empty? (undefined-effects
               "(with-redefs [demo/other custom] (reagent.hooks/use-effect (fn [] js/undefined)))"))
      "unrelated redefinition is outside supported context"))

(defn- shared-undefined-effects [source]
  (let [{:keys [results errors]}
        (temp-project/run-group reagent/group
                                {"view.cljc" (if (str/starts-with? source "(ns ")
                                               source
                                               (str "(ns demo.view (:require [reagent.hooks :as h]))" source))})]
    (is (not (re-find #"(?i)warn|error" errors))
        "shared source parses without warnings")
    (:effect-returns-undefined results)))

(deftest effect-undefined-reader-conditional-is-left-alone
  (is (empty? (shared-undefined-effects
               "#?(:cljs (reagent.hooks/use-effect (fn [] #?(:cljs js/undefined)) []))"))
      "written conditional around tail is preserved"))

(deftest effect-undefined-reader-splice-is-left-alone
  (is (empty? (shared-undefined-effects
               "(reagent.hooks/use-effect (fn [] #?@(:cljs [42 js/undefined])) [])"))
      "written splice around tail is preserved"))

(deftest effect-undefined-outer-reader-conditional-is-left-alone
  (is (empty? (shared-undefined-effects
               "#?(:cljs (reagent.hooks/use-effect (fn [] js/undefined) []))"))
      "enclosing written conditional is preserved"))

(deftest effect-undefined-written-reader-conditional-is-left-alone
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] #?(:cljs js/undefined)) [])"))
      "unprojected conditional tail is left alone"))

(deftest effect-undefined-metadata-condition-map-is-left-alone
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] ^:check {:post [(undefined? %)]} 42 js/undefined) [])"))
      "metadata does not hide condition map"))

(deftest effect-undefined-hook-before-another-member-is-left-alone
  (is (empty? (undefined-effects
               (str "(ns demo.view (:require [reagent.hooks :refer [use-effect]]))"
                    " (.. react (use-effect (fn [] js/undefined)) (finish))")))
      "another member does not turn method into hook call"))

(deftest effect-undefined-threaded-receiver-is-left-alone
  (is (empty? (undefined-effects
               (str "(ns demo.view (:require [reagent.hooks :refer [use-effect] :rename {use-effect useEffect}]"
                    " [\"react\" :as react]))"
                    " (-> react (. (useEffect (fn [] js/undefined))))")))
      "threaded receiver leaves raw react effect alone"))

(deftest effect-undefined-escaping-named-fn-is-left-alone
  (is (empty? (undefined-effects
               (str "(ns demo.view (:require [reagent.hooks :as hooks]))"
                    " (hooks/use-effect (fn setup [] (reset! saved setup) js/undefined) [])")))
      "named setup may have other callers"))

(deftest effect-undefined-namespaced-postcondition-is-left-alone
  (is (empty? (undefined-effects
               (str "(ns demo.view (:require [reagent.hooks :as hooks]))"
                    " (hooks/use-effect (fn [] #::{:_/post [(undefined? %)]} js/undefined))")))
      "namespaced postcondition may observe return value"))

(deftest effect-undefined-renamed-rebinding-macro-is-left-alone
  (is (empty? (undefined-effects
               (str "(ns demo.view (:require [reagent.hooks :as hooks])"
                    " (:require-macros [cljs.core :refer [with-redefs] :rename {with-redefs stub}]))"
                    " (stub [hooks/use-effect (fn [f] (undefined? (f)))]"
                    " (hooks/use-effect (fn [] js/undefined)))")))
      "renamed macro can replace hook"))

(deftest effect-undefined-rebound-return-check-is-left-alone
  (is (empty? (undefined-effects
               (str "(ns demo.view (:require [reagent.hooks :as hooks]))"
                    " (with-redefs [hooks/with-return-value-check identity]"
                    " (hooks/use-effect (fn [] js/undefined)))")))
      "return check replacement may expose setup to react"))

(deftest effect-undefined-leading-zero-shorthand-is-left-alone
  (is (empty? (undefined-effects
               (str "(ns demo.view (:require [reagent.hooks :as hooks]))"
                    " (hooks/use-effect #(do (save %01) js/undefined))")))
      "leading zero still names shorthand argument"))

(deftest effect-undefined-first-body-map-is-left-alone
  (doseq [body ["{}" "{:value 1}" "#:demo{:value 1}" "#::{:value 1}" "^:check #:demo{:value 1}"]
          setup [(str "(fn [] " body " js/undefined)") (str "#(do " body " js/undefined)")]]
    (is (empty? (undefined-effects (str "(reagent.hooks/use-effect " setup ")")))
        "first body map skips setup regardless of map contents or syntax")))

(deftest effect-undefined-percent-symbol-is-left-alone
  (doseq [token ["%" "%&" "%2" "%01" "%0" "%0002" "%value"]]
    (is (empty? (undefined-effects
                 (str "(reagent.hooks/use-effect #(do (save [" token "]) js/undefined))")))
        "percent prefix skips shorthand regardless of argument spelling")))

(deftest effect-undefined-interop-ancestor-is-left-alone
  (doseq [head ["." ".." "->" "->>" "doto" "some->" "some->>" "cond->" "cond->>"]
          source [(str "(" head " receiver (do (reagent.hooks/use-effect (fn [] js/undefined))))")
                  (str "(" head " (reagent.hooks/use-effect (fn [] js/undefined)) (finish))")
                  (str "(ns demo.view (:require [demo.flow :refer [" head "]]))"
                       " (" head " receiver (do (reagent.hooks/use-effect (fn [] js/undefined))))")
                  (str "(ns demo.view (:require-macros [cljs.core :refer [" head "] :rename {" head " flow}]))"
                       " (flow receiver (do (reagent.hooks/use-effect (fn [] js/undefined))))")]]
    (is (empty? (undefined-effects source))
        "written or resolved interop head skips calls at any descendant position")))

(deftest effect-undefined-rebinding-ancestor-is-left-alone
  (doseq [head ["with-redefs" "with-redefs-fn" "binding"]
          [opening closing] [[(str "(ns demo.view) (" head) ""]
                             [(str "(ns demo.view) (cljs.core/" head) ""]
                             [(str "(ns demo.view (:require [cljs.core :as core])) (core/" head) ""]
                             [(str "(ns demo.view (:require [cljs.core :refer [" head "]])) (" head) ""]
                             [(str "(ns demo.view (:require [cljs.core :refer [" head "] :rename {" head " stub}])) (stub") ""]
                             [(str "(ns demo.view (:require-macros [cljs.core :as core])) (core/" head) ""]
                             [(str "(ns demo.view (:require-macros [cljs.core :refer [" head
                                   "] :rename {" head " stub}])) (stub") ""]
                             [(str "(ns demo.view (:refer-clojure :exclude [" head "])) (" head) ""]
                             [(str "(ns demo.view) (let [" head " custom] (" head) ")"]]
          bindings ["[]" "[demo/other custom]" "{}" "replacements"]]
    (is (empty? (undefined-effects
                 (str opening " " bindings " (do (reagent.hooks/use-effect (fn [] js/undefined))))"
                      closing)))
        "rebinding ancestor skips any bindings through imports or uncertain written head")))

(deftest effect-undefined-known-foreign-rebinding-head-is-flagged
  (doseq [head ["with-redefs" "with-redefs-fn" "binding"]]
    (is (= 1 (count (undefined-effects
                     (str "(ns demo.view (:require [demo.scope :refer [" head "]]))"
                          " (" head " [] (reagent.hooks/use-effect (fn [] js/undefined)))"))))
        "known foreign head does not resolve to core rebinding")))

(deftest effect-undefined-percent-text-is-flagged
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-effect #(do (save [\"%01\" :%value demo/%value]) js/undefined))")))
      "percent prefix in non-symbol text or qualified symbol does not name argument"))

(deftest effect-undefined-let-tail
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-effect (fn [] (let [value 1] (start) js/undefined)) [])")))
      "last body form is reported")
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (let [value 1] js/undefined (start))) [])"))
      "earlier body form is left alone")
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (let [value 1])) [])"))
      "empty body has no undefined result"))

(deftest effect-undefined-let*-tail
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-effect (fn [] (let* [value 1] (start) js/undefined)) [])")))
      "last body form is reported")
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (let* [value 1] js/undefined (start))) [])"))
      "earlier body form is left alone")
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (let* [value 1])) [])"))
      "empty body has no undefined result"))

(deftest effect-undefined-do-tail
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-effect (fn [] (do (start) js/undefined)) [])")))
      "last body form is reported")
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (do js/undefined (start))) [])"))
      "earlier body form is left alone")
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (do )) [])"))
      "empty body has no undefined result"))

(deftest effect-undefined-when-tail
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-effect (fn [] (when ready? (start) js/undefined)) [])")))
      "last body form is reported")
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (when ready? js/undefined (start))) [])"))
      "earlier body form is left alone")
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (when ready?)) [])"))
      "empty body has no undefined result"))

(deftest effect-undefined-when-not-tail
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-effect (fn [] (when-not ready? (start) js/undefined)) [])")))
      "last body form is reported")
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (when-not ready? js/undefined (start))) [])"))
      "earlier body form is left alone")
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (when-not ready?)) [])"))
      "empty body has no undefined result"))

(deftest effect-undefined-when-let-tail
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-effect (fn [] (when-let [value source] (start) js/undefined)) [])")))
      "last body form is reported")
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (when-let [value source] js/undefined (start))) [])"))
      "earlier body form is left alone")
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (when-let [value source])) [])"))
      "empty body has no undefined result"))

(deftest effect-undefined-when-some-tail
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-effect (fn [] (when-some [value source] (start) js/undefined)) [])")))
      "last body form is reported")
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (when-some [value source] js/undefined (start))) [])"))
      "earlier body form is left alone")
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (when-some [value source])) [])"))
      "empty body has no undefined result"))

(deftest effect-undefined-if-branches
  (is (= 2 (count (undefined-effects
                   "(reagent.hooks/use-effect (fn [] (if ready? js/undefined js/undefined)) [])")))
      "both result branches are reported")
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-effect (fn [] (if ready? js/undefined (stop))) [])")))
      "then branch is reported independently")
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-effect (fn [] (if ready? js/undefined)) [])")))
      "absent else is nil and leaves then finding")
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (if js/undefined (start) (stop))) [])"))
      "condition is outside result position")
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (if ready? (start))) [])"))
      "absent else adds no finding"))

(deftest effect-undefined-if-not-branches
  (is (= 2 (count (undefined-effects
                   "(reagent.hooks/use-effect (fn [] (if-not ready? js/undefined js/undefined)) [])")))
      "both result branches are reported")
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-effect (fn [] (if-not ready? js/undefined (stop))) [])")))
      "then branch is reported independently")
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-effect (fn [] (if-not ready? js/undefined)) [])")))
      "absent else is nil and leaves then finding")
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (if-not js/undefined (start) (stop))) [])"))
      "condition is outside result position")
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (if-not ready? (start))) [])"))
      "absent else adds no finding"))

(deftest effect-undefined-if-let-branches
  (is (= 2 (count (undefined-effects
                   "(reagent.hooks/use-effect (fn [] (if-let [value source] js/undefined js/undefined)) [])")))
      "both result branches are reported")
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-effect (fn [] (if-let [value source] js/undefined (stop))) [])")))
      "then branch is reported independently")
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-effect (fn [] (if-let [value source] js/undefined)) [])")))
      "absent else is nil and leaves then finding")
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (if-let [value js/undefined] (start) (stop))) [])"))
      "condition is outside result position")
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (if-let [value source] (start))) [])"))
      "absent else adds no finding"))

(deftest effect-undefined-if-some-branches
  (is (= 2 (count (undefined-effects
                   "(reagent.hooks/use-effect (fn [] (if-some [value source] js/undefined js/undefined)) [])")))
      "both result branches are reported")
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-effect (fn [] (if-some [value source] js/undefined (stop))) [])")))
      "then branch is reported independently")
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-effect (fn [] (if-some [value source] js/undefined)) [])")))
      "absent else is nil and leaves then finding")
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (if-some [value js/undefined] (start) (stop))) [])"))
      "condition is outside result position")
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (if-some [value source] (start))) [])"))
      "absent else adds no finding"))

(deftest effect-undefined-let-binding-is-left-alone
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (let [value js/undefined] value)) [])"))
      "binding initializer is outside result position"))

(deftest effect-undefined-non-core-tails-are-left-alone
  (doseq [head ["let" "when" "when-not" "when-let" "when-some" "if-not" "if-let" "if-some"]
          source [(str "(reagent.hooks/use-effect (fn [] (other/" head " [] js/undefined)) [])")
                  (str "(let [" head " custom]"
                       " (reagent.hooks/use-effect (fn [] (" head " [] js/undefined)) []))")
                  (str "(ns demo.view (:require [demo.flow :refer [" head "]]))"
                       " (reagent.hooks/use-effect (fn [] (" head " [] js/undefined)) [])")]]
    (is (empty? (undefined-effects source))
        "foreign or locally shadowed head has unknown result positions")))

(deftest effect-undefined-resolved-core-tail-is-flagged
  (doseq [[head args] [["let" "[]"] ["let*" "[]"] ["do" ""] ["when" "ready?"] ["when-not" "ready?"]
                       ["when-let" "[value source]"] ["when-some" "[value source]"] ["if" "ready?"]
                       ["if-not" "ready?"] ["if-let" "[value source]"] ["if-some" "[value source]"]]
          prefix ["cljs.core" "clojure.core" "core"]
          import [":require" ":require-macros"]
          :let [source (str "(ns demo.view (" import " [cljs.core :as core]))"
                            " (reagent.hooks/use-effect (fn [] (" prefix "/" head " " args " js/undefined)) [])")]]
    (is (= 1 (count (undefined-effects source)))
        "resolved core head supplies result position")))

(deftest effect-undefined-name-part-in-top-level-is-left-alone
  (doseq [body (concat ["(save undefined)" "(let [undefined (fn [] (stop))] (start))"
                        "'undefined" "[undefined]" "#_undefined (start)"
                        "(save (fn [undefined] undefined))" "^undefined (start)"
                        "(let [{:keys [cleanup/undefined]} {:cleanup/undefined stop!}] (start))"]
                       (map #(str "(save " % ")")
                            [":undefined" "::undefined" ":demo/undefined" "::demo/undefined" "demo/undefined" ":js/undefined"]))
          setup [(str "(fn [] " body " js/undefined)") (str "#(do " body " js/undefined)")]]
    (is (empty? (undefined-effects (str "(reagent.hooks/use-effect " setup " [])")))
        "undefined name part anywhere in body skips whole hook"))
  (doseq [source ["(h/use-effect (fn [] (let [{:keys [cleanup/undefined]} {:cleanup/undefined stop!}] js/undefined)) [])"
                  "(let [undefined stop!] (h/use-effect (fn [] (do js/undefined)) []))"
                  "(let [{:keys [cleanup/undefined]} source] (h/use-effect (fn [] js/undefined) []))"
                  "(defn view [] (save :demo/undefined) (h/use-effect (fn [] js/undefined) []))"
                  "(h/use-effect (fn [] js/undefined) [:demo/undefined])"
                  "^{:demo/undefined true} (h/use-effect (fn [] js/undefined) [])"]]
    (is (empty? (undefined-effects (str "(ns demo.view (:require [reagent.hooks :as h]))" source)))
        "undefined name part outside setup skips whole top-level form"))
  (is (= 1 (count (undefined-effects
                   "(save undefined) (reagent.hooks/use-effect (fn [] (save \"undefined\" js/undefined) js/undefined) [])")))
      "strings and undefined tokens in another top-level form leave finding"))

(deftest effect-undefined-named-reference-name-part-is-left-alone
  (doseq [body ["(js/setup)" "(save [js/setup])" "'js/setup"
                "(let [setup other] (save js/setup))" "(save (fn [] js/setup))"
                "(reset! saved (first (keys #:demo{_/setup true})))"
                "(save :setup)" "(save ::setup)" "(save :demo/setup)" "(save ::demo/setup)"
                "(save demo/setup)" "#_:demo/setup (start)" "^:demo/setup (start)"]]
    (is (empty? (undefined-effects
                 (str "(reagent.hooks/use-effect (fn setup [] " body " js/undefined) [])")))
        "symbol or keyword name part anywhere in body skips named setup")))

(deftest effect-undefined-renamed-core-tails-are-left-alone
  (doseq [[head args] [["let" "[]"] ["let*" "[]"] ["do" ""] ["when" "ready?"] ["when-not" "ready?"]
                       ["when-let" "[value source]"] ["when-some" "[value source]"] ["if" "ready?"]
                       ["if-not" "ready?"] ["if-let" "[value source]"] ["if-some" "[value source]"]]
          import [":require" ":require-macros"]
          refer ["" (str " :refer [" head "]")]]
    (is (empty? (undefined-effects
                 (str "(ns demo.view (" import " [cljs.core" refer " :rename {" head " flow}]))"
                      " (reagent.hooks/use-effect (fn [] (flow " args " js/undefined)) [])")))
        "renamed core head has unknown result positions")))

(deftest effect-undefined-reader-anywhere-in-hook-is-left-alone
  (doseq [setup ["(fn [] (#?(:default consume :cljs when) ready? js/undefined))"
                 "(fn [] (#?@(:cljs [when ready?]) js/undefined))"
                 "(fn [] (save #?(:cljs value :clj other)) js/undefined)"
                 "(fn [] (save #?@(:cljs [value])) js/undefined)"
                 "(fn [] #?(:clj (save value)) js/undefined)"
                 "(fn [] #?@(:cljs []) js/undefined)"
                 "(fn [] #_#?(:cljs value) js/undefined)"
                 "(fn [] '(#?(:cljs value)) js/undefined)"
                 "^#?(:cljs :checked) (fn [] js/undefined)"
                 "#(do (save #?(:cljs value)) js/undefined)"
                 "#(do #?@(:cljs []) js/undefined)"]
          findings [undefined-effects shared-undefined-effects]]
    (is (empty? (findings (str "(reagent.hooks/use-effect " setup " [])")))
        "reader conditional or splice anywhere in setup skips whole hook"))
  (doseq [source ["(#?(:default inspect-effect :cljs h/use-effect) (fn [] (do js/undefined)) [])"
                  "(#?@(:cljs [h/use-effect]) (fn [] js/undefined) [])"
                  "(h/use-effect (fn [] js/undefined) [#?(:cljs value)])"
                  "(h/use-effect (fn [] js/undefined) #?@(:cljs []))"
                  "(h/use-effect (fn [] js/undefined) #?(:clj value))"
                  "(h/use-effect (fn [] js/undefined) #_#?(:cljs value) [])"]
          findings [undefined-effects shared-undefined-effects]]
    (is (empty? (findings (str "(ns demo.view (:require [reagent.hooks :as h]))" source)))
        "reader conditional or splice outside setup skips whole hook"))
  (is (= 1 (count (shared-undefined-effects "(h/use-effect (fn [] js/undefined) [])")))
      "projected file without reader conditional reports explicit setup"))

(deftest effect-undefined-nested-shorthand-branches
  (is (= 2 (count (undefined-effects
                   (str "(ns demo.view (:require [reagent.hooks :as h]))"
                        " (h/use-effect #(do (if ready? js/undefined js/undefined)) [])"))))
      "nested shorthand reports both result branches"))

(deftest effect-undefined-named-fn-self-reference-is-left-alone
  (doseq [body ["(setup)" "(save [setup])" "'setup" "(let [setup other] (start))"]]
    (is (empty? (undefined-effects
                 (str "(reagent.hooks/use-effect (fn setup [] " body " js/undefined) [])")))
        "name token anywhere in body keeps observed return value")))

(deftest effect-undefined-named-fn-name-text-is-flagged
  (is (= 1 (count (undefined-effects
                   "(reagent.hooks/use-effect (fn setup [] (save \"setup\" :other demo/other) js/undefined) [])")))
      "string and different name parts do not reference setup name"))

(deftest effect-undefined-nested-tail-position
  (let [findings (undefined-effects
                  (str "(reagent.hooks/use-effect\n"
                       " (fn setup []\n"
                       "   (let [value source]\n"
                       "     (if value\n"
                       "       (do (start) js/undefined)\n"
                       "       (when ready? js/undefined)))) [])"))]
    (is (= [[5 20] [6 21]] (mapv (juxt :row :col) findings))
        "recursive tails point at each undefined token")))

(deftest effect-undefined-nested-baseline-preserves-hook
  (let [source "(reagent.hooks/use-effect (fn [] (let [] (if ready? js/undefined js/undefined))) [])"
        findings (undefined-effects source)
        formatted (-> source (str/replace "(if" "\n (if") undefined-effects first)
        identity (baseline/issue->identity :effect-returns-undefined (first findings))]
    (is (= {:rule :effect-returns-undefined
            :kind 'reagent.hooks/use-effect
            :file (:file (first findings))
            :form source}
           identity)
        "nested finding retains full hook identity")
    (is (= [identity identity] (mapv #(baseline/issue->identity :effect-returns-undefined %) findings))
        "branch findings share normalized hook identity")
    (is (= identity (baseline/issue->identity :effect-returns-undefined
                                              (assoc formatted :file (:file (first findings)))))
        "nested formatting preserves identity")))

(deftest effect-undefined-nested-non-results-are-left-alone
  (doseq [tail ["[do js/undefined]" "'(do js/undefined)" "(comment js/undefined)"
                "(other/let [] js/undefined)" "(consume js/undefined)" "(-> value (save js/undefined))"]]
    (is (empty? (undefined-effects (str "(reagent.hooks/use-effect (fn [] (let [] " tail ")) [])")))
        "tail walk stops at data or unknown calls")))

(deftest effect-undefined-nested-reader-is-left-alone
  (is (empty? (shared-undefined-effects
               "(reagent.hooks/use-effect (fn [] (let [] (if ready? #?(:cljs js/undefined) nil))) [])"))
      "nested reader conditional preserves undefined result"))

(deftest effect-undefined-nested-nil-fix-is-left-alone
  (is (empty? (undefined-effects
               "(reagent.hooks/use-effect (fn [] (let [] (if ready? (do (start) nil) (stop)))) [])"))
      "nested nil replacement leaves cleanup behavior explicit"))

(def ^:private style-header
  (str "(ns app.views (:require [re-frame.core :as rf] [spade.core :refer [defclass defattrs]] [app.styles :as styles]))\n"
       "(defclass row-style [] {:display :flex})\n"
       "(defattrs row-attrs [] {:display :flex})\n"))

(def ^:private styles-source
  (str "(ns app.styles (:require [spade.core :refer [defclass defattrs]]))\n"
       "(defclass title-style [] {:font-weight 600})\n"
       "(defattrs card-attrs [] {:padding \"8px\"})"))

(defn- misplaced-style-calls
  "Analyze `body` after two style declarations, and return the forms `rule` reports."
  [rule body]
  (->> (temp-project/run-group reagent/group {"app/views.cljs" (str style-header body)
                                              "app/styles.cljs" styles-source})
       :results
       rule
       (mapv :form)))

(deftest defclass-call-in-props-slot-is-reported
  (is (= ["[:div (row-style) \"x\"]"]
         (misplaced-style-calls :defclass-in-props-slot "(defn row [] [:div (row-style) \"x\"])"))
      "class name in props slot"))

(deftest defclass-call-of-another-namespace-in-props-slot-is-reported
  (is (= ["[:span.title (styles/title-style)]"]
         (misplaced-style-calls :defclass-in-props-slot "(defn title [] [:span.title (styles/title-style)])"))
      "alias resolves to defclass"))

(deftest defclass-call-in-fragment-is-reported
  (is (= ["[:<> (row-style)]"]
         (misplaced-style-calls :defclass-in-props-slot "(defn row [] [:<> (row-style)])"))
      "fragment child renders text"))

(deftest defclass-in-props-slot-leaves-other-places-alone
  (doseq [body ["(defn row [] [:div {:class (row-style)} \"x\"])"
                "(defn row [] [:div (row-attrs) \"x\"])"
                "(defn row [] [:div {} (row-style)])"
                "(defn row [row-style] [:div (row-style)])"
                "(defn row [] [row-component (row-style)])"
                "(defn row [] [:div #_(row-style)])"
                "(defn row [] [:div (when ok? (row-style))])"
                "(defn row [] [:div #?(:cljs (row-style))])"
                "(defn row [] (rf/dispatch [:select (row-style)]))"
                "(defn row [] '[:div (row-style)])"
                "(defclass outer [] [:div (row-style)])"]]
    (is (empty? (misplaced-style-calls :defclass-in-props-slot body))
        body)))

(deftest defattrs-call-as-class-value-is-reported
  (is (= ["[:div {:class (row-attrs)} \"x\"]"]
         (misplaced-style-calls :defattrs-in-class "(defn row [] [:div {:class (row-attrs)} \"x\"])"))
      "props map as class value"))

(deftest defattrs-call-as-class-value-among-other-props-is-reported
  (is (= ["[:div {:id \"card\" :class (styles/card-attrs)}]"]
         (misplaced-style-calls :defattrs-in-class "(defn card [] [:div {:id \"card\" :class (styles/card-attrs)}])"))
      "alias resolves to defattrs"))

(deftest defattrs-in-class-leaves-other-places-alone
  (doseq [body ["(defn row [] [:div (row-attrs) \"x\"])"
                "(defn row [] [:div {:class (row-style)} \"x\"])"
                "(defn row [row-attrs] [:div {:class (row-attrs)}])"
                "(defn row [] [:div {:class [(row-attrs)]}])"
                "(defn row [] [:div {(row-attrs) :class}])"
                "(defn row [] #js {:class (row-attrs)})"
                "(defn row [] [:div {:style (row-attrs)}])"
                "(defn row [] [:div {:class #_(row-attrs) \"a\"}])"
                "(defn row [] (rf/dispatch [:select {:class (row-attrs)}]))"
                "(defn row [] [row-component {:class (row-attrs)}])"
                "(defn row [] [:div {} {:class (row-attrs)}])"
                "(defn row [] (merge {:class (row-attrs)} props))"]]
    (is (empty? (misplaced-style-calls :defattrs-in-class body))
        body)))

(deftest style-with-two-kinds-of-declaration-is-left-alone
  (is (empty? (misplaced-style-calls :defclass-in-props-slot
                                     (str "(defattrs row-style [] {:display :grid})\n"
                                          "(defn row [] [:div (row-style)])")))
      "name declared as defclass and defattrs"))

(deftest misplaced-style-call-identity-is-the-call-site
  (let [[finding] (->> (temp-project/run-group reagent/group
                                               {"app/views.cljs" (str style-header "(defn row [] [:div (row-style)])")})
                       :results
                       :defclass-in-props-slot)]
    (is (= {:rule :defclass-in-props-slot
            :tag :app.views/row-style
            :file (:file finding)
            :form "[:div (row-style)]"}
           (baseline/issue->identity :defclass-in-props-slot finding))
        "identity names style and site")))

(deftest two-calls-in-identical-props-maps-have-two-identities
  (let [findings (->> (temp-project/run-group reagent/group
                                              {"app/views.cljs" (str style-header
                                                                     "(defn a [] [:div {:class (row-attrs)} \"a\"])\n"
                                                                     "(defn b [] [:span {:class (row-attrs)} \"b\"])")})
                      :results
                      :defattrs-in-class)]
    (is (= 2 (->> findings
                  (map #(baseline/issue->identity :defattrs-in-class %))
                  set
                  count))
        "each element keys its own finding")))

(deftest function-beside-commented-defclass-is-left-alone
  (is (empty? (misplaced-style-calls :defclass-in-props-slot
                                     (str "(comment (defclass title [] {:a 1}))\n"
                                          "(defn title [] {:class \"t\"})\n"
                                          "(defn view [] [:div (title)])")))
      "commented defclass gives no kind"))

(deftest defclass-beside-discarded-defattrs-is-reported
  (is (= ["[:div (row-style)]"]
         (misplaced-style-calls :defclass-in-props-slot
                                (str "#_(defattrs row-style [] {:a 1})\n"
                                     "(defn view [] [:div (row-style)])")))
      "discarded defattrs gives no second kind"))
