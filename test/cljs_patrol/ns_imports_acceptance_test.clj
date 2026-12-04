(ns cljs-patrol.ns-imports-acceptance-test
  (:require
   [cljs-patrol.groups.reagent :as reagent]
   [cljs-patrol.groups.tests :as tests]
   [cljs-patrol.temp-project :as temp-project]
   [clojure.string :as str]
   [clojure.test :refer [deftest is]]))

(defn- test-counts [source extension]
  (let [{:keys [results errors]}
        (temp-project/run-group (tests/make-group nil true) {(str "app/check." extension) source})]
    (is (not (str/includes? errors "WARN"))
        "source reads without warnings")
    (mapv #(count (get results %))
          [:deftest-leading-article :assertion-message-inline :conditional-assertion])))

(deftest discarded-is-definition-keeps-assertion-findings
  (is (= [0 1 0]
         (test-counts "(ns app.check (:require [clojure.string :as str]
   [clojure.test :refer [is]]))
#_(defn is [x] x)
(is true \"message\")" "clj"))
      "discarded definition does not hide assertion message"))

(deftest discarded-atom-definition-keeps-local-state
  (let [{:keys [results errors]}
        (temp-project/run-group reagent/group
                                {"app/views.cljs"
                                 "(ns app.views (:require [reagent.core :refer [atom]] [re-frame.core :as events]))
#_(defn atom [x] x)
(let [draft (atom \"\")]
  [:input {:value @draft :on-change #(events/dispatch [::text %])}])"})]
    (is (not (str/includes? errors "WARN"))
        "source reads without warnings")
    (is (empty? (:controlled-input-dispatch results))
        "referred atom supplies local state")))

(deftest conditional-namespace-slot-keeps-test-alias
  (is (= [1 1 0]
         (test-counts "(ns app.check (:require [#?(:clj clojure.test :cljs cljs.test) :as t]))
(t/deftest the-check (t/is true \"message\"))" "cljc"))
      "conditional namespace keeps alias options"))

(deftest conditional-alias-keeps-clj-test-findings
  (is (= [1 1 0]
         (test-counts "(ns app.check (:require #?(:clj [clojure.test :as t] :cljs [my.test :as t])))
#?(:clj (t/deftest the-check (t/is true \"message\")))" "cljc"))
      "clj alias supplies test macros"))

(deftest use-macros-keeps-three-test-imports
  (is (= [1 1 1]
         (test-counts "(ns app.check (:use-macros [cljs.test :only [deftest is testing]]))
(deftest the-check (testing \"context\" (is true \"message\") (when ready (is true))))" "cljs"))
      "macro imports keep test name message and conditional findings"))

(deftest renamed-use-keeps-local-state
  (let [{:keys [results errors]}
        (temp-project/run-group reagent/group
                                {"app/views.cljs"
                                 "(ns app.views (:use [reagent.core :only [atom] :rename {atom ratom}])
  (:require [re-frame.core :as events]))
(let [draft (ratom \"\")]
  [:input {:value @draft :on-change #(events/dispatch [::text %])}])"})]
    (is (not (str/includes? errors "WARN"))
        "source reads without warnings")
    (is (empty? (:controlled-input-dispatch results))
        "renamed reagent atom supplies local state")))

(deftest conditional-refers-keep-clj-test-findings
  (is (= [1 1 0]
         (test-counts "(ns app.check
  (:require #?(:clj [clojure.string :as str]
   [clojure.test :refer [deftest is]] :cljs [my.test :refer [deftest is]])))
#?(:clj (deftest the-check (is true \"message\")))" "cljc"))
      "clj refers supply test macros"))

(deftest macro-alias-keeps-test-findings-over-regular-alias
  (is (= [1 1 0]
         (test-counts "(ns app.check (:require [my.test :as t]) (:require-macros [cljs.test :as t]))
(t/deftest the-check (t/is true \"message\"))" "cljs"))
      "macro alias supplies test macros"))

(deftest nested-splice-keeps-clj-test-alias
  (is (= [1 1 0]
         (test-counts "(ns app.check (:require #?@(:clj #?(:bb [] :default [[clojure.test :as ct]]))))
#?(:clj (ct/deftest the-check (ct/is true \"message\")))" "cljc"))
      "nested default splice supplies clj alias"))
