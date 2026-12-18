(ns cljs-patrol.groups.react-testing-library-cljs-test
  (:require
   [cljs-patrol.groups.react-testing-library-cljs :as react-testing-library-cljs]
   [cljs-patrol.temp-project :as temp-project]
   [clojure.test :refer [deftest is]]))

(defn- selector-findings
  ([files] (selector-findings nil files))
  ([test-paths files]
   (get-in (temp-project/run-group (react-testing-library-cljs/make-group nil test-paths) files)
           [:results :test-id-selector])))

(defn- selector-forms [source]
  (mapv :form (selector-findings {"src/app/crate.cljs" source})))

(deftest style-selector-is-reported
  (is (= ["\"svg[data-testid='crate-icon']\""]
         (selector-forms "(ns app.crate (:require [spade.core :refer [defclass]]))
(defclass crate-icon-style []
  [\"svg[data-testid='crate-icon']\" {:color :inherit}])"))
      "style selector on test id"))

(deftest lookup-selector-is-reported
  (is (= ["\"[data-testid=crate-menu]\""]
         (selector-forms "(ns app.crate)
(defn focus-crate-menu! []
  (some-> (.querySelector js/document \"[data-testid=crate-menu]\") .focus))"))
      "unquoted lookup selector"))

(deftest str-fragment-is-reported
  (is (= ["\"[data-testid='crate-cell-\""]
         (selector-forms "(ns app.crate)
(defn crate-cell-selector [crate-id]
  (str \"[data-testid='crate-cell-\" crate-id \"']\"))"))
      "open fragment of built selector"))

(deftest any-operator-and-case-is-reported
  (is (= ["\"[data-testid^=crate]\"" "\"[DATA-TESTID]\"" "\"[ data-testid~='crate']\""]
         (selector-forms "(ns app.crate)
(def prefix \"[data-testid^=crate]\")
(def upper \"[DATA-TESTID]\")
(def spaced \"[ data-testid~='crate']\")"))
      "every operator and case"))

(deftest finding-names-enclosing-definition
  (is (= [{:kw 'crate-row-selector
           :row 2}]
         (->> (selector-findings {"src/app/crate.cljs" "(ns app.crate)
(def crate-row-selector \"[data-testid='crate-row'] textarea\")"})
              (mapv #(select-keys % [:kw :row]))))
      "definition name and row"))

(deftest test-file-by-name-is-left-alone
  (is (empty? (selector-findings {"test/app/crate_test.cljs" "(ns app.crate-test)
(defn row [] (.querySelector js/document \"[data-testid=crate-row]\"))"}))
      "test namespace may select by test id"))

(deftest test-file-by-configured-path-is-left-alone
  (is (empty? (selector-findings ["spec"] {"spec/app/crate_spec.cljs" "(ns app.crate-spec)
(defn row [] (.querySelector js/document \"[data-testid=crate-row]\"))"}))
      "configured test path may select by test id"))

(deftest configured-paths-replace-name-convention
  (is (= 1 (count (selector-findings ["spec"] {"src/app/crate_test.cljs" "(ns app.crate-test)
(defn row [] (.querySelector js/document \"[data-testid=crate-row]\"))"})))
      "configured paths decide test code"))

(deftest docstring-is-left-alone
  (is (empty? (selector-forms "(ns app.crate)
(defn focus-crate-row!
  \"Focus the row that `[data-testid=crate-row]` would find.\"
  [row]
  (.focus row))"))
      "docstring may name selector"))

(deftest namespace-docstring-is-left-alone
  (is (empty? (selector-forms "(ns app.crate
  \"Rows that `[data-testid=crate-row]` would find.\")"))
      "namespace docstring may name selector"))

(deftest only-string-of-definition-is-reported
  (is (= ["\"[data-testid=crate-row]\""]
         (selector-forms "(ns app.crate)
(def crate-row \"[data-testid=crate-row]\")"))
      "definition value is no docstring"))

(deftest function-returning-selector-is-reported
  (is (= ["\"[data-testid=crate-row]\""]
         (selector-forms "(ns app.crate)
(defn crate-row-selector [] \"[data-testid=crate-row]\")"))
      "string after parameters is no docstring"))

(deftest test-id-prop-is-left-alone
  (is (empty? (selector-forms "(ns app.crate)
(defn crate-row [{:keys [data-testid]}]
  [:div {:data-testid data-testid}
   [:span {:data-testid \"crate-label\"}]])
(defn crate-id [el] (.getAttribute el \"data-testid\"))"))
      "prop, destructuring and attribute name"))

(deftest discarded-form-is-left-alone
  (is (empty? (selector-forms "(ns app.crate)
#_(def crate-row \"[data-testid=crate-row]\")"))
      "discarded selector"))
