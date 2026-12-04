(ns cljs-patrol.scope-resolution-test
  (:require
   [cljs-patrol.groups.idioms :as idioms]
   [cljs-patrol.groups.react-testing-library-cljs :as rtl]
   [cljs-patrol.groups.reagent :as reagent]
   [cljs-patrol.groups.spade :as spade]
   [cljs-patrol.groups.tests :as tests]
   [cljs-patrol.heads :as heads]
   [cljs-patrol.parser :as parser]
   [cljs-patrol.temp-project :as project]
   [clojure.test :refer [deftest is]]
   [rewrite-clj.zip :as z]))

(defn- resolved-calls [body]
  (let [start (z/of-string (str "(ns app (:require [reagent.core :refer [atom]])) " body))
        info (parser/find-ns-info start)]
    (for [loc (parser/descendant-locs (z/of-node* (z/root start)))
          :when (and (= :list (z/tag loc)) (= "atom" (some-> loc z/down parser/raw)))]
      [(heads/resolve-head loc info)
       (heads/resolve-head loc info #{'reagent.core/atom})])))

(deftest binding-shadows-import-in-body-but-not-own-initializer
  (is (= [['reagent.core/atom 'reagent.core/atom] ['atom nil]]
         (resolved-calls "(let [atom (atom 0)] (atom 1))"))
      "own initializer sees import and body sees local"))

(deftest later-binding-does-not-shadow-earlier-initializer
  (is (= [['reagent.core/atom 'reagent.core/atom]]
         (resolved-calls "(let [value (atom 0) atom identity] value)"))
      "later binding has no scope in earlier initializer"))

(deftest preceding-binding-shadows-import-in-later-initializer
  (is (= [['atom nil]]
         (resolved-calls "(let [atom identity value (atom 0)] value)"))
      "preceding binding reaches later initializer"))

(deftest parameter-shadows-import-in-function-body
  (is (= [['atom nil]] (resolved-calls "(fn [atom] (atom 0))"))
      "parameter reaches function body"))

(deftest parameter-in-other-arity-does-not-shadow-import
  (is (= [['reagent.core/atom 'reagent.core/atom] ['atom nil]]
         (resolved-calls "(fn ([] (atom 0)) ([atom] (atom 1)))"))
      "parameter stays in its arity"))

(deftest letfn-name-shadows-import-in-all-functions
  (is (= [['atom nil] ['atom nil] ['atom nil] ['atom nil]]
         (resolved-calls "(letfn [(before [] (atom 0)) (atom [x] (atom x)) (after [] (atom 1))] before)"))
      "mutually recursive names reach preceding and following functions"))

(deftest letfn-parameter-does-not-shadow-import-in-sibling-function
  (is (= [['reagent.core/atom 'reagent.core/atom]]
         (resolved-calls "(letfn [(before [atom] atom) (after [] (atom 0))] after)"))
      "function parameter stays in its own function"))

(deftest reagent-atom-in-own-initializer-keeps-controlled-input-local
  (is (empty? (get-in (project/run-group
                       reagent/group
                       {"app.cljs" "(ns app (:require [reagent.core :refer [atom]] [re-frame.core :as rf]))
(let [atom (atom \"\")] [:input {:value @atom :on-change #(rf/dispatch [::text %])}])"})
                      [:results :controlled-input-dispatch]))
      "reagent atom initializer keeps local state recognized"))

(deftest imported-threading-head-in-own-initializer-remains-project-function
  (is (= 1 (count (get-in (project/run-group
                           (idioms/make-group nil true)
                           {"helpers.cljs" "(ns helpers) (defn clean [xs] xs)"
                            "app.cljs" "(ns app (:require [helpers :refer [clean]]))
(let [clean (first (sort (clean xs)))] clean)"})
                          [:results :nested-call-chain])))
      "imported project function is available before local binding"))

(deftest style-in-own-initializer-counts-as-imported-usage
  (is (empty? (get-in (project/run-group
                       spade/group
                       {"styles.cljs" "(ns styles (:require [spade.core :refer [defclass]])) (defclass box [] {})"
                        "app.cljs" "(ns app (:require [styles :refer [box]])) (let [box (box)] [:div {:class box}])"})
                      [:results :unused-styles]))
      "style initializer calls imported style"))

(deftest test-macro-in-own-initializer-keeps-macro-role
  (is (empty? (get-in (project/run-group
                       tests/group
                       {"app.cljs" "(ns app (:require-macros [sample.macros :refer [inspect]])) (let [inspect (inspect ^js value)] inspect)"})
                      [:results :js-hint-in-test]))
      "macro call remains macro before new binding enters scope"))

(deftest assertion-in-own-initializer-keeps-test-role
  (is (= 1 (count (get-in (project/run-group
                           (tests/make-group nil true)
                           {"app.clj" "(ns app (:require [clojure.test :refer [is]])) (let [is (is true \"message\")] (is true \"local\"))"})
                          [:results :assertion-message-inline])))
      "only initializer calls imported assertion"))

(deftest query-in-own-initializer-keeps-library-role
  (is (= 1 (count (get-in (project/run-group
                           rtl/group
                           {"app.cljs" "(ns app (:require [react-testing-library-cljs.screen :refer [get-by-test-id]]))
(let [get-by-test-id (get-by-test-id \"save\")] get-by-test-id)
[:button {:data-testid \"save\"} \"Save\"]"})
                          [:results :test-id-query-on-role])))
      "query initializer resolves imported lookup"))

(deftest shared-definition-uses-each-platform-namespace
  (let [findings (get-in (project/run-group
                          (idioms/make-group nil true)
                          {"app.cljc" "(ns #?(:clj app.server :cljs app.client))
(defn clean [xs] xs)
#?(:clj (first (sort (clean xs))) :cljs (last (sort (clean xs))))"})
                         [:results :nested-call-chain])]
    (is (= 2 (count findings))
        "both platform calls find shared function definition")
    (is (= #{"(-> xs clean sort first)" "(-> xs clean sort last)"} (set (map :rewrite findings)))
        "each platform retains project function in threaded chain")))

(defn- declarations [source]
  (for [loc (parser/descendant-locs (z/of-node* (z/root (z/of-string source))))
        :when (= "local" (parser/raw loc))]
    (heads/binding-declaration? loc)))

(deftest binding-declaration-excludes-initializer-and-body-references
  (is (= [true false false] (declarations "(let [local (local)] (local))"))
      "binding name declares while initializer and body refer"))

(deftest vector-destructuring-declares-nested-name
  (is (= [true false] (declarations "(let [[local] values] local)"))
      "nested vector name declares local"))

(deftest keyed-destructuring-declaration-excludes-defaults
  (doseq [key [":keys" ":syms" ":strs" ":app/keys"]]
    (is (= [true false false false]
           (declarations (str "(let [{" key " [^String local] :or {local (local)}} value] local)")))
        "keyed name declares while defaults and body refer")))

(deftest explicit-map-destructuring-excludes-lookup-values
  (is (= [true false false]
         (declarations "(let [{local [local]} value] local)"))
      "explicit map key declares while lookup vector stays data"))

(deftest map-as-binding-declares-name
  (is (= [true false] (declarations "(let [{:as local} value] local)"))
      "as binding declares local"))

(deftest comprehension-declarations-exclude-modifier-initializer
  (is (= [true true false false]
         (declarations "(for [local values :let [local (local)]] (local))"))
      "comprehension and modifier binding names declare locals"))

(deftest letfn-declaration-excludes-function-calls
  (is (= [true false false] (declarations "(letfn [(local [] (local))] (local))"))
      "function name declares while recursive calls refer"))

(deftest parameter-declaration-excludes-body-reference
  (is (= [true false] (declarations "(fn [local] (local))"))
      "parameter declares while body refers"))

(deftest symbol-binding-declaration-excludes-body-reference
  (is (= [true false] (declarations "(as-> value local (local))"))
      "symbol binding declares while body refers"))

(deftest redefined-name-declaration-excludes-initializer-reference
  (is (= [true false false] (declarations "(with-redefs [local (local)] (local))"))
      "redefinition name declares while initializer and body refer"))

(deftest qualified-query-redefinition-keeps-initializer-outside-body-scope
  (is (= 1 (count (get-in (project/run-group
                           rtl/group
                           {"app.cljs" "(ns app (:require [react-testing-library-cljs.screen :as screen]))
(with-redefs [screen/get-by-test-id (screen/get-by-test-id \"save\")]
  (screen/get-by-test-id \"save\"))
[:button {:data-testid \"save\"} \"Save\"]"})
                          [:results :test-id-query-on-role])))
      "qualified redefinition suppresses body lookup and preserves initializer lookup"))

(deftest var-value-vector-keeps-symbol-reference
  (is (= [false] (declarations "(def value [local])"))
      "var value is no parameter vector"))

(deftest macro-data-vector-keeps-symbol-reference
  (is (= [false] (declarations "(defwidget [local :data])"))
      "mixed data vector is no parameter vector"))

(deftest are-template-binding-does-not-shadow-import-in-data-rows
  (is (= [['atom nil] ['reagent.core/atom 'reagent.core/atom]]
         (resolved-calls "(are [atom] (atom 0) (atom 1))"))
      "template local reaches expression while data row sees import"))

(deftest are-template-declaration-excludes-data-reference
  (is (= [true false false] (declarations "(are [local] (local) (local))"))
      "template name declares while expression and data row refer"))

(deftest method-parameter-does-not-shadow-import-in-dispatch-value
  (is (= [['reagent.core/atom 'reagent.core/atom] ['atom nil]]
         (resolved-calls "(defmethod render (atom 0) [atom] (atom 1))"))
      "method parameter reaches body while dispatch value sees import"))

(deftest function-parameter-does-not-shadow-import-in-preceding-mixin
  (is (= [['reagent.core/atom 'reagent.core/atom] ['atom nil]]
         (resolved-calls "(defwidget view (atom 0) [atom] (atom 1))"))
      "parameter reaches body while preceding expression sees import"))
