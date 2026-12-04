(ns cljs-patrol.platform-bindings-test
  (:require
   [cljs-patrol.groups.idioms :as idioms]
   [cljs-patrol.groups.tests :as tests]
   [cljs-patrol.heads :as heads]
   [cljs-patrol.hiccup :as hiccup]
   [cljs-patrol.parser :as parser]
   [cljs-patrol.temp-project :as project]
   [clojure.test :refer [deftest is]]
   [rewrite-clj.zip :as z]))

(def ^:private test-ns
  "(ns app (:require #?(:clj [clojure.test :refer [is]] :cljs [cljs.test :refer [is]]))) ")

(defn- assertions [body]
  (get-in (project/run-group (tests/make-group nil true) {"app.cljc" (str test-ns body)})
          [:results :assertion-message-inline]))

(defn- probe [body platform]
  (let [start (z/of-string (str test-ns body))
        loc (->> (z/of-node* (z/root start))
                 parser/descendant-locs
                 (filter #(and (= :list (z/tag %))
                               (= "probe" (some-> % z/down parser/raw))
                               (parser/active-branch? #{(str ":" (name platform))} %)))
                 first)
        info (get-in (parser/find-ns-info start) [:platform-ns-info platform])]
    (hiccup/lexically-bound-value loc "is" info)))

(deftest assertion-splice-bindings-use-active-platform
  (doseq [[body expected]
          [["(let [#?@(:cljs [is identity])] #?(:clj (is true \"m\")))" 1]
           ["(let [#?@(:clj [is identity])] #?(:cljs (is true \"m\")))" 1]
           ["(let [#?@(:clj [is identity])] #?(:clj (is true \"m\")))" 0]
           ["(let [#?@(:cljs [is identity])] #?(:cljs (is true \"m\")))" 0]
           ["(let [#?@(:clj [] :default [is identity])] #?(:clj (is true \"m\")))" 1]
           ["(let [#?@(:clj [] :default [is identity])] #?(:cljs (is true \"m\")))" 0]]]
    (is (= expected (count (assertions body)))
        "splice binds only on selected platform")))

(deftest assertion-conditional-binding-names-use-active-platform
  (is (= 1 (count (assertions "(let [#?(:cljs is :clj other) identity] #?(:clj (is true \"m\") :cljs (is true \"m\")))")))
      "conditional name shadows only its platform"))

(deftest assertion-destructuring-bindings-use-active-platform
  (is (= 1 (count (assertions "(let [{:keys [#?(:cljs is :clj other)]} {}] #?(:clj (is true \"m\") :cljs (is true \"m\")))")))
      "destructured name shadows only its platform"))

(deftest assertion-parameter-bindings-use-active-platform
  (is (= 1 (count (assertions "(fn [#?@(:cljs [is])] #?(:clj (is true \"m\") :cljs (is true \"m\")))")))
      "parameter splice shadows only its platform"))

(deftest assertion-conditional-parameter-vectors-use-active-platform
  (is (= 1 (count (assertions "(fn #?(:clj [] :cljs [is]) #?(:clj (is true \"m\") :cljs (is true \"m\")))")))
      "conditional parameter vector shadows only its platform"))

(deftest assertion-multiple-arities-use-active-platform
  (is (= 1 (count (assertions "(fn (#?(:clj [] :cljs [is]) #?(:clj (is true \"m\") :cljs (is true \"m\"))))")))
      "arity parameters shadow only their platform"))

(deftest assertion-letfn-bindings-use-active-platform
  (is (= 1 (count (assertions "(letfn [#?@(:cljs [(is [x message] x)])] #?(:clj (is true \"m\") :cljs (is true \"m\")))")))
      "letfn splice shadows only its platform"))

(deftest assertion-comprehension-bindings-use-active-platform
  (is (= 1 (count (assertions "(for [x [] :let [#?@(:cljs [is identity])]] #?(:clj (is true \"m\") :cljs (is true \"m\")))")))
      "comprehension let shadows only its platform"))

(deftest assertion-nested-binding-splices-use-active-platform
  (is (= 1 (count (assertions "(let [#?@(:clj [#?@(:cljs [is identity])] :cljs [is identity])] #?(:clj (is true \"m\") :cljs (is true \"m\")))")))
      "nested splices keep platform isolation"))

(deftest lexical-initializers-use-active-platform
  (doseq [[platform expected] [[:clj "clojure.core/identity"] [:cljs "cljs.core/identity"]]]
    (is (= expected (z/string (probe "(let [#?@(:clj [is clojure.core/identity] :cljs [is cljs.core/identity])] (probe))" platform)))
        "initializer comes from selected platform")))

(deftest lexical-binding-cuts-use-active-platform
  (doseq [platform [:clj :cljs]]
    (is (= "outer" (z/string (probe "(let [is outer] (let [#?@(:clj [is (probe)] :cljs [is (probe)])] is))" platform)))
        "initializer sees enclosing binding")))

(deftest lexical-destructuring-defaults-use-active-platform
  (is (= "outer" (z/string (probe "(let [is outer] (fn [{:keys [#?(:cljs is :clj other) x] :or {x (probe)}}] x))" :clj)))
      "inactive destructured name leaves outer binding visible")
  (is (= ::hiccup/shadowed (probe "(let [is outer] (fn [{:keys [#?(:cljs is :clj other) x] :or {x (probe)}}] x))" :cljs))
      "preceding active parameter shadows outer binding"))

(deftest core-head-bindings-use-active-platform
  (let [source "(ns app) (let [#?@(:cljs [not identity])] #?(:clj (not (= x y)) :cljs (not (= x y))))"
        start (z/of-string source)
        info (parser/find-ns-info start)
        calls (filter #(and (= :list (z/tag %)) (= "not" (some-> % z/down parser/raw)))
                      (parser/descendant-locs (z/of-node* (z/root start))))]
    (is (= ['cljs.core/not 'not] (mapv #(heads/resolve-head % info) calls))
        "full head resolution uses platform binding names")
    (is (= ['cljs.core/not nil] (mapv #(heads/resolve-head % info #{'cljs.core/not}) calls))
        "candidate resolution uses platform binding names")
    (is (= 1 (count (get-in (project/run-group (idioms/make-group nil true) {"app.cljc" source})
                            [:results :negated-equality])))
        "rewrite remains available on unbound platform")))

(deftest shared-core-head-requires-binding-agreement
  (is (empty? (get-in (project/run-group (idioms/make-group nil true)
                                         {"app.cljc" "(ns app) (let [#?@(:cljs [not identity])] (not (= x y)))"})
                      [:results :negated-equality]))
      "shared head stays unchanged when one platform binds it"))

(deftest macro-head-bindings-use-active-platform
  (is (= 0 (count (get-in (project/run-group tests/group
                                             {"app.cljc" "(ns app (:require-macros [sample.macros :refer [inspect]])) (let [#?@(:clj [inspect identity])] #?(:cljs (inspect ^js value)))"})
                          [:results :js-hint-in-test])))
      "opposite platform binding does not shadow macro"))

(deftest lexical-conditional-binding-vector-keeps-initializer-scope
  (doseq [platform [:clj :cljs]]
    (is (= "outer" (z/string (probe "(let [is outer] (let #?(:clj [is (probe)] :cljs [is (probe)]) is))" platform)))
        "conditional binding vector keeps new name out of initializer")))

(deftest assertion-unknown-function-parameters-use-active-platform
  (is (= 1 (count (assertions "(defwidget [#?@(:cljs [is])] #?(:clj (is true \"m\") :cljs (is true \"m\")))")))
      "function-like macro parameters shadow only their platform"))

(deftest assertion-nested-conditional-binding-names-use-active-platform
  (is (= 1 (count (assertions "(let [#?(:clj #?(:clj other :cljs is) :cljs is) identity] #?(:clj (is true \"m\") :cljs (is true \"m\")))")))
      "nested conditional name binds only its selected platform"))

(deftest assertion-catch-bindings-use-active-platform
  (is (= 1 (count (assertions "(try (catch Exception #?(:clj is :cljs other) #?(:clj (is true \"m\") :cljs (is true \"m\"))))")))
      "catch name shadows selected reader body only on its platform"))

(deftest lexical-conditional-destructuring-defaults-use-active-platform
  (is (= "outer" (z/string (probe "(let [is outer] (fn [#?(:clj {:keys [other x] :or {x (probe)}} :cljs {:keys [is x] :or {x (probe)}})] x))" :clj)))
      "inactive conditional destructuring name leaves outer binding visible")
  (is (= ::hiccup/shadowed (probe "(let [is outer] (fn [#?(:clj {:keys [other x] :or {x (probe)}} :cljs {:keys [is x] :or {x (probe)}})] x))" :cljs))
      "preceding conditional destructuring name shadows outer binding"))

(deftest constructed-attrs-head-bindings-use-active-platform
  (let [start (z/of-string "(ns app) (let [#?@(:cljs [merge identity])] #?(:clj (merge {:class \"x\"}) :cljs (merge {:class \"x\"})))")
        calls (filter #(and (= :list (z/tag %)) (= "merge" (some-> % z/down parser/raw)))
                      (parser/descendant-locs (z/of-node* (z/root start))))]
    (is (= [true nil] (mapv #(some-> % hiccup/construction-attrs :complete?) calls))
        "attribute constructor resolves with binding lookup for same platform")))

(deftest imported-threading-head-bindings-use-active-platform
  (is (= 1 (count (get-in (project/run-group (idioms/make-group nil true)
                                             {"app.cljc" "(ns app (:require [clojure.core :refer [map] :rename {map collect}])) (let [#?@(:cljs [collect identity])] #?(:clj (collect f (filter p (sort xs)))))"})
                          [:results :nested-call-chain])))
      "opposite platform binding leaves imported threading head available"))

(deftest shared-local-binding-lookup-keeps-platform-disagreement
  (let [start (z/of-string "(ns app) (let [#?@(:cljs [local identity])] (local value))")
        call (-> start z/right z/down z/rightmost)
        info (parser/find-ns-info start)]
    (is (heads/locally-bound? call "local" info)
        "shared head has local binding on one active platform")
    (is (not (heads/locally-bound? call "absent" info))
        "unbound name stays unbound across platforms")))

(deftest lexical-mixed-data-vector-does-not-bind
  (is (= "outer" (z/string (probe "(let [is outer] (defwidget [is :data] (probe)))" :clj)))
      "mixed data vector passed to macro leaves outer binding visible"))

(deftest re-frame-call-binding-lookup-uses-cljs-context
  (let [start (z/of-string "(ns app (:require [re-frame.core :refer [dispatch]] #?(:cljs [reagent.core :refer [with-let] :rename {with-let hold}] :clj [sample.hold :refer [hold]]))) (hold [dispatch identity] (dispatch [:img {:src \"x\"}]))")
        image (->> (z/of-node* (z/root start))
                   parser/descendant-locs
                   (filter #(and (= :vector (z/tag %)) (= ":img" (some-> % z/down parser/raw))))
                   first)]
    (is (not (hiccup/re-frame-vector? image (parser/find-ns-info start)))
        "cljs with-let binding shadows dispatch despite different clj import")))
