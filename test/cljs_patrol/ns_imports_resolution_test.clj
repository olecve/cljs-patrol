(ns cljs-patrol.ns-imports-resolution-test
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

(deftest lexical-bindings-precede-imports
  (doseq [clause ["(:require [reagent.core :refer [atom]])"
                  "(:require [reagent.core :refer [atom] :rename {atom ratom}])"
                  "(:require-macros [reagent.core :refer [atom] :rename {atom ratom}])"
                  "(:require [reagent.core :refer-macros [atom] :rename {atom ratom}])"
                  "(:use [reagent.core])"]
          :let [written (if (re-find #"ratom" clause) "ratom" "atom")
                source (str "(ns app " clause ") (let [" written " cljs.core/atom] (" written " 0))")
                start (z/of-string source)
                loc (-> start z/right z/down z/rightmost)
                info (parser/find-ns-info start)]]
    (is (= (symbol written) (heads/resolve-head loc info))
        "local head stays unqualified")
    (is (nil? (heads/resolve-head loc info #{'reagent.core/atom}))
        "candidate import cannot bypass lexical binding")
    (is (nil? (heads/resolve-head loc info #{'reagent.core/atom} #{written}))
        "caller binding lookup precedes import"))
  (let [start (z/of-string "(ns app (:require [clojure.core :refer [map] :rename {map collect}]))
(let [collect f] (collect g xs))")
        loc (-> start z/right z/down z/rightmost)]
    (is (nil? (heads/resolve-head loc (parser/find-ns-info start) #{'cljs.core/map}))
        "normalized core candidate cannot bypass renamed local"))
  (doseq [[clause written] [["[reagent.core :refer [atom]]" "atom"]
                            ["[reagent.core :refer [atom] :rename {atom ratom}]" "ratom"]]]
    (is (= 1 (count (get-in (project/run-group
                             reagent/group
                             {"app.cljs" (str "(ns app (:require " clause " [re-frame.core :as events]))"
                                              " (let [" written " cljs.core/atom draft (" written " \"\")]"
                                              " [:input {:value @draft :on-change #(events/dispatch [::text %])}])")})
                            [:results :controlled-input-dispatch])))
        "ordinary local atom keeps controlled input finding"))
  (is (empty? (get-in (project/run-group
                       (idioms/make-group nil true)
                       {"app.clj" "(ns app (:require [clojure.core :refer [not] :rename {not negate}]))
(let [negate identity] (negate (= x y)))"})
                      [:results :negated-equality]))
      "local renamed core head cannot trigger rewrite")
  (is (empty? (get-in (project/run-group
                       (idioms/make-group nil true)
                       {"app.clj" "(ns app (:require [clojure.core :refer [not]]))
(let [not identity] (not (= x y)))"})
                      [:results :negated-equality]))
      "local same-name core import cannot trigger rewrite")
  (is (empty? (get-in (project/run-group
                       (tests/make-group nil true)
                       {"app_test.clj" "(ns app-test (:require [clojure.test :refer [is] :rename {is check}]))
(let [check f] (check true \"message\"))"})
                      [:results :assertion-message-inline]))
      "local renamed assertion has no test role")
  (doseq [[call expected] [["(examine ^js value)" 0]
                           ["(let [examine f] (examine ^js value))" 1]
                           ["(let [inspect f] (macros/inspect ^js value))" 0]]]
    (is (= expected (count (get-in (project/run-group
                                    tests/group
                                    {"app_test.cljs" (str "(ns app-test (:require-macros [sample.macros :as macros"
                                                          " :refer [inspect] :rename {inspect examine}])) " call)})
                                   [:results :js-hint-in-test])))
        "local macro name is a function while qualified macro keeps its identity"))
  (doseq [[call expected] [["(find-node \"save\")" 1]
                           ["(let [find-node f] (find-node \"save\"))" 0]
                           ["(let [get-by-test-id f] (screen/get-by-test-id \"save\"))" 1]]]
    (is (= expected (count (get-in (project/run-group
                                    rtl/group
                                    {"app_test.cljs" (str "(ns app-test (:require [react-testing-library-cljs.screen"
                                                          " :as screen :refer [get-by-test-id] :rename {get-by-test-id find-node}])) "
                                                          call " [:button {:data-testid \"save\"} \"Save\"]")})
                                   [:results :test-id-query-on-role])))
        "query resolves through import only when no local binds it"))
  (is (= 1 (count (get-in (project/run-group
                           spade/group
                           {"styles.cljs" "(ns styles (:require [spade.core :refer [defclass]])) (defclass box [] {})"
                            "app.cljs" "(ns app (:require [styles :refer [box]])) (let [box f] [:div (box)])"})
                          [:results :unused-styles])))
      "local style call does not use imported style"))

(deftest style-calls-in-var-values
  (doseq [ext ["cljs" "cljc"]
          definition ["def" "defonce"]
          style-macro ["defattrs" "defclass"]]
    (let [result (project/run-group
                  spade/group
                  {(str "app." ext)
                   (str "(ns app (:require [spade.core :refer [" style-macro "]]))\n"
                        "(def heading \"Notes\")\n"
                        "(" style-macro " panel [] {})\n"
                        "(" definition " content [:div (panel) [:p heading]])")})]
      (is (empty? (get-in result [:results :unused-styles]))
          "hiccup in a var value does not bind the symbols it uses")))
  (doseq [body ["(defn view [panel] [:div (panel)])"
                "(def content (let [panel identity] [:div (panel)]))"
                "(defonce content (let [panel identity] [:div (panel)]))"]]
    (is (= 1 (count (get-in (project/run-group
                             spade/group
                             {"app.cljs" (str "(ns app (:require [spade.core :refer [defattrs]]))"
                                              " (defattrs panel [] {}) " body)})
                            [:results :unused-styles])))
        "real parameters and locals still shadow style names")))

(deftest platform-namespace-names-preserve-core-identity
  (let [start (z/of-string "(ns #?(:clj app.server :cljs app.client)) (not (= x y))")]
    (is (= 'cljs.core/not (heads/resolve-head (z/right start) (parser/find-ns-info start)))
        "shared head resolves to core independently of current namespace names"))
  (doseq [ns-form ["(ns #?(:clj app.server :cljs app.client))"
                   "(ns #?(:clj app.server :cljs app.client) (:require [clojure.core :as c]))"]]
    (is (= 1 (count (get-in (project/run-group
                             (idioms/make-group nil true)
                             {"app.cljc" (str ns-form " (not (= x y))")})
                            [:results :negated-equality])))
        "shared unqualified core targets agree across namespace names"))
  (is (= 1 (count (get-in (project/run-group
                           (idioms/make-group nil true)
                           {"app.cljc" "(ns #?(:clj app.server :cljs app.client))
#?(:bb (def not identity) :default (not (= x y)))"})
                          [:results :negated-equality])))
      "selected default branch uses tracked core identities without untracked definitions")
  (doseq [[platform ns-name] [["clj" "server"] ["cljs" "client"]]
          head ["not" "=" "not="]]
    (is (empty? (get-in (project/run-group
                         (idioms/make-group nil true)
                         {"app.cljc" "(ns #?(:clj app.server :cljs app.client)) (not (= x y))"
                          (str "shadow." platform) (str "(ns app." ns-name
                                                        ") (def " head " identity)")})
                        [:results :negated-equality]))
        "project definition on either platform prevents core rewrite"))
  (is (empty? (get-in (project/run-group
                       (idioms/make-group nil true)
                       {"app.cljc" "(ns #?(:clj app.server :cljs app.client)
  (:require #?(:clj [other :refer [not]] :cljs [clojure.core :refer [not]])))
(not (= x y))"})
                      [:results :negated-equality]))
      "different target identities prevent shared rewrite"))
