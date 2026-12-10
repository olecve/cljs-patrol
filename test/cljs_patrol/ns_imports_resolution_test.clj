(ns cljs-patrol.ns-imports-resolution-test
  (:require
   [cljs-patrol.groups.idioms :as idioms]
   [cljs-patrol.heads :as heads]
   [cljs-patrol.parser :as parser]
   [cljs-patrol.temp-project :as project]
   [clojure.test :refer [deftest is]]
   [rewrite-clj.zip :as z]))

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

(deftest shared-definition-uses-each-platform-namespace
  (let [findings (get-in (project/run-group
                          (idioms/make-group nil true)
                          {"app.cljc" "(ns #?(:clj app.server :cljs app.client))
(defn clean [xs] xs)
#?(:clj (first (sort (clean xs))) :cljs (last (sort (clean xs))))"})
                         [:results :nested-call-chain])]
    (is (= 2 (count findings))
        "both platform calls find shared function definition")
    (is (= #{"(-> xs clean sort first)" "(-> xs clean sort last)"} (->> findings
                                                                        (map :rewrite)
                                                                        set))
        "each platform retains project function in threaded chain")))
