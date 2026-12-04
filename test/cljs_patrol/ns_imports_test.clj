(ns cljs-patrol.ns-imports-test
  (:require
   [cljs-patrol.groups.tests :as tests]
   [cljs-patrol.heads :as heads]
   [cljs-patrol.parser :as parser]
   [cljs-patrol.temp-project :as temp-project]
   [clojure.test :refer [deftest is]]
   [rewrite-clj.zip :as z]))

(defn- resolve-call
  ([source call] (resolve-call source call nil))
  ([source call candidates]
   (let [root (z/of-string source)
         info (parser/find-ns-info root)
         loc (->> (iterate z/next root)
                  (take-while (complement z/end?))
                  (filter #(and (= :list (z/tag %)) (= call (some-> % z/down parser/raw))))
                  last)]
     (if candidates
       (heads/resolve-head loc info candidates)
       (heads/resolve-head loc info)))))

(deftest use-only-resolves-import
  (is (= 'reagent.core/atom
         (resolve-call "(ns app (:use [reagent.core :only [atom]])) (atom nil)" "atom"))
      "only imports selected name"))

(deftest use-exclude-keeps-name-out
  (is (nil? (resolve-call "(ns app (:use [reagent.core :exclude [atom]])) (atom nil)"
                          "atom" #{'reagent.core/atom}))
      "excluded wildcard name does not resolve"))

(deftest use-wildcard-resolves-candidate
  (is (= 'reagent.core/atom
         (resolve-call "(ns app (:use reagent.core)) (atom nil)" "atom" #{'reagent.core/atom}))
      "wildcard namespace matches candidate"))

(deftest use-rename-resolves-original-var
  (is (= 'reagent.core/atom
         (resolve-call "(ns app (:use [reagent.core :only [atom] :rename {atom ratom}])) (ratom nil)" "ratom"))
      "renamed import resolves original var"))

(deftest use-rename-removes-original-name
  (is (nil? (resolve-call "(ns app (:use [reagent.core :only [atom] :rename {atom ratom}])) (atom nil)"
                          "atom" #{'reagent.core/atom}))
      "renamed import leaves original name unimported"))

(deftest require-refer-all-resolves-candidate
  (is (= 'clojure.test/is
         (resolve-call "(ns app (:require [clojure.test :refer :all])) (is true)" "is" #{'clojure.test/is}))
      "refer all matches library candidate"))

(deftest require-refer-all-excludes-name
  (is (nil? (resolve-call "(ns app (:require [clojure.test :refer :all :exclude [is]])) (is true)"
                          "is" #{'clojure.test/is}))
      "refer all respects exclusions"))

(deftest require-rename-resolves-original-var
  (is (= 'clojure.test/is
         (resolve-call "(ns app (:require [clojure.test :refer [is] :rename {is check}])) (check true)" "check"))
      "require rename keeps original var identity"))

(deftest wildcard-rename-resolves-original-var
  (is (= 'clojure.test/is
         (resolve-call "(ns app (:require [clojure.test :refer :all :rename {is check}])) (check true)" "check"))
      "wildcard rename imports replacement name"))

(deftest wildcard-rename-removes-original-name
  (is (nil? (resolve-call "(ns app (:require [clojure.test :refer :all :rename {is check}])) (is true)"
                          "is" #{'clojure.test/is}))
      "wildcard rename removes original name"))

(deftest alias-only-resolves-keywords
  (let [info (parser/find-ns-info (z/of-string "(ns app (:require [app.events :as-alias e]))"))]
    (is (= :app.events/save (parser/resolve-kw "::e/save" (:ns-name info) (:aliases info)))
        "alias only imports namespace alias")))

(deftest prefix-list-keeps-following-libspec
  (let [info (parser/find-ns-info
              (z/of-string "(ns app (:require (clojure [string :as s] set) [app.events :as e]))"))]
    (is (= {"s" "clojure.string"
            "e" "app.events"}
           (:aliases info))
        "prefix expands without consuming following libspec")))

(deftest trailing-reload-keeps-other-imports
  (let [info (parser/find-ns-info
              (z/of-string "(ns app (:require [app.one :as one :reload] [app.two :as two] :reload))"))]
    (is (= {"one" "app.one"
            "two" "app.two"}
           (:aliases info))
        "trailing flags do not consume another libspec")))

(deftest paired-options-do-not-read-option-values-as-keys
  (let [info (parser/find-ns-info (z/of-string "(ns app (:require [app.one :unknown :as :as one]))"))]
    (is (= {"one" "app.one"} (:aliases info))
        "option values are consumed with their keys")))

(deftest regular-alias-wins-for-call
  (is (= 'my.test/deftest
         (resolve-call "(ns app (:require [my.test :as t]) (:require-macros [cljs.test :as t]))
(t/deftest check)" "t/deftest"))
      "regular alias resolves call before macro alias"))

(deftest use-macros-only-resolves-macro
  (is (= 'cljs.test/testing
         (resolve-call "(ns app (:use-macros [cljs.test :only [deftest is testing]])) (testing \"context\")" "testing"))
      "macro use imports selected macros"))

(deftest conditional-alias-keeps-clj-import
  (is (= 'clojure.test/is
         (resolve-call "(ns app (:require #?(:clj [clojure.test :as t] :cljs [other.test :as t])))
#?(:clj (t/is true))" "t/is" #{'clojure.test/is 'other.test/is}))
      "clj branch reads clj alias"))

(deftest conditional-alias-keeps-cljs-import
  (is (= 'other.test/is
         (resolve-call "(ns app (:require #?(:clj [clojure.test :as t] :cljs [other.test :as t])))
#?(:cljs (t/is true))" "t/is" #{'clojure.test/is 'other.test/is}))
      "cljs branch reads cljs alias"))

(deftest conditional-refer-keeps-clj-import
  (is (= 'clojure.test/is
         (resolve-call "(ns app (:require #?(:clj [clojure.test :refer [is]] :cljs [other.test :refer [is]])))
#?(:clj (is true))" "is" #{'clojure.test/is 'other.test/is}))
      "clj branch reads clj refer"))

(deftest conditional-refer-keeps-cljs-import
  (is (= 'other.test/is
         (resolve-call "(ns app (:require #?(:clj [clojure.test :refer [is]] :cljs [other.test :refer [is]])))
#?(:cljs (is true))" "is" #{'clojure.test/is 'other.test/is}))
      "cljs branch reads cljs refer"))

(deftest nested-splicing-libspec-resolves-alias
  (is (= 'clojure.test/is
         (resolve-call "(ns app (:require #?@(:clj #?(:bb [] :default [[clojure.test :as ct]]))))
#?(:clj (ct/is true))" "ct/is" #{'clojure.test/is}))
      "nested splice selects default within clj branch"))

(deftest conditional-namespace-keeps-alias-options
  (is (= 'clojure.test/is
         (resolve-call "(ns app (:require [#?(:clj clojure.test :cljs cljs.test) :as t]))
#?(:clj (t/is true))" "t/is" #{'clojure.test/is 'cljs.test/is}))
      "conditional namespace and options stay together"))

(deftest renamed-test-import-reaches-rule
  (let [results (:results
                 (temp-project/run-group
                  tests/group
                  {"check.cljs" "(ns app (:require [cljs.test :refer [is] :rename {is check}]))
(check true \"message\")"}))]
    (is (= 1 (count (:assertion-message-inline results)))
        "renamed assertion keeps rule finding")))

(deftest explicit-platform-branch-wins-over-earlier-default
  (is (= 'clojure.test/is
         (resolve-call "(ns app (:require #?(:default [other.test :as t] :clj [clojure.test :as t])))
#?(:default (t/is false) :clj (t/is true))" "t/is" #{'clojure.test/is 'other.test/is}))
      "head uses same explicit branch as platform projection"))

(deftest inactive-platform-import-does-not-match-candidate
  (is (nil? (resolve-call "(ns app (:require #?(:clj [clojure.test :as t] :cljs [other.test :as t])))
#?(:cljs (t/is true))" "t/is" #{'clojure.test/is}))
      "clj alias does not leak into cljs branch"))

(deftest shared-call-with-different-imports-stays-unresolved
  (is (nil? (resolve-call "(ns app (:require #?(:clj [clojure.test :as t] :cljs [other.test :as t])))
(t/is true)" "t/is" #{'clojure.test/is}))
      "shared head cannot resolve through conflicting imports"))

(deftest selected-use-respects-exclusions
  (is (nil? (resolve-call "(ns app (:use [reagent.core :only [atom] :exclude [atom]])) (atom nil)"
                          "atom" #{'reagent.core/atom}))
      "selected name can be excluded"))

(deftest macro-rename-keeps-original-var-name
  (is (= 'cljs.test/is
         (resolve-call "(ns app (:require-macros [cljs.test :refer [is] :rename {is check}])) (check true)" "check"))
      "macro rename resolves original macro"))

(deftest macro-wildcard-resolves-candidate
  (is (= 'cljs.test/is
         (resolve-call "(ns app (:use-macros cljs.test)) (is true)" "is" #{'cljs.test/is}))
      "macro wildcard supplies candidate"))

(deftest cljs-import-reader-projects-nested-splices
  (let [info (parser/cljs-ns-info
              (z/of-string "(ns app (:require #?@(:cljs #?(:bb [] :default [[reagent.core :as r]]))))"))]
    (is (= {"r" "reagent.core"} (:aliases info))
        "cljs import entry point uses shared projected reader")))

(deftest alias-without-namespace-is-not-an-import
  (is (nil? (parser/find-ns-info (z/of-string "#?(:clj (inc x) :cljs (inc y))")))
      "conditional file without ns retains no namespace info"))

(deftest regular-refer-macros-resolves-macro
  (is (= 'cljs.test/is
         (resolve-call "(ns app (:require [cljs.test :refer-macros [is]])) (is true)" "is"))
      "refer macros records macro imports on regular requires"))

(deftest imported-symbol-resolves-without-candidates
  (let [info (parser/find-ns-info (z/of-string "(ns app (:require [reagent.core :as r]))"))]
    (is (= 'reagent.core/atom (parser/resolve-full-symbol "r/atom" info))
        "public symbol resolver keeps imported identity")))

(deftest top-level-require-keeps-core-name-uncertain
  (is (= 'inc (resolve-call "(ns app) (require '[other :refer [inc]]) (inc x)" "inc"))
      "namespace changing form beside ordinary call keeps core uncertain"))

(deftest first-namespace-form-supplies-imports
  (let [info (parser/find-ns-info (z/of-string "(ns app.one (:require [one :as a])) (ns app.two (:require [two :as a]))"))]
    (is (= "app.one" (:ns-name info))
        "first namespace supplies file identity")
    (is (= {"a" "one"} (:aliases info))
        "first namespace supplies imports")))

(deftest clj-only-namespace-keeps-platform-imports
  (let [info (parser/find-ns-info (z/of-string "#?(:clj (ns app (:require [clojure.test :as t])))"))]
    (is (= "app" (:ns-name info))
        "namespace available on one platform retains identity")
    (is (= 'clojure.test/is
           (resolve-call "#?(:clj (ns app (:require [clojure.test :as t]))) #?(:clj (t/is true))"
                         "t/is" #{'clojure.test/is}))
        "clj only namespace supplies imports")))

(deftest cljs-only-namespace-keeps-platform-imports
  (let [info (parser/find-ns-info (z/of-string "#?(:cljs (ns app (:require [cljs.test :as t])))"))]
    (is (= "app" (:ns-name info))
        "cljs only namespace retains identity")))

(deftest default-body-branch-uses-platform-imports
  (is (= 'clojure.test/is
         (resolve-call "(ns app (:require [clojure.test :as t])) #?(:default (t/is true))"
                       "t/is" #{'clojure.test/is}))
      "default body branch remains active when no explicit platform matches"))

(deftest head-without-candidates-uses-enclosing-platform
  (is (= 'clojure.test/is
         (resolve-call "(ns app (:require #?(:clj [clojure.test :as t] :cljs [other.test :as t])))
#?(:clj (t/is true))" "t/is"))
      "unrestricted head resolution uses clj import within clj branch"))

(deftest conditional-unrelated-alias-keeps-fail-open-finding
  (let [results (:results
                 (temp-project/run-group tests/group
                                         {"check.cljc" "(ns app #?(:cljs (:require [other.test :as t])))
(t/deftest the-check)"}))]
    (is (= 1 (count (:deftest-leading-article results)))
        "conditional imports retain cp-0090 fail-open policy")))

(deftest renamed-macro-test-import-reaches-rule
  (let [results (:results
                 (temp-project/run-group tests/group
                                         {"check.cljs" "(ns app (:require-macros [cljs.test :refer [is] :rename {is check}]))
(check true \"message\")"}))]
    (is (= 1 (count (:assertion-message-inline results)))
        "renamed macro assertion keeps rule finding")))

(deftest shared-call-with-matching-imports-resolves
  (is (= 'clojure.test/is
         (resolve-call "(ns app (:require #?(:clj [clojure.test :as t] :cljs [clojure.test :as t])))
(t/is true)" "t/is" #{'clojure.test/is}))
      "matching imports resolve shared head"))

(deftest shared-core-head-shadowed-on-one-platform-stays-unresolved
  (is (nil? (resolve-call "(ns app) #?(:clj (defmacro cond [& clauses] nil))
(cond true :ok :else nil)" "cond" #{'cljs.core/cond}))
      "core rewrite cannot alter shadowed var on other platform"))

(deftest shared-call-with-different-imports-has-no-unrestricted-resolution
  (is (nil? (resolve-call "(ns app (:require #?(:clj [clojure.test :as t] :cljs [other.test :as t])))
(t/is true)" "t/is"))
      "unrestricted resolution also requires platform agreement"))

(deftest shared-shadow-check-keeps-each-platform-definition
  (let [info (parser/find-ns-info (z/of-string "(ns app) #?(:clj (defmacro cond [& clauses] nil))"))]
    (is (heads/core-name-shadowed? info "cond")
        "shared shadow check retains clj definition")))

(deftest cljs-core-name-stays-readable-beside-clj-only-definition
  (is (= 'cljs.core/cond
         (resolve-call "(ns app) #?(:clj (defmacro cond [& clauses] nil))
#?(:cljs (cond true :ok :else nil))" "cond" #{'cljs.core/cond}))
      "clj definition does not shadow cljs branch"))

(deftest core-wildcard-normalizes-before-candidate-membership
  (let [info (parser/find-ns-info (z/of-string "(ns app (:require [clojure.core :refer :all]))"))]
    (is (= 'cljs.core/map (parser/resolve-full-symbol "map" info #{'cljs.core/map}))
        "wildcard matches canonical core candidate")))

(deftest cljs-core-wildcard-keeps-canonical-candidate
  (let [info (parser/find-ns-info (z/of-string "(ns app (:require [cljs.core :refer :all]))"))]
    (is (= 'cljs.core/map (parser/resolve-full-symbol "map" info #{'cljs.core/map}))
        "cljs core wildcard retains canonical identity")))

(deftest core-wildcard-excludes-canonical-candidate
  (let [info (parser/find-ns-info (z/of-string "(ns app (:require [clojure.core :refer :all :exclude [map]]))"))]
    (is (nil? (parser/resolve-full-symbol "map" info #{'cljs.core/map}))
        "canonical membership still respects extra import exclusion")))

(deftest core-wildcard-head-resolves-without-implicit-refer
  (is (= 'cljs.core/map
         (resolve-call "(ns app (:refer-clojure :exclude [map]) (:require [clojure.core :refer :all]))
(map f xs)" "map" #{'cljs.core/map}))
      "explicit wildcard supplies target after implicit refer is removed"))
