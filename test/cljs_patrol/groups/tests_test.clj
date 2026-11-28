(ns cljs-patrol.groups.tests-test
  (:require
   [cljs-patrol.group :as group]
   [cljs-patrol.groups.tests :as tests]
   [cljs-patrol.parser :as parser]
   [cljs-patrol.temp-project :as temp-project]
   [clojure.string :as str]
   [clojure.test :refer [deftest is]]
   [rewrite-clj.zip :as z]))

(defn- findings
  ([source] (findings source nil))
  ([source config]
   (let [root (z/of-string source)
         ns-info (parser/find-ns-info root)
         rule-group (tests/make-group config)
         handle-list (:handle-list (group/parse-handlers rule-group))
         declarations (->> (iterate z/next root)
                           (take-while (complement z/end?))
                           (filter #(= :list (z/tag %)))
                           (mapcat #(:decls (handle-list % ns-info "app/check.cljs"))))]
     (group/analyze rule-group {:declarations declarations}))))

(defn- counts
  ([source] (counts source nil))
  ([source config]
   (let [found (findings source config)]
     (mapv #(count (get found %))
           [:deftest-leading-article :assertion-message-inline :conditional-assertion]))))

(def ^:private referred-ns
  "(ns app.check (:require [clojure.test :refer [deftest is testing]]))\n")

(def ^:private bad-test
  "(deftest the-check (is ok \"message\") (when ready (is ok)) (is (if ready ok false)))")

(deftest own-is-is-left-alone-by-each-rule
  (is (= [0 0 0]
         (counts "(ns app.check)
(defn is [x message] (when-not x (throw (ex-info message {}))))
(is (if ready ok false) \"message\")
(when ready (is ok \"message\"))"))
      "a validation function supplies neither test declarations nor assertions"))

(deftest own-deftest-is-left-alone
  (is (= [0 0 0]
         (counts "(ns app.check) (defmacro deftest [name & body] nil) (deftest the-check)"))))

(deftest referred-clojure-test-heads-are-flagged
  (is (= [1 1 2] (counts (str referred-ns bad-test)))
      "resolving heads does not depend on the namespace ending in -test"))

(deftest referred-cljs-test-heads-are-flagged
  (is (= [1 1 2]
         (counts (str "(ns app.check (:require [cljs.test :refer [deftest is testing]]))" bad-test)))))

(deftest aliased-clojure-test-heads-are-flagged
  (is (= [1 1 2]
         (counts "(ns app.check (:require [clojure.test :as t]))
(t/deftest the-check (t/is ok \"message\") (if ready (t/is ok) (t/is false)) (t/is (if ready ok false)))"))))

(deftest aliased-cljs-test-heads-are-flagged
  (is (= [1 1 2]
         (counts "(ns app.check (:require [cljs.test :as test]))
(test/deftest the-check (test/is ok \"message\") (when ready (test/is ok)) (test/is (if ready ok false)))"))))

(deftest fully-qualified-heads-are-flagged
  (is (= [2 2 4]
         (counts "(ns app.check)
(clojure.test/deftest the-check (clojure.test/is ok \"m\"))
(cljs.test/deftest the-other (cljs.test/is ok \"m\"))
(when ready (clojure.test/is ok)) (if ready (cljs.test/is ok) nil)
(clojure.test/is (if ready ok false)) (cljs.test/is (if ready ok false))"))))

(deftest local-is-shadows-referred-assertion
  (is (= [0 0 0]
         (counts (str referred-ns "(let [is check] (is (if ready ok false) \"m\") (when ready (is ok)))")))))

(deftest local-deftest-shadows-referred-macro
  (is (= [0 0 0] (counts (str referred-ns "(let [deftest check] (deftest the-check))")))))

(deftest defined-vars-shadow-referred-test-heads
  (is (= [0 0 0]
         (counts (str referred-ns
                      "(defn is [x & args] x) (defmacro deftest [& args] nil) (defmacro testing [& args] nil)"
                      bad-test)))))

(deftest defined-vars-do-not-shadow-qualified-test-heads
  (is (= [1 1 1]
         (counts "(ns app.check (:require [clojure.test :as t]))
(def is check) (def deftest check)
(let [is check deftest check] (t/deftest the-check) (t/is ok \"m\") (when ready (t/is ok)))"))))

(deftest unrelated-refers-are-left-alone
  (is (= [0 0 0]
         (counts (str "(ns app.check (:require [my.validation :refer [is deftest testing]]))" bad-test)))))

(deftest wrapper-macros-are-left-alone
  (is (= [0 0 0]
         (counts "(ns app.check (:require [my.test :as t]))
(t/deftest the-check (t/is (if ready ok false) \"m\") (when ready (t/is ok)))"))))

(deftest unresolved-bare-heads-are-left-alone
  (is (= [0 0 0] (counts (str "(ns app.check)" bad-test)))))

(deftest wildcard-refers-resolve-test-heads
  (is (= [1 1 2]
         (counts (str "(ns app.check (:require [clojure.test :refer :all]))" bad-test)))))

(deftest use-resolves-test-heads
  (is (= [1 1 2] (counts (str "(ns app.check (:use cljs.test))" bad-test)))))

(deftest use-only-resolves-listed-heads
  (is (= [0 1 2]
         (counts (str "(ns app.check (:use [clojure.test :only [is]]))" bad-test)))))

(deftest wildcard-exclusions-are-left-alone
  (is (= [0 0 0]
         (counts (str "(ns app.check (:require [clojure.test :refer :all :exclude [is deftest]]))" bad-test)))))

(deftest helpers-and-fixtures-count-as-test-code
  (is (= [0 2 1]
         (counts (str referred-ns
                      "(defn fixture [f] (is ready \"fixture\") (f))"
                      "(defn helper [] (is ready \"helper\") (when ready (is ok)))")))))

(deftest macro-refers-resolve-test-heads
  (is (= [1 1 2]
         (counts (str "(ns app.check (:require [cljs.test :refer-macros [is deftest testing]]))" bad-test)))))

(deftest macro-aliases-resolve-test-heads
  (is (= [1 1 1]
         (counts "(ns app.check (:require-macros [cljs.test :as t]))
(t/deftest the-check) (t/is ok \"m\") (when ready (t/is ok))"))))

(deftest private-deftest-keeps-leading-article-check
  (is (= [1 0 0]
         (counts "(ns app.check (:require [clojure.test :refer [deftest-]])) (deftest- the-check)"))))

(deftest reader-conditionals-resolve-heads-in-written-cljc
  (let [{:keys [results errors]}
        (temp-project/run-group tests/group
                                {"app/check.cljc" "(ns app.check
  #?(:clj (:require [clojure.test :as ct])
     :cljs (:require-macros [cljs.test :as st])))
#?(:clj (ct/deftest the-clj (ct/is ok \"clj\") (when ready (ct/is ok)))
   :cljs (st/deftest the-cljs (st/is ok \"cljs\") (when ready (st/is ok))))"})]
    (is (= [2 2 2] (mapv #(count (get results %))
                         [:deftest-leading-article :assertion-message-inline :conditional-assertion]))
        "both platforms keep their findings in the written source")
    (is (not (str/includes? errors "WARN")))))

(deftest spliced-reader-conditional-requires-resolve-test-heads
  (is (= [1 1 2]
         (counts (str "(ns app.check
  (:require #?@(:clj [[clojure.test :refer [is deftest]]]
                :cljs [[cljs.test :refer-macros [is deftest]]])))" bad-test)))))

(deftest nested-reader-conditional-libspec-resolves-test-heads
  (is (= [1 1 2]
         (counts (str "(ns app.check (:require #?(:clj [clojure.test :refer [is deftest]]
                                                 :cljs [cljs.test :refer [is deftest]])))" bad-test)))))

(deftest malformed-test-forms-are-left-alone
  (is (= [0 0 0]
         (counts (str referred-ns "(deftest) (deftest [:not-a-name]) (is) (is \"message\")")))))

(deftest conditionals-inside-function-literals-are-left-alone
  (is (= [0 0 0]
         (counts (str referred-ns "(is (some (fn [x] (when x x)) xs)) (is (some #(when % %) xs))")))))

(deftest computed-expectation-reports-first-conditional
  (is (= {:kw 'if
          :row 2
          :form "(if ready 1 0)"}
         (-> (findings (str referred-ns "(is (= (if ready 1 0)\n        (when ready value)))"))
             :conditional-assertion first (select-keys [:kw :row :form])))
      "the finding points to the first conditional when an assertion computes several values"))

(def ^:private wrapper-config
  {:lint-as {'my.test/check 'clojure.test/deftest
             'my.test/deftest 'clojure.test/deftest
             'my.test/is 'clojure.test/is
             'my.test/testing 'clojure.test/testing}})

(deftest mapped-wrapper-name-is-checked
  (is (= [1 0 0] (counts "(my.test/check ^:async the-check)" wrapper-config))
      "the target determines the rule even when the wrapper has a different name"))

(deftest mapped-wrapper-inline-message-is-checked
  (is (= [0 1 0] (counts "(my.test/is ok \"message\")" wrapper-config))))

(deftest mapped-wrapper-conditional-is-checked
  (is (= [0 0 1] (counts "(my.test/is (if ready ok false))" wrapper-config))))

(deftest mapped-wrapper-guard-is-checked
  (is (= [0 0 1] (counts "(when ready (my.test/is ok))" wrapper-config))))

(deftest unmapped-wrapper-stays-left-alone-with-config
  (is (= [0 0 0]
         (counts "(other.test/deftest the-check (other.test/is (if ready ok false) \"m\"))
(when ready (other.test/is ok))" wrapper-config))))

(deftest aliased-mapped-wrapper-is-checked
  (is (= [0 1 0]
         (counts "(ns app.check (:require [my.test :as mt])) (mt/is ok \"m\")" wrapper-config))))

(deftest referred-mapped-wrappers-are-checked
  (is (= [1 1 2]
         (counts (str "(ns app.check (:require [my.test :refer [deftest is]]))" bad-test)
                 wrapper-config))))

(deftest wildcard-mapped-wrappers-are-checked
  (is (= [1 1 2]
         (counts (str "(ns app.check (:require [my.test :refer :all]))" bad-test) wrapper-config))))

(deftest used-mapped-wrappers-are-checked
  (is (= [1 1 2]
         (counts (str "(ns app.check (:use my.test))" bad-test) wrapper-config))))

(deftest excluded-mapped-wrappers-stay-left-alone
  (is (= [0 0 0]
         (counts (str "(ns app.check (:require [my.test :refer :all :exclude [deftest is]]))" bad-test)
                 wrapper-config))))

(deftest local-bindings-shadow-mapped-wrappers
  (is (= [0 0 0]
         (counts (str "(ns app.check (:require [my.test :refer [deftest is]]))"
                      "(let [deftest check is validate]" bad-test ")") wrapper-config))))

(deftest defined-vars-shadow-mapped-wrappers
  (is (= [0 0 0]
         (counts (str "(ns app.check (:require [my.test :refer [deftest is]]))"
                      "(def deftest check) (def is validate)" bad-test) wrapper-config))))

(deftest macro-alias-resolves-mapped-wrapper
  (is (= [0 1 0]
         (counts "(ns app.check (:require-macros [my.test :as mt])) (mt/is ok \"m\")" wrapper-config))))

(deftest mapped-cljs-private-test-is-checked
  (is (= [1 0 0]
         (counts "(my.test/check the-check)" {:lint-as {'my.test/check 'cljs.test/deftest-}}))))

(deftest mapped-cljs-assertion-is-checked
  (is (= [0 1 1]
         (counts "(my.test/check ok \"m\") (when ready (my.test/check ok))"
                 {:lint-as {'my.test/check 'cljs.test/is}}))))

(deftest mapped-testing-is-left-alone
  (is (= [0 0 0]
         (counts "(my.test/is (if ready ok false) \"m\")"
                 {:lint-as {'my.test/is 'cljs.test/testing}}))
      "a mapping uses the target's role rather than the wrapper's name"))

(deftest empty-lint-as-keeps-core-heads
  (is (= [1 1 2] (counts (str referred-ns bad-test) {:lint-as {}}))))

(deftest invalid-lint-as-target-is-config-error
  (doseq [target ['my.test/is 'clojure.core/is 'clojure.test/are 'is :clojure.test/is "clojure.test/is" nil]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":tests :lint-as must be a map from qualified symbols"
                          (tests/make-group {:lint-as {'my.test/is target}})))))

(deftest non-map-lint-as-is-config-error
  (doseq [value [nil false [] #{'my.test/is} 'my.test/is "my.test/is"]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":tests :lint-as must be a map"
                          (tests/make-group {:lint-as value})))))

(deftest unqualified-lint-as-key-is-config-error
  (doseq [key ['is :my.test/is "my.test/is" nil]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":tests :lint-as must be a map from qualified symbols"
                          (tests/make-group {:lint-as {key 'clojure.test/is}})))))

(deftest configured-wrappers-keep-clj-opt-in
  (let [source "(ns app.check) (my.test/is ok \"m\")"
        {:keys [results]} (temp-project/run-group (tests/make-group wrapper-config)
                                                  {"app/check.clj" source
                                                   "app/check.cljs" source})
        found (:assertion-message-inline results)]
    (is (= 1 (count found))
        "wrapper config keeps the default ClojureScript scope")
    (is (str/ends-with? (:file (first found)) "/app/check.cljs"))))

(deftest unexecuted-definitions-do-not-shadow-referred-test-heads
  (doseq [definition ["#_(defn is [x] x)"
                      "'(defn is [x] x)"
                      "`(defn is [x] x)"
                      "(quote (defn is [x] x))"
                      "(clojure.core/quote (defn is [x] x))"
                      "(comment (defn is [x] x))"
                      "(clojure.core/comment (defn is [x] x))"]]
    (is (= [0 1 0]
           (counts (str "(ns app.check (:require [clojure.test :refer [is]]))"
                        definition " (is true \"m\")")))
        definition)))

(deftest conditional-namespace-slot-keeps-libspec-options
  (is (= [1 1 0]
         (counts "(ns app.check (:require [#?(:clj clojure.test :cljs cljs.test) :as t]))
(t/deftest the-check (t/is true \"m\"))"))))

(deftest conditional-option-value-keeps-libspec-options
  (is (= [2 2 0]
         (counts "(ns app.check (:require [clojure.test :as #?(:clj ct :cljs st)]))
(ct/deftest the-clj (ct/is true \"m\"))
(st/deftest the-cljs (st/is true \"m\"))"))))

(deftest conditional-alias-matches-every-written-namespace
  (let [{:keys [results errors]}
        (temp-project/run-group tests/group
                                {"app/check.cljc" "(ns app.check
  (:require #?(:clj [clojure.test :as t] :cljs [my.test :as t])))
(t/deftest the-check (t/is true \"m\"))"})]
    (is (= [1 1] (mapv #(count (get results %))
                       [:deftest-leading-article :assertion-message-inline])))
    (is (not (str/includes? errors "WARN")))))

(deftest use-macros-only-resolves-test-heads
  (is (= [1 1 1]
         (counts "(ns app.check (:use-macros [cljs.test :only [deftest is testing]]))
(deftest the-check (is true \"m\") (when ready (is true)))"))))
