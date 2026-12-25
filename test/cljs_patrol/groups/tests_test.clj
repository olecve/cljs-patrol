(ns cljs-patrol.groups.tests-test
  (:require
   [cljs-patrol.group :as group]
   [cljs-patrol.groups.tests :as tests]
   [cljs-patrol.heads :as heads]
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

(deftest literal-constant-assertion-resolves-clj-source-constant
  (let [{:keys [results errors]}
        (temp-project/run-group
         (tests/make-group nil true)
         {"app/messages.clj" "(ns app.messages)
(def missing-file \"File missing\")

(defn error-for [kind] {:message (when (= kind :missing) missing-file)})"
          "app/messages_test.clj" "(ns app.messages-test
  (:require [app.messages :as messages]
            [clojure.test :refer [deftest is]]))
(deftest missing-file-copy
  (is (= \"File missing\" messages/missing-file)))

(deftest missing-file-error
  (is (= messages/missing-file (:message (messages/error-for :missing)))))"})
        found (:literal-constant-assertion results)]
    (is (not (str/includes? errors "WARN")))
    (is (= ["(is (= \"File missing\" messages/missing-file))"] (mapv :form found))
        "the repeated definition is flagged, while checking which message is picked is left alone")
    (is (str/ends-with? (:file (first found)) "/app/messages_test.clj"))))

(deftest own-is-is-left-alone-by-each-rule
  (is (= [0 0 0]
         (counts "(ns app.check)
(defn is [x message] (when-not x (throw (ex-info message {}))))
(is (if ready ok false) \"message\")
(when ready (is ok \"message\"))"))
      "validation function supplies neither test declarations nor assertions"))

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

(deftest local-is-keeps-referred-assertion-findings
  (is (= [0 1 1]
         (counts (str referred-ns "(let [is check] (is (if ready ok false) \"m\") (when ready (is ok)))")))))

(deftest local-deftest-keeps-referred-macro-findings
  (is (= [1 0 0] (counts (str referred-ns "(let [deftest check] (deftest the-check))")))))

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

(deftest unrelated-refers-keep-findings
  (is (= [1 1 2]
         (counts (str "(ns app.check (:require [my.validation :refer [is deftest testing]]))" bad-test)))))

(deftest wrapper-macros-are-left-alone
  (is (= [0 0 0]
         (counts "(ns app.check (:require [my.test :as t]))
(t/deftest the-check (t/is (if ready ok false) \"m\") (when ready (t/is ok)))"))))

(deftest unresolved-bare-heads-keep-findings
  (is (= [1 1 2] (counts (str "(ns app.check)" bad-test)))))

(deftest wildcard-refers-keep-test-findings
  (is (= [1 1 2]
         (counts (str "(ns app.check (:require [clojure.test :refer :all]))" bad-test)))))

(deftest use-keeps-test-findings
  (is (= [1 1 2] (counts (str "(ns app.check (:use clojure.test))" bad-test)))))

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

(deftest reader-conditionals-keep-findings-in-written-cljc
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

(deftest spliced-reader-conditional-requires-keep-findings
  (is (= [1 1 2]
         (counts (str "(ns app.check
  (:require #?@(:clj [[clojure.test :refer [is deftest]]]
                :cljs [[cljs.test :refer-macros [is deftest]]])))" bad-test)))))

(deftest nested-reader-conditional-libspec-keeps-findings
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

(deftest guard-on-actual-side-of-literal-comparison-is-left-alone
  (is (= [0 0 0]
         (counts (str referred-ns "(is (= :order/empty (when (map? result) (:code result))))")))
      "a guard that only keeps the actual value safe fails the comparison instead of skipping it"))

(deftest guard-before-literal-on-right-is-left-alone
  (is (= [0 0 0]
         (counts (str referred-ns "(is (= (when ok value) \"done\"))")))))

(deftest guard-beside-literal-collection-is-left-alone
  (is (= [0 0 0]
         (counts (str referred-ns "(is (= #{:a {:b [1 nil]}} (when (seq xs) (set xs))))")))))

(deftest guard-beside-quoted-literal-is-left-alone
  (is (= [0 0 0]
         (counts (str referred-ns "(is (= '(1 2) (when ok (f))))")))))

(deftest guard-beside-auto-resolved-keyword-is-left-alone
  (is (= [0 0 0]
         (counts (str referred-ns "(is (= ::ok (when ok (f))))")))))

(deftest guard-beside-written-out-quote-is-left-alone
  (is (= [0 0 0]
         (counts (str referred-ns "(is (= (quote :ok) (when ok (f))))")))))

(deftest guard-beside-empty-list-is-left-alone
  (is (= [0 0 0]
         (counts (str referred-ns "(is (= () (when ok (f))))")))))

(deftest guard-beside-literal-with-metadata-is-left-alone
  (is (= [0 0 0]
         (counts (str referred-ns "(is (= ^:expected [:ok] (when ok (f))))")))))

(deftest guard-beside-symbol-with-metadata-is-reported
  (is (= [0 0 1]
         (counts (str referred-ns "(is (= ^:expected expected (when ok (f))))")))))

(deftest guard-beside-namespaced-map-is-left-alone
  (is (= [0 0 0]
         (counts (str referred-ns "(is (= #:order{:code :empty} (when ok (f))))")))))

(deftest guard-after-discarded-form-is-left-alone
  (is (= [0 0 0]
         (counts (str referred-ns "(is #_42 (= #_x :ok (when ok (f))))")))))

(deftest guard-in-core-qualified-comparison-is-left-alone
  (is (= [0 0 0]
         (counts (str referred-ns "(is (clojure.core/= :ok (when ok (f))))")))))

(deftest guard-in-cljs-qualified-comparison-is-left-alone
  (is (= [0 0 0]
         (counts (str referred-ns "(is (cljs.core/= :ok (when ok (f))))")))))

(deftest guard-in-numeric-comparison-is-left-alone
  (is (= [0 0 0]
         (counts (str referred-ns "(is (== 42 (when ok (f))))")))))

(deftest conditional-in-locally-bound-comparison-is-reported
  (is (= [0 0 1]
         (counts (str referred-ns "(let [= checks/=] (is (= :mode (if flag expected-a expected-b))))")))))

(deftest conditional-in-referred-project-comparison-is-reported
  (is (= [0 0 1]
         (counts (str "(ns app.core-test (:refer-clojure :exclude [=]) (:require [clojure.test :refer [is]]"
                      " [app.checks :refer [=]]))"
                      "(is (= :mode (if flag expected-a expected-b)))")))))

(deftest call-named-quote-is-not-literal
  (is (= [0 0 1]
         (counts (str referred-ns "(is (= (checks/quote input) (if flag expected-a expected-b)))")))))

(deftest conditional-in-project-comparison-is-reported
  (is (= [0 0 1]
         (counts (str referred-ns "(is (checks/= :mode (if flag expected-a expected-b)))")))
      "a project function named = may take its expected value in any position"))

(deftest call-in-list-position-is-not-literal
  (is (= [0 0 1]
         (counts (str referred-ns "(is (= (list 1) (when ok (f))))")))))

(deftest guard-in-not-equal-comparison-is-left-alone
  (is (= [0 0 0]
         (counts (str referred-ns "(is (not= nil (when ok value)))")))))

(deftest conditional-compared-with-call-is-reported
  (is (= [0 0 1]
         (counts (str referred-ns "(is (= (if admin? :allowed :denied) (permission user)))")))))

(deftest conditional-in-thrown-with-msg-body-is-left-alone
  (is (= [0 0 0]
         (counts (str referred-ns "(is (thrown-with-msg? ExceptionInfo #\"cancelled\""
                      " (if children? (run-in-children {} '[a b] []) (run '[a b] []))))")))))

(deftest conditional-in-thrown-body-is-left-alone
  (is (= [0 0 0]
         (counts (str referred-ns "(is (thrown? ExceptionInfo (when ready (run))))")))))

(deftest conditional-in-qualified-thrown-call-is-reported
  (is (= [0 0 1]
         (counts (str referred-ns "(is (checks/thrown? ExceptionInfo (if strict? :a :b)))")))
      "only a bare thrown? is the form that runs its body"))

(deftest conditional-in-thrown-class-is-reported
  (is (= [0 0 1]
         (counts (str referred-ns "(is (thrown? (if strict? ExceptionInfo Exception) (run)))")))))

(deftest conditional-in-thrown-with-msg-pattern-is-reported
  (is (= [0 0 1]
         (counts (str referred-ns "(is (thrown-with-msg? ExceptionInfo (if strict? #\"a\" #\"b\") (run)))")))))

(deftest conditional-picking-call-beside-local-is-left-alone
  (is (= [0 0 0]
         (counts (str referred-ns "(is (= expected-exit (if children? (run-in-children {} '[a b] []) (run '[a b] []))))")))))

(deftest conditional-picking-call-before-local-is-left-alone
  (is (= [0 0 0]
         (counts (str referred-ns "(is (= (if-not children? (run '[a b] []) (app/run-in-children '[a b] [])) expected))")))))

(deftest conditional-picking-literal-beside-local-is-reported
  (is (= [0 0 1]
         (counts (str referred-ns "(is (= actual (if owner? \"You\" \"Them\")))")))))

(deftest conditional-picking-call-or-literal-beside-local-is-reported
  (is (= [0 0 1]
         (counts (str referred-ns "(is (= actual (if owner? (label :you) \"Them\")))")))))

(deftest conditional-picking-let-beside-local-is-reported
  (is (= [0 0 1]
         (counts (str referred-ns "(is (= actual (if owner? (let [label \"You\"] label) (label :them))))")))))

(deftest conditional-picking-conditional-beside-local-is-reported
  (is (= [0 0 1]
         (counts (str referred-ns "(is (= actual (if owner? (when admin? (run)) (run))))")))))

(deftest conditional-picking-or-value-beside-local-is-reported
  (is (= [0 0 1]
         (counts (str referred-ns "(is (= actual (if owner? (or nickname \"You\") (label :them))))")))))

(deftest conditional-picking-threaded-calls-beside-local-is-left-alone
  (is (= [0 0 0]
         (counts (str referred-ns "(is (= expected (if strict? (-> input (parse {:strict true})) (-> input parse))))")))
      "a threading macro usually wraps the call under test"))

(deftest conditional-picking-core-qualified-let-beside-local-is-reported
  (is (= [0 0 1]
         (counts (str referred-ns "(is (= actual (if owner? (clojure.core/let* [] 1) (label :them))))")))))

(deftest conditional-picking-binding-beside-local-is-left-alone
  (is (= [0 0 0]
         (counts (str referred-ns "(is (= expected (if strict? (binding [*strict* true] (run)) (run))))")))))

(deftest conditional-picking-cljs-core-let-beside-local-is-reported
  (is (= [0 0 1]
         (counts (str referred-ns "(is (= actual (if owner? (cljs.core/let [label 1] label) (label :them))))")))))

(deftest conditional-picking-project-call-named-and-beside-local-is-left-alone
  (is (= [0 0 0]
         (counts (str referred-ns "(is (= expected (if strict? (s/and input) (run input))))")))))

(deftest conditional-with-one-call-branch-beside-local-is-reported
  (is (= [0 0 1]
         (counts (str referred-ns "(is (= expected (if ready (run))))")))))

(deftest guard-on-call-beside-local-is-reported
  (is (= [0 0 1]
         (counts (str referred-ns "(is (= expected (when ready (run))))")))))

(deftest guard-on-two-calls-beside-local-is-reported
  (is (= [0 0 1]
         (counts (str referred-ns "(is (= expected (when ready (prepare) (run))))")))))

(deftest conditional-picking-call-beside-qualified-name-is-reported
  (is (= [0 0 1]
         (counts (str referred-ns "(is (= fixtures/expected (if children? (run-in-children) (run))))")))))

(deftest conditional-picking-call-in-three-way-comparison-is-reported
  (is (= [0 0 1]
         (counts (str referred-ns "(is (= expected (if children? (run-in-children) (run)) other))")))))

(deftest conditional-inside-expected-collection-is-reported
  (is (= [0 0 1]
         (counts (str referred-ns "(is (= [0 (if ready 1 0)] (values)))")))
      "a collection holding a conditional states no literal expectation"))

(deftest guard-beside-collection-with-symbol-is-reported
  (is (= [0 0 1]
         (counts (str referred-ns "(is (= [0 expected] (when ok (f))))")))
      "a collection holding a name states no literal expectation"))

(deftest guard-beside-deref-is-reported
  (is (= [0 0 1]
         (counts (str referred-ns "(is (= @expected (when ok (f))))")))))

(deftest conditional-outside-comparison-is-reported
  (is (= [0 0 1]
         (counts (str referred-ns "(is (contains? #{:a} (when ok value)))")))))

(deftest guard-around-literal-comparison-still-skips
  (is (= "This guard can skip the assertion, and the test then passes having checked nothing."
         (-> (findings (str referred-ns "(when ready (is (= :ok (f))))"))
             :conditional-assertion first :hint))))

(defn- conditional-count [body]
  (last (counts (str referred-ns "(deftest response " body ")"))))

(deftest guard-repeating-the-assertion-before-it-is-left-alone
  (is (= 0 (conditional-count "(is (= 200 status)) (when (= 200 status) (is (= :ok body)))")))
  (is (= 0 (conditional-count "(is (= 200 status) \"status\") (when (= 200\n status) (is (= :ok body)))"))
      "a message and a line break do not change the condition")
  (is (= 0 (conditional-count "(is (some? user)) (is (= 1 n)) (when (some? user) (is (= :ok body)))"))
      "another assertion may stand between")
  (is (= 0 (conditional-count "(is (not failed?)) (when-not failed? (is (= :ok body)))"))
      "when-not reads as an asserted not")
  (is (= 0 (conditional-count "(testing \"get\" (is ready?) (when ready? (is (= :ok body))))")))
  (is (= 0 (conditional-count "(let [x 1] (is ready?) (when ready? (is (= :ok body))))"))))

(deftest guard-on-an-assertion-is-left-alone
  (is (= 0 (conditional-count "(when (is (= 200 status)) (is (= :ok body)))"))))

(deftest guard-not-asserted-just-before-is-reported
  (is (= 1 (conditional-count "(is (= 200 status)) (when (= 201 status) (is (= :ok body)))"))
      "another condition was asserted")
  (is (= 1 (conditional-count "(is ready?) (when-not ready? (is (= :ok body)))"))
      "opposite condition was asserted")
  (is (= 1 (conditional-count "(when ready? (is (= :ok body))) (is ready?)"))
      "assertion comes after the guard")
  (is (= 1 (conditional-count "(is @ready?) (reset! ready? false) (when @ready? (is (= :ok body)))"))
      "a form in between may change the condition")
  (is (= 1 (conditional-count "(println ready?) (when ready? (is (= :ok body)))"))
      "only an assertion checks the condition")
  (is (= 1 (conditional-count "(is ready?) (when-let [ready? (f)] (is (= :ok ready?)))"))
      "a binding guard tests a value of its own")
  (is (= 1 (conditional-count "(is ready?) (let [ready? (f)] (when ready? (is (= :ok body))))"))
      "an inner scope may rebind the name"))

(deftest guard-after-an-assertion-in-another-form-is-reported
  (is (= 1 (last (counts (str referred-ns "(deftest t (or (is ready?) (when ready? (is (= :ok body)))))"))))
      "or runs the guard only when the assertion fails"))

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

(deftest wildcard-import-keeps-same-name-wrapper-findings
  (is (= [1 1 2]
         (counts (str "(ns app.check (:require [my.test :refer :all]))" bad-test) wrapper-config))))

(deftest use-keeps-same-name-wrapper-findings
  (is (= [1 1 2]
         (counts (str "(ns app.check (:use my.test))" bad-test) wrapper-config))))

(deftest local-bindings-keep-mapped-wrapper-findings
  (is (= [1 1 2]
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

(deftest conditional-alias-keeps-findings
  (let [{:keys [results errors]}
        (temp-project/run-group tests/group
                                {"app/check.cljc" "(ns app.check
  (:require #?(:clj [clojure.test :as t] :cljs [my.test :as t])))
(t/deftest the-check (t/is true \"m\"))"})]
    (is (= [1 1] (mapv #(count (get results %))
                       [:deftest-leading-article :assertion-message-inline])))
    (is (not (str/includes? errors "WARN")))))

(deftest use-macros-keeps-test-findings
  (is (= [1 1 1]
         (counts "(ns app.check (:use-macros [cljs.test :only [deftest is testing]]))
(deftest the-check (is true \"m\") (when ready (is true)))"))))

(deftest conditional-refers-from-test-and-wrapper-keep-findings
  (is (= [1 1 2]
         (counts (str "(ns app.check
  (:require #?(:clj [clojure.test :refer [deftest is]]
               :cljs [my.test :refer [deftest is]])))" bad-test)))))

(deftest test-macro-alias-beside-regular-alias-keeps-findings
  (is (= [1 1 2]
         (counts "(ns app.check (:require [my.test :as t]) (:require-macros [cljs.test :as t]))
(t/deftest the-check (t/is ok \"m\") (when ready (t/is ok)) (t/is (if ready ok false)))"))))

(deftest nested-conditional-inside-splice-keeps-findings
  (is (= [1 1 2]
         (counts (str "(ns app.check
  (:require #?@(:clj [#?(:clj [clojure.test :refer [deftest is]]
                         :cljs [my.test :refer [deftest is]])]
                :cljs [[cljs.test :refer [deftest is]]])))" bad-test)))))

(deftest unknown-alias-keeps-findings
  (is (= [1 1 2]
         (counts "(ns app.check)
(t/deftest the-check (t/is ok \"m\") (when ready (t/is ok)) (t/is (if ready ok false)))"))))

(deftest fully-qualified-non-test-heads-are-left-alone
  (is (= [0 0 0]
         (counts "(ns app.check)
(my.validation/deftest the-check (my.validation/is ok \"m\"))
(when ready (my.validation/is ok)) (my.validation/is (if ready ok false))"))))

(deftest declared-names-hide-unqualified-heads
  (is (= [0 0 0]
         (counts (str referred-ns "(declare other is deftest testing)" bad-test)))))

(deftest other-def-forms-hide-unqualified-heads
  (is (= [0 0 0]
         (counts (str referred-ns "(defmulti is identity) (defcustom deftest check)" bad-test)))))

(deftest metadata-on-definitions-keeps-shadowing
  (is (= [0 0 0]
         (counts (str referred-ns "^:private (defn ^:private ^:custom is [x] x) (def ^:private deftest check)" bad-test)))))

(deftest nested-definitions-do-not-hide-heads
  (is (= [1 1 2]
         (counts (str referred-ns "(defn helper [] (def is check)) [defn is]" bad-test)))))

(deftest later-definitions-hide-heads
  (is (= [0 0 0]
         (counts (str referred-ns bad-test "(def is check) (def deftest check)")))))

(deftest macro-refers-from-non-test-namespace-keep-findings
  (is (= [1 1 2]
         (counts (str "(ns app.check (:require-macros [my.validation :refer [deftest is]]))" bad-test)))))

(deftest test-macro-refer-beside-regular-refer-keeps-findings
  (is (= [1 1 2]
         (counts (str "(ns app.check (:require [my.validation :refer [deftest is]])
  (:require-macros [cljs.test :refer [deftest is]]))" bad-test)))))

(deftest unrelated-macro-alias-is-left-alone
  (is (= [0 0 0]
         (counts "(ns app.check (:require-macros [my.validation :as t]))
(t/deftest the-check (t/is ok \"m\") (when ready (t/is ok)))"))))

(deftest mapped-renamed-alias-uses-target-role
  (is (= [1 1 2]
         (counts "(ns app.check (:require [my.test :as mt]))
(mt/check the-check (mt/verify ok \"m\") (when ready (mt/verify ok)) (mt/verify (if ready ok false)))"
                 {:lint-as {'my.test/check 'cljs.test/deftest
                            'my.test/verify 'cljs.test/is}}))))

(deftest mapped-renamed-refer-uses-target-role
  (is (= [1 1 2]
         (counts "(ns app.check (:require [my.test :refer [check verify]]))
(check the-check (verify ok \"m\") (when ready (verify ok)) (verify (if ready ok false)))"
                 {:lint-as {'my.test/check 'cljs.test/deftest
                            'my.test/verify 'cljs.test/is}}))))

(deftest dotted-alias-uses-imported-namespace
  (is (= [1 1 0]
         (counts "(ns app.check (:require [cljs.test :as test.alias]))
(test.alias/deftest the-check (test.alias/is ok \"m\"))"))))

(deftest unrelated-refers-do-not-hide-qualified-heads
  (is (= [1 1 0]
         (counts "(ns app.check (:require [my.validation :refer [is deftest]]))
(cljs.test/deftest the-check (cljs.test/is ok \"m\"))"))))

(deftest unrelated-names-do-not-hide-test-heads
  (is (= [1 1 2]
         (counts (str referred-ns "(def other check) (let [other check]" bad-test ")")))))

(deftest non-symbol-heads-are-left-alone
  (is (= [0 0 0] (counts "(:is ok \"m\") (\"is\" ok \"m\") ((factory) ok \"m\")"))))

(deftest parameter-in-another-arity-keeps-assertion-finding
  (is (= [0 1 0]
         (counts (str referred-ns "(defn helper ([] (is true \"m\")) ([is] is))")))
      "parameter in another arity does not hide an assertion"))

(deftest later-binding-keeps-initializer-assertion-finding
  (is (= [0 1 0]
         (counts (str referred-ns "(let [result (is true \"m\") is validate] result)")))
      "binding does not hide an assertion before its scope begins"))

(deftest renamed-non-test-refer-keeps-assertion-finding
  (is (= [0 1 0]
         (counts "(ns app.check (:require [my.validation :refer [is] :rename {is validate}]
                                       [clojure.test :refer :all]))
(is true \"m\")"))
      "renamed validation refer does not hide the test assertion"))

(deftest many-assertions-do-not-scan-local-bindings
  (let [calls (atom 0)
        source (str referred-ns "(deftest bulk-check " (str/join " " (repeat 2000 "(is (= 1 1))")) ")")
        {:keys [results errors]}
        (with-redefs [heads/locally-bound? (fn [& _] (swap! calls inc) false)
                      heads/binding-scopes (fn [& _] (swap! calls inc) [])]
          (temp-project/run-group tests/group {"app/check.cljs" source}))]
    (is (= [0 0 0] (mapv #(count (get results %))
                         [:deftest-leading-article :assertion-message-inline :conditional-assertion]))
        "bulk test has no findings")
    (is (not (str/includes? errors "WARN"))
        "bulk test analyzes without errors")
    (is (zero? @calls)
        "2,000 assertions require no local-binding resolver calls")))

(deftest conditional-alias-namespace-stays-checked
  (is (= [1 1 2]
         (counts (str "(ns app.check-test (:require [#?(:clj clojure.test :cljs cljs.test) :as t]))\n"
                      "(t/deftest the-check (t/is true \"m\") (when ready (t/is true)) (t/is (if ready ok false)))")
                 {}))
      "an alias the reader could not read is unknown, so its heads are checked"))

(deftest qualified-definition-does-not-hide-bare-test-name
  (doseq [definition ["(defmethod validation/is :ready [x] true)" "(s/def my.validation/is boolean?)"]]
    (is (= [0 1 1]
           (counts (str "(ns app.check-test (:require [cljs.test :refer-macros [is]]))\n"
                        definition "\n"
                        "(is true \"m\")\n(when ready (is true))")
                   {}))
        definition)))

(deftest alias-beside-conditional-macro-import-stays-checked
  (is (= [1 1 1]
         (counts (str "(ns app.check-test (:require [app.helpers :as t]) #?(:cljs (:require-macros [cljs.test :as t])))\n"
                      "#?(:cljs (t/deftest the-check (t/is true \"m\") (when ready (t/is true))))")
                 {}))
      "a known alias cannot show what t/ means while the ns form hides imports"))

(deftest known-non-test-alias-without-conditional-is-left-alone
  (is (= [0 0 0]
         (counts (str "(ns app.check-test (:require [app.helpers :as t]))\n"
                      "(t/deftest the-check (t/is true \"m\") (when ready (t/is true)))")
                 {}))))

(deftest conditional-outside-ns-form-keeps-known-alias
  (is (= [0 0 0]
         (counts (str "(set! *warn-on-reflection* #?(:clj true :cljs false))\n"
                      "(ns app.check-test (:require [app.helpers :as t]))\n"
                      "(t/deftest the-check (t/is true \"m\") (when ready (t/is true)))")
                 {}))
      "only a conditional inside the ns form hides imports"))

(deftest dotted-alias-beside-conditional-macro-import-stays-checked
  (is (= [1 1 1]
         (counts (str "(ns app.check-test (:require [app.helpers :as test.alias])"
                      " #?(:cljs (:require-macros [cljs.test :as test.alias])))\n"
                      "#?(:cljs (test.alias/deftest the-check (test.alias/is true \"m\")"
                      " (when ready (test.alias/is true))))")
                 {}))
      "a dotted alias is an alias, not a full namespace name"))

(deftest metadata-keyed-core-call-keeps-js-hint
  (is (= 1 (count (get-in (temp-project/run-group
                           tests/group
                           {"app/check_test.cljs" "(ns app.check-test) (deftest check (let [^js value (load)] (count [value])))"})
                          [:results :js-hint-in-test])))
      "core call treats collection value as data and needs no js hint")
  (let [result (temp-project/run-group
                tests/group
                {"app/check_test.cljs" "(ns app.check-test (:require [cljs.test :refer [deftest]])) (deftest check (fn [{:keys [^:local count]}] (let [^js value (load)] (count [value]))))"})]
    (is (empty? (get-in result [:results :js-hint-in-test]))
        "metadata wrapped local call may treat first vector as bindings")))

(deftest local-equality-precedes-explicit-core-refer-in-conditional-assertion
  (is (= ["(if flag expected-a expected-b)"]
         (->> (findings "(ns app.core-test
                             (:require [cljs.core :refer [=]]
                                       [cljs.test :refer [is]]
                                       [app.checks :as checks]))
                           (let [= checks/=]
                             (is (= :mode (if flag expected-a expected-b))))")
              :conditional-assertion
              (mapv :form)))
      "local equality does not supply core comparison assertion exemption"))

(defn- computed-color-findings [form]
  (:computed-color-literal (findings (str "(ns app.banner-test)\n" (pr-str form)))))

(defn- assert-computed-foreground [color]
  (computed-color-findings (list 'is (list '= color '(.-color (js/getComputedStyle banner))))))

(deftest reports-short-hex-foreground
  (is (= ["(is (= \"#abc\" (.-color (js/getComputedStyle banner))))"]
         (mapv :form (assert-computed-foreground "#abc")))))

(deftest reports-short-hex-with-alpha
  (is (= 1 (count (assert-computed-foreground "#aBc8")))))

(deftest reports-long-hex-foreground
  (is (= 1 (count (assert-computed-foreground "#AABBCC")))))

(deftest reports-long-hex-with-alpha
  (is (= 1 (count (assert-computed-foreground "#AABBCC80")))))

(deftest reports-rgb-border-from-bound-style
  (is (= 1 (count (computed-color-findings
                   '(deftest banner-uses-notice-edge
                      (render! [banner {:kind :notice}])
                      (let [style (js/getComputedStyle (s/get-by-role "status"))]
                        (is (= "rgb(245, 166, 35)" (.-borderTopColor style))))))))))

(deftest reports-rgba-after-property-read
  (is (= 1 (count (computed-color-findings
                   '(is (= (.getPropertyValue (.getComputedStyle js/window banner) "background-color")
                           "RGBA(12, 34, 56, 0.5)")))))))

(deftest reports-hsl-from-when-let-style
  (is (= 1 (count (computed-color-findings
                   '(when-let [style (.getComputedStyle js/window banner)]
                      (is (= "hsl(32, 90%, 50%)" (.getPropertyValue style "color")))))))))

(deftest reports-hsla-from-if-let-style
  (is (= 1 (count (computed-color-findings
                   '(if-let [style (js/getComputedStyle banner)]
                      (is (= "hsla(32, 90%, 50%, 0.5)" (.-backgroundColor style)))
                      (is false)))))))

(deftest reports-color-in-mapped-assertion
  (let [source "(ns app.banner-test (:require [app.test :as t]))
                (t/check (= \"#abc\" (.-color (js/getComputedStyle banner))))"]
    (is (= 1 (count (:computed-color-literal (findings source {:lint-as {'app.test/check 'cljs.test/is}})))))))

(deftest leaves-transparent-foreground-alone
  (doseq [color ["transparent" "rGbA(0, 0, 0, 0)" "#0000" "#00000000"]]
    (is (empty? (assert-computed-foreground color))
        color)))

(deftest leaves-pure-white-foreground-alone
  (doseq [color ["#FfF" "#FFFfff" "#ffff" "#FFFFFFFF" "rgb(255, 255, 255)" "RGBA(255,255,255, 1)"]]
    (is (empty? (assert-computed-foreground color))
        color)))

(deftest leaves-pure-black-foreground-alone
  (doseq [color ["#000" "#000000" "#000F" "#000000ff" "rgb(0, 0, 0)" "rgba(0,0,0, 1)"]]
    (is (empty? (assert-computed-foreground color))
        color)))

(deftest leaves-theme-map-lookup-alone
  (is (empty? (computed-color-findings '(is (= "#ff0000" (:color theme)))))))

(deftest leaves-resolved-token-comparison-alone
  (is (empty? (computed-color-findings '(is (= (token-color tokens/notice-edge) (.-color (js/getComputedStyle el))))))))

(deftest leaves-computed-color-in-production-file-alone
  (is (empty? (:computed-color-literal
               (findings "(ns app.banner) (is (= \"#abc\" (.-color (js/getComputedStyle banner))))")))))

(deftest leaves-computed-color-in-comment-alone
  (is (empty? (computed-color-findings '(comment (is (= "#abc" (.-color (js/getComputedStyle banner)))))))))

(deftest leaves-quoted-color-assertion-alone
  (doseq [source ["'(is (= \"#abc\" (.-color (js/getComputedStyle el))))"
                  "(quote (is (= \"#abc\" (.-color (js/getComputedStyle el)))))"]]
    (is (empty? (:computed-color-literal (findings (str "(ns app.banner-test) " source))))
        source)))

(deftest leaves-multiple-equality-arguments-alone
  (is (empty? (computed-color-findings '(is (= "#abc" (.-color (js/getComputedStyle el)) other))))))

(deftest leaves-nested-comparison-alone
  (is (empty? (computed-color-findings '(is (not (= "#abc" (.-color (js/getComputedStyle el)))))))))

(deftest leaves-embedded-color-literals-alone
  (doseq [value ["1px solid #abc" "color: rgb(1,2,3)" "rgb(1,2,3) rgb(4,5,6)" "rgb(1,2,3) solid" "#abcd0"]]
    (is (empty? (assert-computed-foreground value))
        value)))

(deftest leaves-non-color-field-alone
  (is (empty? (computed-color-findings '(is (= "#abc" (.-colorScheme (js/getComputedStyle el))))))))

(deftest leaves-non-color-property-alone
  (is (empty? (computed-color-findings '(is (= "#abc" (.getPropertyValue (js/getComputedStyle el) "color-scheme")))))))

(deftest leaves-style-from-unrelated-receiver-alone
  (is (empty? (computed-color-findings '(is (= "#abc" (.-color (.getComputedStyle widget el))))))))

(deftest leaves-style-from-helper-alone
  (is (empty? (computed-color-findings '(let [style (computed-style el)] (is (= "#abc" (.-color style))))))))

(deftest leaves-threaded-style-alone
  (is (empty? (computed-color-findings '(let [style (-> el js/getComputedStyle)] (is (= "#abc" (.-color style))))))))

(deftest leaves-shadowing-parameter-alone
  (is (empty? (computed-color-findings
               '(let [s (js/getComputedStyle el)] (fn [s] (is (= "#abc" (.-color s)))))))))

(deftest reports-color-through-type-hinted-binding
  (let [source "(ns app.banner-test)
                (let [^js style (js/getComputedStyle el)]
                  (is (= \"#abc\" (.-color ^js style))))"]
    (is (= 1 (-> source findings :computed-color-literal count)))))

(deftest uses-earlier-style-binding-in-later-initializer
  (is (= 1 (count (computed-color-findings
                   '(let [s (js/getComputedStyle el)
                          checked (is (= "#abc" (.-color s)))]
                      checked))))))

(deftest leaves-if-let-else-outside-binding-scope
  (let [source "(ns app.banner-test)
                (if-let [s (js/getComputedStyle el)] :ok (is (= \"#abc\" (.-color s))))"]
    (is (empty? (-> source findings :computed-color-literal)))))

(deftest leaves-when-some-style-alone
  (let [source "(ns app.banner-test)
                (when-some [s (js/getComputedStyle el)] (is (= \"#abc\" (.-color s))))"]
    (is (empty? (-> source findings :computed-color-literal)))))

(deftest reports-computed-color-alongside-inline-message
  (let [result (findings "(ns app.banner-test) (is (= \"#abc\" (.-color (js/getComputedStyle el))) \"foreground\")")]
    (is (= [1 1] (mapv #(count (get result %)) [:computed-color-literal :assertion-message-inline])))))

(deftest counts-computed-color-findings-in-summary
  (let [result {:computed-color-literal (assert-computed-foreground "#abc")}]
    (is (some #{["Computed color literal:" 1]} (group/summary-lines tests/group result)))))

(deftest keeps-computed-color-rule-off-by-default
  (is (= :off (:computed-color-literal (group/default-levels tests/group)))))

(deftest leaves-color-set-by-test-alone
  (let [source "(ns app.card-test)
                (deftest card-title-uses-accent
                  (.setProperty (.-style card) \"--card-accent\" \"rgb(0, 38, 255)\")
                  (is (= \"rgb(0,38,255)\" (.-color (js/getComputedStyle title)))))"]
    (is (empty? (-> source findings :computed-color-literal)))))

(deftest leaves-color-asserted-twice-in-test-alone
  (let [source "(ns app.card-test)
                (deftest cards-use-notice-edge
                  (t/is (= \"#f5a623\" (.-borderTopColor (js/getComputedStyle first-card))))
                  (t/is (= \"rgb(245, 166, 35)\" (.-borderTopColor (js/getComputedStyle second-card)))))"]
    (is (empty? (-> source findings :computed-color-literal)))))

(deftest leaves-color-set-in-hex-and-asserted-in-rgb-alone
  (let [source "(ns app.swatch-test)
                (deftest swatch-uses-given-color
                  (render! [swatch {:style {:color \"#0026FF\"}}])
                  (is (= \"rgb(0, 38, 255)\" (.-color (js/getComputedStyle swatch-element)))))"]
    (is (empty? (-> source findings :computed-color-literal)))))

(deftest reports-color-repeated-only-in-other-test
  (let [source "(ns app.card-test)
                (deftest first-card-uses-notice-edge
                  (is (= \"#f5a623\" (.-borderTopColor (js/getComputedStyle first-card)))))
                (deftest second-card-uses-notice-edge
                  (is (= \"#f5a623\" (.-borderTopColor (js/getComputedStyle second-card)))))"]
    (is (= 2 (-> source findings :computed-color-literal count)))))

(deftest leaves-custom-property-alone
  (let [source "(ns app.tokens-test)
                (is (= \"#1a73e8\" (.getPropertyValue (js/getComputedStyle root) \"--brand-color\")))"]
    (is (empty? (-> source findings :computed-color-literal)))))

(deftest reports-vendor-prefixed-color-property
  (let [source "(ns app.number-test)
                (is (= \"#0026ff\" (.getPropertyValue (js/getComputedStyle n \"::before\") \"-webkit-text-fill-color\")))"]
    (is (= 1 (-> source findings :computed-color-literal count)))))

(deftest leaves-color-set-in-space-syntax-alone
  (let [source "(ns app.swatch-test)
                (deftest swatch-uses-given-color
                  (.setProperty (.-style swatch-element) \"--swatch\" \"rgb(0 38 255 / 0.5)\")
                  (is (= \"rgb(0, 38, 255)\" (.-color (js/getComputedStyle swatch-element)))))"]
    (is (empty? (-> source findings :computed-color-literal)))))

(deftest leaves-neutral-color-with-slash-alpha-alone
  (let [source "(ns app.paper-test)
                (is (= \"rgb(0 0 0 / 0)\" (.-backgroundColor (js/getComputedStyle paper))))
                (is (= \"rgba(255, 255, 255, 1.0)\" (.-color (js/getComputedStyle paper))))"]
    (is (empty? (-> source findings :computed-color-literal)))))

(deftest leaves-color-in-test-with-style-map-alone
  (let [source "(ns app.swatch-test)
                (deftest swatch-uses-given-color
                  (render! [:div {:style {:color \"red\"}} [swatch]])
                  (is (= \"rgb(255, 0, 0)\" (.-color (js/getComputedStyle swatch-element)))))"]
    (is (empty? (-> source findings :computed-color-literal)))))

(deftest leaves-color-in-test-setting-element-style-alone
  (let [source "(ns app.swatch-test)
                (deftest swatch-uses-given-color
                  (set! (.. swatch-element -style -color) \"red\")
                  (is (= \"rgb(255, 0, 0)\" (.-color (js/getComputedStyle swatch-element)))))"]
    (is (empty? (-> source findings :computed-color-literal)))))

(deftest leaves-color-in-test-with-embedded-color-alone
  (let [source "(ns app.card-test)
                (deftest card-border-uses-given-color
                  (render! [card {:border \"1px solid hsl(228, 100%, 50%)\"}])
                  (is (= \"rgb(0, 38, 255)\" (.-borderTopColor (js/getComputedStyle card-element)))))"]
    (is (empty? (-> source findings :computed-color-literal)))))

(deftest reports-color-when-other-test-sets-style
  (let [source "(ns app.card-test)
                (deftest card-renders-with-style
                  (render! [:div {:style {:color \"red\"}} [card]]))
                (deftest card-uses-notice-edge
                  (is (= \"#f5a623\" (.-borderTopColor (js/getComputedStyle card-element)))))"]
    (is (= 1 (-> source findings :computed-color-literal count)))))

(deftest leaves-color-set-by-fixture-alone
  (let [source "(ns app.card-test)
                (use-fixtures :each {:before #(inject-css! \".card { color: blue }\")})
                (deftest card-uses-injected-color
                  (is (= \"rgb(0, 0, 255)\" (.-color (js/getComputedStyle card)))))"]
    (is (empty? (-> source findings :computed-color-literal)))))

(deftest leaves-color-set-by-named-helper-alone
  (let [source "(ns app.card-test)
                (defn- render-tinted! [] (render! [:div {:style {:color \"blue\"}} [card]]))
                (deftest card-uses-tint
                  (render-tinted!)
                  (is (= \"rgb(0, 0, 255)\" (.-color (js/getComputedStyle card)))))"]
    (is (empty? (-> source findings :computed-color-literal)))))

(deftest reports-color-when-unnamed-helper-sets-style
  (let [source "(ns app.card-test)
                (defn- render-tinted! [] (render! [:div {:style {:color \"blue\"}} [card]]))
                (deftest card-uses-notice-edge
                  (render! [card])
                  (is (= \"#f5a623\" (.-borderTopColor (js/getComputedStyle card)))))"]
    (is (= 1 (-> source findings :computed-color-literal count)))))

(deftest leaves-color-in-multi-line-css-alone
  (let [source "(ns app.card-test)
                (deftest card-uses-sheet-color
                  (set! (.-textContent sheet) \".card {
                    border-color: #0026ff;
                  }\")
                  (is (= \"rgb(0, 38, 255)\" (.-borderTopColor (js/getComputedStyle card)))))"]
    (is (empty? (-> source findings :computed-color-literal)))))

(deftest leaves-color-set-through-style-attribute-alone
  (let [source "(ns app.card-test)
                (deftest card-uses-attribute-color
                  (.setAttribute card \"style\" \"border: solid\")
                  (is (= \"rgb(0, 38, 255)\" (.-borderTopColor (js/getComputedStyle card)))))"]
    (is (empty? (-> source findings :computed-color-literal)))))

(deftest leaves-color-set-through-style-helper-alone
  (let [source "(ns app.card-test)
                (deftest card-uses-helper-color
                  (gstyle/setStyle card \"border\" \"solid\")
                  (is (= \"rgb(0, 38, 255)\" (.-borderTopColor (js/getComputedStyle card)))))"]
    (is (empty? (-> source findings :computed-color-literal)))))

(deftest leaves-color-set-by-named-fixture-alone
  (let [source "(ns app.card-test)
                (defn- with-accent [f]
                  (.setProperty (.. js/document -documentElement -style) \"--accent\" \"rgb(0, 38, 255)\")
                  (f))
                (use-fixtures :each with-accent)
                (deftest card-uses-accent
                  (is (= \"rgb(0, 38, 255)\" (.-color (js/getComputedStyle card)))))"]
    (is (empty? (-> source findings :computed-color-literal)))))

(deftest leaves-color-set-by-nested-helper-alone
  (let [source "(ns app.card-test)
                (defn- styled-host [child] [:div {:style {:color \"rgb(0, 38, 255)\"}} child])
                (defn- render-card! [] (render! [styled-host [card]]))
                (deftest card-uses-host-color
                  (render-card!)
                  (is (= \"rgb(0, 38, 255)\" (.-color (js/getComputedStyle card)))))"]
    (is (empty? (-> source findings :computed-color-literal)))))

(deftest leaves-color-set-by-reader-conditional-fixture-alone
  (let [source "(ns app.card-test)
                #?(:cljs (use-fixtures :each {:before #(set! (.. js/document -body -style -color) \"blue\")}))
                (deftest card-uses-body-color
                  (is (= \"rgb(0, 0, 255)\" (.-color (js/getComputedStyle card)))))"]
    (is (empty? (-> source findings :computed-color-literal)))))

(deftest leaves-color-from-definition-with-two-metadata-tags-alone
  (let [source "(ns app.card-test)
                (def ^:private ^:dynamic *themed* \"rgb(0, 38, 255)\")
                (deftest card-uses-themed-color
                  (render! [:div {:data-color *themed*} [card]])
                  (is (= \"rgb(0, 38, 255)\" (.-color (js/getComputedStyle card)))))"]
    (is (empty? (-> source findings :computed-color-literal)))))
