(ns cljs-patrol.ns-imports-review-test
  (:require
   [cljs-patrol.group :as group]
   [cljs-patrol.groups.comments :as comments]
   [cljs-patrol.groups.idioms :as idioms]
   [cljs-patrol.groups.re-frame :as re-frame]
   [cljs-patrol.groups.react-testing-library-cljs :as rtl]
   [cljs-patrol.groups.spade :as spade]
   [cljs-patrol.groups.tests :as tests]
   [cljs-patrol.parser :as parser]
   [cljs-patrol.temp-project :as project]
   [clojure.test :refer [deftest is]]
   [rewrite-clj.zip :as z]))

(defn- idiom-findings
  ([source rule] (idiom-findings source rule "cljc"))
  ([source rule extension]
   (get-in (project/run-group (idioms/make-group nil true) {(str "app." extension) source}) [:results rule])))

(defn- assertion-count [ns-source]
  (count (get-in (project/run-group (tests/make-group nil true)
                                    {"app.clj" (str ns-source " (is true \"message\")")})
                 [:results :assertion-message-inline])))

(defn- isolated-import [libspec]
  (let [info (parser/find-ns-info
              (z/of-string (str "(ns app (:require " libspec " [clojure.core :as c :refer [keep]]))")))]
    (is (= "app" (:ns-name info))
        "valid namespace name survives malformed import")
    (is (= {"c" "clojure.core"} (:aliases info))
        "valid alias survives without importing malformed alias")
    (is (= {"keep" "clojure.core"} (:refers info))
        "valid refer survives without importing malformed names")
    (is (= {} (:macro-refers info))
        "malformed macro names stay unresolved")
    (is (= :all (:shadowed-core info))
        "malformed imports keep core names uncertain")))

(deftest malformed-refer-keeps-file-analysis
  (isolated-import "[foo :refer :bogus]")
  (is (= 1 (assertion-count "(ns app (:require [foo :refer :bogus]))"))
      "malformed refer keeps assertion finding"))

(deftest malformed-exclude-keeps-file-analysis
  (isolated-import "[foo :exclude :bogus]")
  (is (= 1 (assertion-count "(ns app (:require [foo :exclude :bogus]))"))
      "malformed exclude keeps assertion finding"))

(deftest malformed-rename-keeps-file-analysis
  (isolated-import "[foo :rename [x y]]")
  (is (= 1 (assertion-count "(ns app (:require [foo :rename [x y]]))"))
      "malformed rename keeps assertion finding"))

(deftest malformed-namespace-name-is-conservative
  (is (= {:ns-name "unknown"
          :aliases {}
          :refers {}
          :shadowed-core :all}
         (parser/find-ns-info (z/of-string "(ns [app] (:require [foo :as f]))")))
      "malformed namespace discards partial imports"))

(deftest unreadable-namespace-value-is-conservative
  (isolated-import "[foo :rename {x}]"))

(deftest branch-alias-does-not-suggest-core-rewrite
  (is (empty? (idiom-findings "(ns app (:require #?(:cljs [cljs.core :as c] :clj [other.core :as c])))
#?(:clj (vec (c/map f xs)))" :vec-of-map-filter))
      "clj alias names other library"))

(deftest renamed-filter-does-not-become-map
  (is (empty? (idiom-findings "(ns app (:refer-clojure :exclude [map])
  (:require [clojure.core :refer [filter] :rename {filter map}]))
(vec (map odd? [1 2]))" :vec-of-map-filter "clj"))
      "renamed filter retains filtering semantics"))

(deftest bb-branch-keeps-written-binding-check
  (is (= 1 (count (idiom-findings "(ns app) #?(:bb (let [!x 1] !x))" :bang-prefixed-binding)))
      "bb branch retains written finding"))

(deftest node-branch-keeps-written-binding-check
  (is (= 1 (count (idiom-findings "(ns app) #?(:node (let [!x 1] !x))" :bang-prefixed-binding)))
      "node branch retains written finding"))

(deftest default-only-feature-keeps-written-binding-check
  (is (= 1 (count (idiom-findings "(ns app) #?(:default-only (let [!x 1] !x))" :bang-prefixed-binding)))
      "default-only feature retains written finding"))

(deftest custom-feature-keeps-written-binding-check
  (is (= 1 (count (idiom-findings "(ns app) #?(:custom (let [!x 1] !x))" :bang-prefixed-binding)))
      "custom feature retains written finding"))

(deftest untracked-feature-requires-import-agreement
  (is (empty? (idiom-findings "(ns app (:require #?(:cljs [cljs.core :as c] :clj [other.core :as c])))
#?(:bb (vec (c/map f xs)))" :vec-of-map-filter))
      "conflicting tracked imports prevent custom branch rewrite"))

(deftest untracked-feature-keeps-agreed-imports
  (is (= 1 (count (idiom-findings "(ns app (:require [clojure.core :as c]))
#?(:bb (vec (c/map f xs)))" :vec-of-map-filter)))
      "matching tracked imports permit custom branch rewrite"))

(deftest conditional-body-require-shadows-core
  (is (empty? (idiom-findings "(ns app) #?(:clj (do (require '[other :refer [cond]])))
#?(:clj (cond ok 1 :else nil))" :cond-else-nil))
      "nested require makes core identity uncertain"))

(deftest conditional-body-use-shadows-core
  (is (empty? (idiom-findings "(ns app) #?(:clj (do (use 'other)))
#?(:clj (cond ok 1 :else nil))" :cond-else-nil))
      "nested use makes core identity uncertain"))

(deftest conditional-body-refer-shadows-core
  (is (empty? (idiom-findings "(ns app) #?(:clj (do (refer 'other)))
#?(:clj (cond ok 1 :else nil))" :cond-else-nil))
      "nested refer makes core identity uncertain"))

(deftest conditional-body-import-shadows-core
  (is (empty? (idiom-findings "(ns app) #?(:clj (do (import 'other.cond)))
#?(:clj (cond ok 1 :else nil))" :cond-else-nil))
      "nested import makes core identity uncertain"))

(deftest quoted-namespace-change-keeps-core-check
  (is (= 1 (count (idiom-findings "(ns app) #?(:clj (do '(require '[other :refer [cond]])))
#?(:clj (cond ok 1 :else nil))" :cond-else-nil)))
      "quoted import does not change namespace"))

(deftest malformed-alias-is-conservative
  (isolated-import "[foo :as [:f]]"))

(deftest malformed-rename-source-is-conservative
  (isolated-import "[foo :rename {:x y}]"))

(deftest malformed-rename-target-is-conservative
  (isolated-import "[foo :rename {x :y}]"))

(deftest malformed-selected-name-is-conservative
  (isolated-import "[foo :refer [:x]]"))

(deftest malformed-macro-selection-is-conservative
  (isolated-import "[foo :refer-macros :bogus]"))

(deftest malformed-libspec-is-conservative
  (isolated-import "[:foo :as f]"))

(deftest malformed-prefix-is-conservative
  (isolated-import "(:foo [bar :as b])"))

(deftest malformed-prefix-child-is-conservative
  (isolated-import "(foo [:bar :as b])"))

(deftest renamed-constant-retains-original-identity
  (let [results (:results
                 (project/run-group
                  (tests/make-group nil true)
                  {"app/messages.clj" "(ns app.messages) (def missing-file \"File missing\")"
                   "app/messages_test.clj"
                   "(ns app.messages-test (:require [app.messages :refer [missing-file] :rename {missing-file map}]
  [clojure.test :refer [deftest is]]))
(deftest missing-file-copy (is (= \"File missing\" map)))"}))]
    (is (= 1 (count (:literal-constant-assertion results)))
        "renamed constant resolves to original definition")))

(deftest branch-constant-uses-branch-alias
  (let [results (:results
                 (project/run-group
                  (tests/make-group nil true)
                  {"app/messages.clj" "(ns app.messages) (def missing-file \"File missing\")"
                   "app/messages_test.cljc"
                   "(ns app.messages-test (:require #?(:clj [app.messages :as m] :cljs [other.messages :as m])
  [clojure.test :refer [deftest is]]))
#?(:clj (deftest missing-file-copy (is (= \"File missing\" m/missing-file))))"}))]
    (is (= 1 (count (:literal-constant-assertion results)))
        "clj alias resolves constant from clj namespace")))

(deftest keyword-lookup-uses-regular-platform-alias
  (let [root (z/of-string "(ns app (:require #?(:clj [clj.events :as e] :cljs [cljs.events :as e])))
#?(:clj [::e/ready])")
        loc (->> (iterate z/next root) (take-while (complement z/end?))
                 (filter #(= :vector (z/tag %))) last)]
    (is (= {:kw :clj.events/ready
            :dynamic? false}
           (parser/extract-kw-at loc (parser/find-ns-info root)))
        "keyword lookup selects regular clj alias")))

(deftest renamed-style-call-retains-original-identity
  (let [results (:results
                 (project/run-group spade/group
                                    {"app/styles.cljs" "(ns app.styles) (defclass heading [] {:color :red})"
                                     "app/views.cljs" "(ns app.views (:require [app.styles :refer [heading]
  :rename {heading map}])) (map)"}))]
    (is (empty? (:unused-styles results))
        "renamed call marks original style used")))

(deftest renamed-query-retains-original-identity
  (let [results (:results
                 (project/run-group rtl/group
                                    {"app/views_test.cljs"
                                     "(ns app.views-test (:require [react-testing-library-cljs.screen
  :refer [get-by-text] :rename {get-by-text map}]))
(is (some? (map \"Save\")))"}))]
    (is (= [(str "react-testing-library-cljs.screen/get-by-text throws on a miss, so this check never fails. "
                 "Use react-testing-library-cljs.screen/query-by-text.")]
           (mapv :hint (:get-by-presence-check results)))
        "renamed throwing query suggests fully qualified query twin")))

(deftest branch-comment-uses-branch-alias
  (let [results (:results
                 (project/run-group comments/group
                                    {"app/core.cljc"
                                     "(ns app.core (:require #?(:clj [api.core :as api] :cljs [other.core :as o])))
#?(:clj (do
;; (api/save x)
x))"}))]
    (is (= 1 (count (:commented-out-code results)))
        "clj comment resolves alias unavailable on cljs")))

(deftest empty-selected-import-is-valid
  (is (= "app" (:ns-name (parser/find-ns-info (z/of-string "(ns app (:require [foo :refer []]))"))))
      "empty selection keeps namespace identity"))

(deftest empty-rename-map-is-valid
  (is (= "app" (:ns-name (parser/find-ns-info (z/of-string "(ns app (:require [foo :rename {}]))"))))
      "empty rename keeps namespace identity"))

(deftest dynamic-keyword-vector-stays-dynamic
  (is (= {:kw nil
          :dynamic? true}
         (parser/extract-kw-at (z/of-string "[event payload]") {:ns-name "app"}))
      "symbol event remains dynamic"))

(deftest fully-qualified-constant-keeps-identity
  (let [results (:results
                 (project/run-group
                  (tests/make-group nil true)
                  {"app/messages.clj" "(ns app.messages) (def missing-file \"File missing\")"
                   "app/messages_test.clj"
                   "(ns app.messages-test (:require [clojure.test :refer [deftest is]]))
(deftest missing-file-copy (is (= \"File missing\" app.messages/missing-file)))"}))]
    (is (= 1 (count (:literal-constant-assertion results)))
        "fully qualified constant needs no alias")))

(deftest discarded-namespace-change-keeps-core-check
  (is (= 1 (count (idiom-findings "(ns app) #?(:clj (do #_(require '[other :refer [cond]])))
#?(:clj (cond ok 1 :else nil))" :cond-else-nil)))
      "discarded import does not change namespace"))

(deftest commented-namespace-change-keeps-core-check
  (is (= 1 (count (idiom-findings "(ns app) #?(:clj (comment (require '[other :refer [cond]])))
#?(:clj (cond ok 1 :else nil))" :cond-else-nil)))
      "commented import does not change namespace"))

(deftest qualified-core-lookalike-keeps-unknown-binding-hint
  (let [results (:results
                 (project/run-group tests/group
                                    {"app/check_test.cljs"
                                     "(ns app.check-test (:require [other.macros :as m]))
(deftest check (m/let [^js value (load)] (consume value)))"}))]
    (is (empty? (:js-hint-in-test results))
        "qualified lookalike does not establish core binding semantics")))

(deftest qualified-division-var-keeps-project-identity
  (let [results (:results
                 (project/run-group idioms/group
                                    {"app/ops.cljs" "(ns app.ops) (defn / [xs] xs)"
                                     "app/views.cljs" "(ns app.views) (first (sort (app.ops// xs)))"}))]
    (is (= 1 (count (:nested-call-chain results)))
        "qualified division var resolves to project function")))

(deftest same-namespace-style-call-finds-other-file
  (let [results (:results
                 (project/run-group spade/group
                                    {"app/styles.cljs" "(ns app.styles) (defclass heading [] {:color :red})"
                                     "app/styles_extra.cljs" "(ns app.styles) (heading)"}))]
    (is (empty? (:unused-styles results))
        "unqualified call finds style declared in another file")))

(defn- re-frame-form [handler source]
  (let [info (parser/find-ns-info (z/of-string "(ns app (:require [app.events :as e]))"))]
    ((get (group/parse-handlers re-frame/group) handler) (z/of-string source) info "app.cljs")))

(deftest subscription-import-keeps-sugar-check
  (is (= [:sugar-mismatch]
         (mapv :type (:usages (re-frame-form :handle-list "(reg-sub ::e/value :=> last)"))))
      "imported subscription retains sugar finding"))

(deftest event-fx-import-keeps-return-check
  (is (= [:event-fx-empty]
         (mapv :type (:usages (re-frame-form :handle-list "(reg-event-fx ::e/value (fn [_ _] {}))"))))
      "imported effect event retains empty return finding"))

(deftest event-db-import-keeps-return-check
  (is (= [:event-db-empty]
         (mapv :type (:usages (re-frame-form :handle-list "(reg-event-db ::e/value (fn [_ _] nil))"))))
      "imported database event retains empty return finding"))

(deftest effect-import-keeps-handler-identity
  (is (= [::re-frame/reg-fx-fn]
         (mapv :type (:usages (re-frame-form :handle-list "(reg-fx ::e/value save)"))))
      "imported effect retains handler identity"))

(deftest dispatch-effect-uses-keyword-import
  (is (= [:app.events/ready]
         (mapv :kw (:usages (re-frame-form :handle-vector "[:dispatch [::e/ready]]"))))
      "dispatch tuple resolves regular alias"))

(deftest dispatch-many-keeps-only-literal-events
  (is (= [:app.events/ready :app.events/saved]
         (mapv :kw (:usages (re-frame-form :handle-vector
                                           "[:dispatch-n [[::e/ready] dynamic [event] [::missing/ready] [] [::e/saved]]]"))))
      "dispatch list ignores dynamic and unresolved events"))

(deftest delayed-dispatch-uses-keyword-import
  (is (= [:app.events/ready]
         (mapv :kw (:usages (re-frame-form :handle-vector "[:dispatch-later {:ms 10 :dispatch [::e/ready]}]"))))
      "delayed event resolves alias after delay option"))

(deftest subscription-signal-uses-keyword-import
  (is (= [:app.events/ready]
         (mapv :kw (:usages (re-frame-form :handle-token ":<- [::e/ready]"))))
      "signal input resolves regular alias"))

(deftest dynamic-subscription-signal-has-no-static-usage
  (is (empty? (:usages (re-frame-form :handle-token ":<- [signal]")))
      "dynamic signal supplies no static subscription identity"))

(deftest http-callback-uses-keyword-import
  (is (= [:app.events/ready]
         (mapv :kw (:usages (re-frame-form :handle-token ":on-success [::e/ready]"))))
      "http callback resolves regular alias"))

(deftest dynamic-http-callback-has-no-static-usage
  (is (empty? (:usages (re-frame-form :handle-token ":on-success [event]")))
      "dynamic callback supplies no static event identity"))

(deftest unresolved-subscription-signal-has-no-static-usage
  (is (empty? (:usages (re-frame-form :handle-token ":<- [::missing/ready]")))
      "unknown signal alias supplies no subscription identity"))

(deftest unresolved-http-callback-has-no-static-usage
  (is (empty? (:usages (re-frame-form :handle-token ":on-success [::missing/ready]")))
      "unknown callback alias supplies no event identity"))

(deftest untracked-namespace-change-shadows-core
  (is (empty? (idiom-findings "(ns app) #?(:bb (do (require '[other :refer [cond]])
(cond ok 1 :else nil)))" :cond-else-nil))
      "untracked namespace change keeps core identity uncertain"))

(deftest untracked-definition-shadows-core
  (is (empty? (idiom-findings "(ns app) #?(:bb (do (defmacro cond [& clauses] nil)
(cond ok 1 :else nil)))" :cond-else-nil))
      "untracked definition keeps core identity uncertain"))

(deftest untracked-core-exclusion-stays-conservative
  (is (empty? (idiom-findings "(ns app #?(:bb (:refer-clojure :exclude [cond])))
#?(:bb (cond ok 1 :else nil))" :cond-else-nil))
      "untracked core exclusion prevents rewrite"))

(deftest malformed-platform-import-keeps-untracked-core-uncertain
  (is (empty? (idiom-findings "(ns app #?(:clj (:require [foo :refer :bogus])))
#?(:bb (cond ok 1 :else nil))" :cond-else-nil))
      "malformed tracked imports stay conservative in untracked branch"))

(deftest branch-local-shadow-keeps-other-platform-core-check
  (is (= 1 (count (idiom-findings "(ns app) #?(:clj (defmacro cond [& clauses] nil))
#?(:cljs (cond ok 1 :else nil))" :cond-else-nil)))
      "clj definition does not hide cljs core idiom"))

(deftest mixed-rename-sources-keep-valid-neighbor
  (isolated-import "[foo :as f :rename {x y :bad good}]"))

(deftest mixed-rename-targets-keep-valid-neighbor
  (isolated-import "[foo :as f :rename {x y bad :wrong}]"))

(deftest unquoted-definition-shadows-core
  (is (empty? (idiom-findings "(ns app) `[~(def cond (fn [& xs] (count xs)))]
(cond true 1 :else nil)" :cond-else-nil "clj"))
      "definition inside evaluated unquote shadows core"))

(deftest project-comment-function-runs-its-definitions
  (is (empty? (idiom-findings "(ns app (:refer-clojure :exclude [comment]))
(defn comment [x] x)
(comment (def cond (fn [& xs] (count xs))))
(cond true 1 :else nil)" :cond-else-nil "clj"))
      "project comment function evaluates the definition it wraps"))

(deftest core-comment-hides-its-definitions
  (is (= 1 (count (idiom-findings "(ns app)
(comment (def cond (fn [& xs] (count xs))))
(cond true 1 :else nil)" :cond-else-nil "clj")))
      "core comment body never defines cond"))
