(ns cljs-patrol.groups.react-testing-library-cljs-test
  (:require
   [cljs-patrol.group :as group]
   [cljs-patrol.groups.react-testing-library-cljs :as react-testing-library-cljs]
   [cljs-patrol.severity :as severity]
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

(defn- callback-findings
  ([body] (callback-findings react-testing-library-cljs/group "(ns app.checkbox-test)" body))
  ([rule-group ns-form body]
   (let [{:keys [results]} (temp-project/run-group rule-group {"checkbox.cljs" (str ns-form "\n" body)})]
     (:callback-mock-atom results))))

(defn- seed-for [callback]
  (condp re-find callback
    #"conj" "[]"
    #"inc" "0"
    #"true" "false"
    "nil"))

(defn- inline-recording [callback]
  (str "(let [calls (atom " (seed-for callback) ")] [checkbox {:on-change " callback "}] (is (= [] @calls)))"))

(defn- bound-recording [callback]
  (str "(let [calls (atom " (seed-for callback) ") record " callback "] [checkbox {:on-change record}] "
       "(is (= [] (deref calls))))"))

(def ^:private args-hint
  (str "This atom records the callback's arguments, which react-testing-library-cljs.mocks/create does. "
       "Bind `[on-x calls] (mocks/create)`, pass on-x, and read @calls."))

(def ^:private last-hint
  (str "This atom keeps the callback's latest argument, which react-testing-library-cljs.mocks/create records. "
       "Bind `[on-x calls] (mocks/create)`, pass on-x, and assert on (last @calls)."))

(def ^:private ran-hint
  (str "This atom records that the callback ran, which react-testing-library-cljs.mocks/create does. "
       "Bind `[on-x calls] (mocks/create)`, pass on-x, and assert on (count @calls) or (seq @calls)."))

(deftest inline-argument-append-reports-atom
  (is (= [args-hint] (->> "#(swap! calls conj %)" inline-recording callback-findings (mapv :hint)))))

(deftest inline-argument-reset-reports-atom
  (is (= [last-hint] (->> "#(reset! calls %)" inline-recording callback-findings (mapv :hint)))))

(deftest inline-increment-reports-atom
  (is (= [ran-hint] (->> "#(swap! calls inc)" inline-recording callback-findings (mapv :hint)))))

(deftest inline-flag-reset-reports-atom
  (is (= [ran-hint] (->> "#(reset! calls true)" inline-recording callback-findings (mapv :hint)))))

(deftest inline-single-parameter-append-reports-atom
  (is (= [args-hint] (->> "(fn [x] (swap! calls conj x))" inline-recording callback-findings (mapv :hint)))))

(deftest inline-single-parameter-reset-reports-atom
  (is (= [last-hint] (->> "(fn [x] (reset! calls x))" inline-recording callback-findings (mapv :hint)))))

(deftest inline-zero-parameter-increment-reports-atom
  (is (= [ran-hint] (->> "(fn [] (swap! calls inc))" inline-recording callback-findings (mapv :hint)))))

(deftest inline-ignored-parameter-increment-reports-atom
  (is (= [ran-hint] (->> "(fn [_] (swap! calls inc))" inline-recording callback-findings (mapv :hint)))))

(deftest inline-zero-parameter-flag-reset-reports-atom
  (is (= [ran-hint] (->> "(fn [] (reset! calls true))" inline-recording callback-findings (mapv :hint)))))

(deftest inline-ignored-parameter-flag-reset-reports-atom
  (is (= [ran-hint] (->> "(fn [_] (reset! calls true))" inline-recording callback-findings (mapv :hint)))))

(deftest bound-argument-append-reports-atom
  (is (= [args-hint] (->> "#(swap! calls conj %)" bound-recording callback-findings (mapv :hint)))))

(deftest bound-argument-reset-reports-atom
  (is (= [last-hint] (->> "#(reset! calls %)" bound-recording callback-findings (mapv :hint)))))

(deftest bound-increment-reports-atom
  (is (= [ran-hint] (->> "#(swap! calls inc)" bound-recording callback-findings (mapv :hint)))))

(deftest bound-flag-reset-reports-atom
  (is (= [ran-hint] (->> "#(reset! calls true)" bound-recording callback-findings (mapv :hint)))))

(deftest bound-single-parameter-append-reports-atom
  (is (= [args-hint] (->> "(fn [x] (swap! calls conj x))" bound-recording callback-findings (mapv :hint)))))

(deftest bound-single-parameter-reset-reports-atom
  (is (= [last-hint] (->> "(fn [x] (reset! calls x))" bound-recording callback-findings (mapv :hint)))))

(deftest bound-zero-parameter-increment-reports-atom
  (is (= [ran-hint] (->> "(fn [] (swap! calls inc))" bound-recording callback-findings (mapv :hint)))))

(deftest bound-ignored-parameter-increment-reports-atom
  (is (= [ran-hint] (->> "(fn [_] (swap! calls inc))" bound-recording callback-findings (mapv :hint)))))

(deftest bound-zero-parameter-flag-reset-reports-atom
  (is (= [ran-hint] (->> "(fn [] (reset! calls true))" bound-recording callback-findings (mapv :hint)))))

(deftest bound-ignored-parameter-flag-reset-reports-atom
  (is (= [ran-hint] (->> "(fn [_] (reset! calls true))" bound-recording callback-findings (mapv :hint)))))

(deftest threaded-assoc-in-later-binding-reports-atom-initializer
  (let [source "(deftest checks-change
                  (let [events
                        (atom [])
                        record #(swap! events conj %)
                        props (-> base (assoc :id 1 :ui/on-change record))]
                    [checkbox props]
                    (is (= [] @events))))"]
    (is (= [{:kw 'events
             :row 4
             :form "(atom [])"
             :test "checks-change"}]
           (->> source callback-findings (mapv #(select-keys % [:kw :row :form :test])))))))

(deftest direct-assoc-reports-callback
  (is (= ['calls] (mapv :kw (callback-findings "(let [calls (atom [])] (assoc props :on-x #(swap! calls conj %)))")))))

(deftest recording-in-production-file-leaves-atom-alone
  (is (empty? (callback-findings react-testing-library-cljs/group "(ns app.checkbox)" (inline-recording "#(reset! calls %)")))))

(deftest configured-test-path-enables-recording-check
  (is (= 1 (count (callback-findings (react-testing-library-cljs/make-group nil ["checkbox.cljs"])
                                     "(ns app.checkbox)" (inline-recording "#(reset! calls %)"))))))

(deftest callback-mock-atom-requires-its-own-key
  (let [level (fn [rules] (get-in (severity/policy [react-testing-library-cljs/group] {:rules rules} {} false)
                                  [:levels :callback-mock-atom]))]
    (is (= :off (level {})))
    (is (= :off (level {:tier/cleanup :warning
                        :react-testing-library-cljs/* :error})))
    (is (= :warning (level {:react-testing-library-cljs/callback-mock-atom :warning})))))

(deftest summary-counts-reported-atoms
  (is (some #{["Callback mock atom:" 2]}
            (group/summary-lines react-testing-library-cljs/group {:callback-mock-atom [{} {}]}))))

(deftest passing-atom-as-prop-leaves-atom-alone
  (is (empty? (callback-findings "(let [calls (atom nil)] [checkbox {:state calls :on-change #(reset! calls %)}])"))))

(deftest passing-atom-as-child-leaves-atom-alone
  (is (empty? (callback-findings "(let [calls (atom nil)] [checkbox {:on-change #(reset! calls %)} calls])"))))

(deftest passing-atom-to-function-leaves-atom-alone
  (is (empty? (callback-findings "(let [calls (atom nil)] [checkbox {:on-change #(reset! calls %)}] (consume calls))"))))

(deftest mutating-atom-elsewhere-leaves-atom-alone
  (is (empty? (callback-findings "(let [calls (atom 0)] [checkbox {:on-change #(swap! calls inc)}] (reset! calls 0))"))))

(deftest sharing-atom-between-callbacks-leaves-atom-alone
  (is (empty? (callback-findings "(let [calls (atom 0)] [checkbox {:on-x #(swap! calls inc) :on-y #(swap! calls inc)}])"))))

(deftest reading-outside-assertion-leaves-atom-alone
  (is (empty? (callback-findings "(let [calls (atom nil)] [checkbox {:on-x #(reset! calls %)}] (peek @calls))"))))

(deftest reading-in-foreign-assertion-leaves-atom-alone
  (is (empty? (callback-findings "(let [calls (atom nil)] [checkbox {:on-x #(reset! calls %)}] (other.assert/is @calls))"))))

(deftest reading-in-shadowed-assertion-leaves-atom-alone
  (is (empty? (callback-findings "(let [calls (atom nil)] [checkbox {:on-x #(reset! calls %)}] (let [is log] (is @calls)))"))))

(deftest shadowing-atom-leaves-atom-alone
  (is (empty? (callback-findings "(let [calls (atom nil)]
                                    (let [calls state] [checkbox {:on-x #(reset! calls %)}] (is @calls)))"))))

(deftest shadowing-atom-with-parameter-leaves-atom-alone
  (is (empty? (callback-findings "(let [calls (atom false)] [checkbox {:on-x (fn [calls] (reset! calls true))}])"))))

(deftest using-non-event-key-leaves-atom-alone
  (is (empty? (callback-findings "(let [calls (atom nil)] [checkbox {:change #(reset! calls %)}])"))))

(deftest using-child-map-leaves-atom-alone
  (is (empty? (callback-findings "(let [calls (atom nil)] [checkbox {} {:on-x #(reset! calls %)}])"))))

(deftest using-map-binding-leaves-atom-alone
  (is (empty? (callback-findings "(let [calls (atom nil)] (let [props {:on-x #(reset! calls %)}] [checkbox props]))"))))

(deftest using-callback-as-assoc-key-leaves-atom-alone
  (is (empty? (callback-findings "(let [calls (atom nil)] (assoc props :on-x 1 #(reset! calls %) 2))"))))

(deftest passing-atom-to-deref-with-timeout-leaves-atom-alone
  (is (empty? (callback-findings "(let [calls (atom nil)] [checkbox {:on-x #(reset! calls %)}] (is (deref calls 100 nil)))"))))

(deftest extra-callback-body-leaves-atom-alone
  (is (empty? (callback-findings (inline-recording "(fn [x] (log x) (reset! calls x))")))))

(deftest shorthand-do-leaves-atom-alone
  (is (empty? (callback-findings (inline-recording "#(do (reset! calls %))")))))

(deftest second-placeholder-leaves-atom-alone
  (is (empty? (callback-findings (inline-recording "#(reset! calls %2)")))))

(deftest second-parameter-leaves-atom-alone
  (is (empty? (callback-findings (inline-recording "(fn [x y] (reset! calls x))")))))

(deftest recording-two-arguments-leaves-atom-alone
  (is (empty? (callback-findings (inline-recording "#(swap! calls conj % %2)")))))

(deftest variadic-callback-leaves-atom-alone
  (is (empty? (callback-findings (inline-recording "(fn [& xs] (reset! calls xs))")))))

(deftest transformed-argument-leaves-atom-alone
  (is (empty? (callback-findings (inline-recording "#(reset! calls (str %))")))))

(deftest different-update-leaves-atom-alone
  (is (empty? (callback-findings (inline-recording "#(swap! calls dec)")))))

(deftest binding-outside-let-leaves-atom-alone
  (is (empty? (callback-findings "(def calls (atom nil)) [checkbox {:on-x #(reset! calls %)}] (is @calls)"))))

(deftest binding-in-loop-leaves-atom-alone
  (is (empty? (callback-findings "(loop [calls (atom nil)] [checkbox {:on-x #(reset! calls %)}])"))))

(deftest binding-atom-with-options-leaves-atom-alone
  (is (empty? (callback-findings "(let [calls (atom 0 :validator number?)] [checkbox {:on-x #(swap! calls inc)}])"))))

(deftest reusing-bound-callback-leaves-atom-alone
  (is (empty? (callback-findings "(let [calls (atom nil) cb #(reset! calls %)] [checkbox {:on-x cb :on-y cb}])"))))

(deftest calling-bound-callback-elsewhere-leaves-atom-alone
  (is (empty? (callback-findings "(let [calls (atom nil) cb #(reset! calls %)] (cb 3) [checkbox {:on-x cb}])"))))

(deftest shadowing-bound-callback-leaves-atom-alone
  (is (empty? (callback-findings "(let [calls (atom nil) cb #(reset! calls %)] (let [cb other] [checkbox {:on-x cb}]))"))))

(deftest binding-callback-in-nested-let-leaves-atom-alone
  (is (empty? (callback-findings "(let [calls (atom nil)] (let [cb #(reset! calls %)] [checkbox {:on-x cb}]))"))))

(deftest shadowing-update-function-leaves-atom-alone
  (is (empty? (callback-findings "(let [calls (atom 0) inc other] [checkbox {:on-x #(swap! calls inc)}])"))))

(deftest comment-around-recording-leaves-atom-alone
  (is (empty? (callback-findings (str "(comment " (inline-recording "#(reset! calls %)") ")")))))

(deftest quote-around-recording-leaves-atom-alone
  (is (empty? (callback-findings (str "'" (inline-recording "#(reset! calls %)"))))))

(deftest explicit-quote-around-recording-leaves-atom-alone
  (is (empty? (callback-findings (str "(quote " (inline-recording "#(reset! calls %)") ")")))))

(deftest discard-around-recording-leaves-atom-alone
  (is (empty? (callback-findings (str "#_" (inline-recording "#(reset! calls %)"))))))

(deftest ignoring-commented-and-quoted-uses-reports-atom
  (is (= 1 (count (callback-findings "(let [calls (atom nil)]
                                        [checkbox {:on-x #(reset! calls %)}]
                                        (comment (consume calls))
                                        '(consume calls)
                                        #_(consume calls)
                                        (is @calls))")))))

(deftest fn-shaped-vector-leaves-atom-alone
  (is (empty? (callback-findings (inline-recording "[fn [x] (reset! calls x)]")))))

(deftest passing-atom-to-foreign-comment-leaves-atom-alone
  (is (empty? (callback-findings "(let [calls (atom nil)]
                                    [checkbox {:on-x #(reset! calls %)}]
                                    (log/comment calls))"))))

(deftest passing-dereferenced-state-to-asserted-component-leaves-atom-alone
  (is (empty? (callback-findings "(let [calls (atom nil)]
                                    (is (render! [checkbox {:state @calls :on-x #(reset! calls %)}])))"))))

(deftest recording-in-interop-props-reports-atom
  (is (= ['calls] (mapv :kw (callback-findings "(let [calls (atom nil)] [:> Checkbox {:on-x #(reset! calls %)}])")))))

(deftest shorthand-parameter-shadowing-atom-leaves-binding-alone
  (is (empty? (callback-findings "(let [% (atom 0)] [checkbox {:on-x #(swap! % inc)}] (is @%))"))))

(deftest callback-with-extra-body-form-is-left-alone
  (is (empty? (callback-findings (inline-recording "(fn [x] (swap! calls conj x) (.preventDefault x))")))))

(deftest atom-shadowed-before-callback-is-left-alone
  (is (empty? (callback-findings
               "(let [calls (atom [])] (let [calls (other-atom)] [checkbox {:on-change #(swap! calls conj %)}]) (is (= [] @calls)))"))))

(deftest atom-shadowed-by-callback-parameter-is-left-alone
  (is (empty? (callback-findings
               "(let [calls (atom false)] [checkbox {:on-change (fn [calls] (reset! calls true))}] (is (= [] @calls)))"))))

(deftest set-seed-with-append-is-left-alone
  (is (empty? (callback-findings "(let [seen (atom #{})] [checkbox {:on-change #(swap! seen conj %)}] (is (= #{:a} @seen)))"))))

(deftest seeded-vector-with-append-is-left-alone
  (is (empty? (callback-findings "(let [calls (atom [:x])] [checkbox {:on-change #(swap! calls conj %)}] (is (= [:x] @calls)))"))))

(deftest nonzero-counter-is-left-alone
  (is (empty? (callback-findings "(let [clicks (atom 5)] [button {:on-click #(swap! clicks inc)}] (is (= 6 @clicks)))"))))

(deftest seeded-last-value-is-left-alone
  (is (empty? (callback-findings "(let [value (atom :initial)] [field {:on-input #(reset! value %)}] (is (= :initial @value)))"))))

(deftest true-seeded-flag-is-left-alone
  (is (empty? (callback-findings "(let [ran? (atom true)] [dialog {:on-close #(reset! ran? true)}] (is @ran?))"))))

(deftest nil-seeded-flag-reports-atom
  (is (= [ran-hint] (->> "(let [ran? (atom nil)] [dialog {:on-close #(reset! ran? true)}] (is @ran?))" callback-findings (mapv :hint)))))

(deftest atom-used-in-syntax-quote-is-left-alone
  (is (empty? (callback-findings "(let [calls (atom [])] [checkbox {:on-change #(swap! calls conj %)}] (watch `(log ~calls)) (is (= [] @calls)))"))))

(deftest re-frame-dispatch-vector-is-left-alone
  (is (empty? (callback-findings
               "(let [result (atom nil)] (re-frame.core/dispatch [:save {:on-success #(reset! result %)}]) (is (= :ok @result)))"))))

(deftest atom-quoted-inside-syntax-quote-is-left-alone
  (is (empty? (callback-findings "(let [calls (atom [])] [checkbox {:on-change #(swap! calls conj %)}] (watch `(log '~calls)) (is (= [] @calls)))"))))

(deftest atom-in-comment-inside-syntax-quote-is-left-alone
  (is (empty? (callback-findings "(let [calls (atom [])] [checkbox {:on-change #(swap! calls conj %)}] (watch `(log (comment ~calls))) (is (= [] @calls)))"))))

(deftest deref-in-vector-of-assertion-reports-atom
  (is (= ['calls] (mapv :kw (callback-findings "(let [calls (atom nil)] [checkbox {:on-x #(reset! calls %)}] (is (= [:called @calls] [:called 1])))")))))

(deftest deref-in-map-of-string-headed-vector-reports-atom
  (is (= ['calls] (mapv :kw (callback-findings "(let [calls (atom nil)] [checkbox {:on-x #(reset! calls %)}] (is (= [\"x\" {:v @calls}] y)))")))))

(deftest assoc-as-first-thread-form-reports-atom
  (is (= ['calls] (mapv :kw (callback-findings "(let [calls (atom nil)] (-> (assoc props :on-x #(reset! calls %)) render!) (is @calls))")))))

(deftest excluded-core-conj-is-left-alone
  (is (empty? (callback-findings react-testing-library-cljs/group
                                 "(ns app.checkbox-test (:refer-clojure :exclude [conj]))"
                                 (inline-recording "#(swap! calls conj %)")))))

(deftest assoc-in-re-frame-dispatch-is-left-alone
  (is (empty? (callback-findings
               "(let [result (atom nil)] (re-frame.core/dispatch [:save (assoc payload :on-success #(reset! result %))]) (is (= :ok @result)))"))))

(deftest atom-shadowed-by-keyword-destructuring-is-left-alone
  (is (empty? (callback-findings
               "(let [calls (atom nil)] (let [{:keys [:calls]} props] [checkbox {:on-x #(reset! calls %)}]) (is @calls))"))))

(deftest callback-shadowed-by-keyword-destructuring-is-left-alone
  (is (empty? (callback-findings
               "(let [calls (atom nil) record #(reset! calls %)] (let [{:keys [:record]} props] [checkbox {:on-x record}]) (is @calls))"))))
